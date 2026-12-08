{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Paymos.Webhook
-- Description : Fail-closed Paymos X-Webhook-Signature verification and event decoding
-- Copyright   : (c) 2026 Paymos Labs
-- License     : MIT
-- Maintainer  : support@paymos.io
--
-- Fail-closed webhook signature verification for the Paymos @X-Webhook-Signature@
-- header (@t={unix},v1={hex}@).
--
-- Signatures are ALWAYS verified over the exact raw @ByteString@ request body
-- BEFORE any UTF-8 decoding or JSON parsing, preserving BOM bytes, whitespace,
-- key ordering, and arbitrary byte payloads. Supports dual-@v1@ secret rotation
-- using constant-time byte comparison (@Data.ByteArray.constEq@).
module Paymos.Webhook
  ( -- * Types and options
    ParsedWebhookHeader (..)
  , WebhookVerifyOptions (..)
  , defaultWebhookVerifyOptions
  , WebhookVerificationReason (..)
  , WebhookVerificationResult (..)

    -- * Header extraction and parsing
  , extractWebhookSignatureHeader
  , parseWebhookSignatureHeader

    -- * Webhook signing helpers (for testing and local fixtures)
  , signWebhookPayload
  , buildWebhookSignatureHeader

    -- * Fail-closed verification and event construction
  , verifyWebhookSignaturePure
  , verifyWebhookSignatureDetailed
  , verifyWebhookSignature
  , constructWebhookEventPure
  , constructWebhookEvent
  ) where

import Data.Aeson (Value (..), eitherDecodeStrict', parseJSON)
import Data.Aeson.Types (parseEither)
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Data.CaseInsensitive as CI
import Data.Int (Int64)
import qualified Data.List as L
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime)

import Paymos.Crypto (hmacSha256Hex, hmacSha256Raw)
import Paymos.Types
  ( PaymosError (..)
  , WebhookEvent (..)
  , defaultWebhookToleranceSeconds
  , maxUnixTimestamp
  , maxWebhookToleranceSeconds
  , minWebhookToleranceSeconds
  , paymosWebhookSignatureHeader
  )
import Paymos.Validation
  ( hasControlOrC1
  , isLowerHexDigit
  , parseCanonicalPositiveUnixTs
  )

-- | Parsed @X-Webhook-Signature@ header components.
data ParsedWebhookHeader = ParsedWebhookHeader
  { parsedWebhookTimestamp  :: !Int64
  , parsedWebhookSignatures :: ![Text]
  } deriving (Eq, Show)

-- | Verification options for webhook replay protection.
data WebhookVerifyOptions = WebhookVerifyOptions
  { webhookToleranceSeconds :: !Int64
  , webhookNowSeconds       :: !(Maybe Int64)
  } deriving (Eq, Show)

-- | Default verification options: 300-second replay window using the system clock.
defaultWebhookVerifyOptions :: WebhookVerifyOptions
defaultWebhookVerifyOptions =
  WebhookVerifyOptions
    { webhookToleranceSeconds = defaultWebhookToleranceSeconds
    , webhookNowSeconds = Nothing
    }

-- | Machine-readable failure reason for webhook signature verification.
data WebhookVerificationReason
  = WebhookEmptySecret
  | WebhookInvalidTolerance
  | WebhookInvalidClock
  | WebhookMissingSignature
  | WebhookMalformedHeader
  | WebhookTimestampSkew
  | WebhookSignatureMismatch
  deriving (Eq, Ord, Show)

-- | Structured fail-closed result from webhook signature verification.
data WebhookVerificationResult = WebhookVerificationResult
  { webhookValid          :: !Bool
  , webhookReason         :: !(Maybe WebhookVerificationReason)
  , webhookMessage        :: !Text
  , webhookTimestamp      :: !(Maybe Int64)
  , webhookMatchedIndex   :: !(Maybe Int)
  , webhookSignatureCount :: !Int
  , webhookSkewSeconds    :: !(Maybe Int64)
  } deriving (Eq, Show)

-- | Extract the single canonical @X-Webhook-Signature@ header from an HTTP
-- header list.
--
-- Fails closed ('Nothing') if the header is absent, duplicated, blank, or
-- contains invalid UTF-8. Legacy non-canonical header names are never accepted.
extractWebhookSignatureHeader :: [(CI.CI BS.ByteString, BS.ByteString)] -> Maybe Text
extractWebhookSignatureHeader headers =
  let target = CI.mk (TE.encodeUtf8 paymosWebhookSignatureHeader)
      matches = [val | (k, val) <- headers, k == target]
   in case matches of
        [rawVal] ->
          case TE.decodeUtf8' rawVal of
            Left _ -> Nothing
            Right txt
              | T.null (T.strip txt) -> Nothing
              | otherwise            -> Just txt
        _ -> Nothing

-- | Strictly parse a Paymos @X-Webhook-Signature@ header (@t={unix},v1={hex}@).
--
-- Supports multiple @v1=@ entries for secret rotation and fails closed on:
--
-- * empty headers or headers containing ASCII\/C1 control characters
-- * empty comma-separated segments or segments missing @=@
-- * duplicate, zero, negative, leading-zero, or more-than-12-digit @t=@ timestamps
-- * any @v1=@ value that is not exactly 64 lowercase hexadecimal characters
-- * missing @t=@ or missing @v1=@
parseWebhookSignatureHeader :: Text -> Either PaymosError ParsedWebhookHeader
parseWebhookSignatureHeader rawHeader
  | T.null (T.strip rawHeader) || hasControlOrC1 rawHeader =
      Left (PaymosWebhookError "Malformed X-Webhook-Signature header.")
  | otherwise = do
      (mTs, revSigs) <- foldMState (Nothing, []) (T.splitOn "," rawHeader)
      case (mTs, reverse revSigs) of
        (Just ts, sigs@(_ : _)) ->
          Right
            ParsedWebhookHeader
              { parsedWebhookTimestamp = ts
              , parsedWebhookSignatures = sigs
              }
        _ ->
          Left (PaymosWebhookError "X-Webhook-Signature header must include t= and at least one v1= signature.")
  where
    foldMState :: (Maybe Int64, [Text]) -> [Text] -> Either PaymosError (Maybe Int64, [Text])
    foldMState state [] = Right state
    foldMState (mTs, revSigs) (rawPart : rest) = do
      let part = T.strip rawPart
      if T.null part
        then Left (PaymosWebhookError "X-Webhook-Signature contains an empty segment.")
        else do
          let (rawKey, eqAndVal) = T.breakOn "=" part
          case T.uncons eqAndVal of
            Nothing ->
              Left (PaymosWebhookError "X-Webhook-Signature segment is missing '='.")
            Just (_, rawVal) -> do
              let key = T.strip rawKey
                  val = T.strip rawVal
              if T.null key || T.null val
                then Left (PaymosWebhookError "X-Webhook-Signature contains an empty key or value.")
                else
                  case key of
                    "t" ->
                      case mTs of
                        Just _ ->
                          Left (PaymosWebhookError "Duplicate timestamp in X-Webhook-Signature header.")
                        Nothing ->
                          case parseCanonicalPositiveUnixTs val of
                            Nothing ->
                              Left (PaymosWebhookError "Invalid timestamp in X-Webhook-Signature header.")
                            Just ts ->
                              foldMState (Just ts, revSigs) rest
                    "v1" ->
                      if T.length val == 64 && T.all isLowerHexDigit val
                        then foldMState (mTs, val : revSigs) rest
                        else Left (PaymosWebhookError "Each v1 signature must be exactly 64 lowercase hex characters.")
                    _ ->
                      foldMState (mTs, revSigs) rest

-- | Compute the 64-character lowercase hex HMAC-SHA256 webhook signature over
-- @\"{timestamp}.{raw_body}\"@ using exact raw payload bytes.
signWebhookPayload :: Text -> Int64 -> BS.ByteString -> Either PaymosError Text
signWebhookPayload secret ts rawBody
  | T.null (T.strip secret) || hasControlOrC1 secret =
      Left (PaymosWebhookError "Webhook secret must be non-empty and contain no control characters.")
  | ts < 1 || ts > maxUnixTimestamp =
      Left (PaymosWebhookError "Webhook timestamp must be between 1 and 999999999999.")
  | otherwise =
      let prefix = TE.encodeUtf8 (T.pack (show ts) <> ".")
       in Right (hmacSha256Hex (TE.encodeUtf8 secret) (prefix <> rawBody))

-- | Build an @X-Webhook-Signature@ header value, optionally including a second
-- @v1=@ signature for dual-secret rotation.
buildWebhookSignatureHeader
  :: Text          -- ^ Primary webhook signing secret
  -> Int64         -- ^ Positive Unix timestamp in seconds
  -> BS.ByteString -- ^ Exact raw body bytes
  -> Maybe Text    -- ^ Optional secondary signing secret for rotation
  -> Either PaymosError Text
buildWebhookSignatureHeader primarySecret ts rawBody mSecondary = do
  sig1 <- signWebhookPayload primarySecret ts rawBody
  let base = "t=" <> T.pack (show ts) <> ",v1=" <> sig1
  case mSecondary of
    Nothing -> Right base
    Just sec -> do
      sig2 <- signWebhookPayload sec ts rawBody
      Right (base <> ",v1=" <> sig2)

failResult
  :: WebhookVerificationReason
  -> Text
  -> Maybe Int64
  -> Int
  -> Maybe Int64
  -> WebhookVerificationResult
failResult reason msg mTs sigCount mSkew =
  WebhookVerificationResult
    { webhookValid = False
    , webhookReason = Just reason
    , webhookMessage = msg
    , webhookTimestamp = mTs
    , webhookMatchedIndex = Nothing
    , webhookSignatureCount = sigCount
    , webhookSkewSeconds = mSkew
    }

-- | Pure fail-closed verification of a Paymos @X-Webhook-Signature@ header
-- against exact raw payload bytes.
--
-- Never decodes @rawBody@ before computing HMAC-SHA256. Uses 'BA.constEq' for
-- constant-time digest comparison across all @v1=@ candidates without
-- short-circuiting, and never exposes secrets or expected digests in messages.
verifyWebhookSignaturePure
  :: BS.ByteString -- ^ Exact raw HTTP request body bytes
  -> Text          -- ^ Value of the @X-Webhook-Signature@ header
  -> Text          -- ^ Webhook signing secret (@whsec_*@)
  -> Int64         -- ^ Allowed replay window in seconds (@0..86400@)
  -> Int64         -- ^ Current reference Unix timestamp in seconds
  -> WebhookVerificationResult
verifyWebhookSignaturePure rawBody sigHeader secret tolerance nowSec
  | T.null (T.strip secret) || hasControlOrC1 secret =
      failResult WebhookEmptySecret "Webhook signing secret is not configured." Nothing 0 Nothing
  | tolerance < minWebhookToleranceSeconds || tolerance > maxWebhookToleranceSeconds =
      failResult
        WebhookInvalidTolerance
        "Webhook tolerance must be between 0 and 86400 seconds."
        Nothing
        0
        Nothing
  | nowSec < 1 || nowSec > maxUnixTimestamp =
      failResult WebhookInvalidClock "Reference Unix timestamp must be a positive integer." Nothing 0 Nothing
  | T.null (T.strip sigHeader) =
      failResult WebhookMissingSignature "Missing X-Webhook-Signature header." Nothing 0 Nothing
  | otherwise =
      case parseWebhookSignatureHeader sigHeader of
        Left _ ->
          failResult WebhookMalformedHeader "Malformed X-Webhook-Signature header." Nothing 0 Nothing
        Right parsed ->
          let ts       = parsedWebhookTimestamp parsed
              sigs     = parsedWebhookSignatures parsed
              sigCount = length sigs
              skewBig  = abs (toInteger nowSec - toInteger ts)
              skew64   =
                if skewBig > toInteger (maxBound :: Int64)
                  then maxBound :: Int64
                  else fromInteger skewBig
           in if skewBig > toInteger tolerance
                then
                  failResult
                    WebhookTimestampSkew
                    "Webhook timestamp is outside the allowed replay window."
                    (Just ts)
                    sigCount
                    (Just skew64)
                else
                  let signedPayload = TE.encodeUtf8 (T.pack (show ts) <> ".") <> rawBody
                      expectedBytes = hmacSha256Raw (TE.encodeUtf8 secret) signedPayload
                      matchedIdx    = findMatchedIndex expectedBytes sigs
                   in case matchedIdx of
                        Just idx ->
                          WebhookVerificationResult
                            { webhookValid = True
                            , webhookReason = Nothing
                            , webhookMessage = ""
                            , webhookTimestamp = Just ts
                            , webhookMatchedIndex = Just idx
                            , webhookSignatureCount = sigCount
                            , webhookSkewSeconds = Just skew64
                            }
                        Nothing ->
                          failResult
                            WebhookSignatureMismatch
                            "Webhook signature does not match payload."
                            (Just ts)
                            sigCount
                            (Just skew64)
  where
    findMatchedIndex :: BS.ByteString -> [Text] -> Maybe Int
    findMatchedIndex expectedDigest candidates =
      fst $
        L.foldl'
          (\(!found, !candIdx) candHex ->
            let !matched =
                  case B16.decode (TE.encodeUtf8 candHex) of
                    Right candBytes ->
                      BS.length candBytes == BS.length expectedDigest
                        && BA.constEq candBytes expectedDigest
                    Left _ -> False
                !nextFound =
                  case found of
                    Just _  -> found
                    Nothing -> if matched then Just candIdx else Nothing
                !nextIdx = candIdx + 1
             in (nextFound, nextIdx)
          )
          (Nothing, 0 :: Int)
          candidates

currentUnixSeconds :: IO Int64
currentUnixSeconds = (floor :: POSIXTime -> Int64) <$> getPOSIXTime

-- | Verify a Paymos @X-Webhook-Signature@ header and return a detailed result,
-- using the system clock unless 'webhookNowSeconds' is provided.
verifyWebhookSignatureDetailed
  :: BS.ByteString
  -> Text
  -> Text
  -> WebhookVerifyOptions
  -> IO WebhookVerificationResult
verifyWebhookSignatureDetailed rawBody sigHeader secret opts = do
  nowSec <- case webhookNowSeconds opts of
    Just n  -> pure n
    Nothing -> currentUnixSeconds
  pure (verifyWebhookSignaturePure rawBody sigHeader secret (webhookToleranceSeconds opts) nowSec)

-- | Verify a Paymos @X-Webhook-Signature@ header and return 'True' if and only
-- if the signature and replay timestamp are valid.
verifyWebhookSignature
  :: BS.ByteString
  -> Text
  -> Text
  -> WebhookVerifyOptions
  -> IO Bool
verifyWebhookSignature rawBody sigHeader secret opts =
  webhookValid <$> verifyWebhookSignatureDetailed rawBody sigHeader secret opts

-- | Pure fail-closed webhook verification and strict JSON envelope decoding.
--
-- 1. Verifies @X-Webhook-Signature@ over exact raw bytes BEFORE any UTF-8 or
--    JSON decoding.
-- 2. Validates strict UTF-8 and strict JSON object decoding (rejects arrays,
--    @null@, strings, numbers, and booleans).
-- 3. Validates the Paymos webhook envelope (@event_id@, @event_type@,
--    @version >= 1@, @occurred_at >= 0@, and object @data@).
constructWebhookEventPure
  :: BS.ByteString -- ^ Exact raw HTTP request body bytes
  -> Text          -- ^ Value of @X-Webhook-Signature@
  -> Text          -- ^ Webhook signing secret
  -> Int64         -- ^ Replay tolerance in seconds (@0..86400@)
  -> Int64         -- ^ Reference Unix timestamp in seconds
  -> Either PaymosError WebhookEvent
constructWebhookEventPure rawBody sigHeader secret tolerance nowSec =
  let verdict = verifyWebhookSignaturePure rawBody sigHeader secret tolerance nowSec
   in if not (webhookValid verdict)
        then Left (PaymosWebhookError (webhookMessage verdict))
        else case TE.decodeUtf8' rawBody of
          Left _ -> Left (PaymosWebhookError "Webhook body is not valid UTF-8.")
          Right _ ->
            case eitherDecodeStrict' rawBody of
              Left _ -> Left (PaymosWebhookError "Webhook body is not valid JSON.")
              Right (Object obj) ->
                case parseEither parseJSON (Object obj) of
                  Left _ ->
                    Left (PaymosWebhookError "Webhook event envelope is missing required fields or has invalid types.")
                  Right ev
                    | T.null (T.strip (webhookEventId ev))
                        || T.null (T.strip (webhookEventType ev))
                        || webhookVersion ev < 1
                        || webhookOccurredAt ev < 0 ->
                          Left (PaymosWebhookError "Webhook event envelope fields are invalid.")
                    | otherwise -> Right ev
              Right _ ->
                Left (PaymosWebhookError "Webhook payload must be a JSON object.")

-- | Verify a Paymos webhook and decode its 'WebhookEvent' envelope using the
-- system clock (or 'webhookNowSeconds' override).
constructWebhookEvent
  :: BS.ByteString
  -> Text
  -> Text
  -> WebhookVerifyOptions
  -> IO (Either PaymosError WebhookEvent)
constructWebhookEvent rawBody sigHeader secret opts = do
  nowSec <- case webhookNowSeconds opts of
    Just n  -> pure n
    Nothing -> currentUnixSeconds
  pure (constructWebhookEventPure rawBody sigHeader secret (webhookToleranceSeconds opts) nowSec)
