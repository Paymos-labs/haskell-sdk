{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Paymos.Crypto
-- Description : Canonical HMAC-SHA256 request signing and RFC 3986 query canonicalization
-- Copyright   : (c) 2026 Paymos Labs
-- License     : MIT
-- Maintainer  : support@paymos.io
--
-- Canonical Paymos Merchant API request signing using @crypton@ HMAC-SHA256,
-- RFC 3986 percent-encoding, and deterministic query canonicalization.
module Paymos.Crypto
  ( -- * Signed request result
    SignedRequest (..)

    -- * Hashing and HMAC primitives
  , sha256Hex
  , hmacSha256Raw
  , hmacSha256Hex
  , hmacSha256Base64

    -- * RFC 3986 encoding and canonical queries
  , rfc3986Encode
  , encodePathSegment
  , canonicalizeQueryPairs
  , canonicalizeQueryString

    -- * Canonical request signing
  , buildStringToSign
  , signRequest
  , signRequestWithParams
  ) where

import Crypto.Hash (Digest, hashWith)
import Crypto.Hash.Algorithms (SHA256 (..))
import Crypto.MAC.HMAC (HMAC, hmac, hmacGetDigest)
import Data.Bits (shiftR, (.&.))
import qualified Data.ByteArray as BA
import qualified Data.ByteString as BS
import qualified Data.ByteString.Base16 as B16
import qualified Data.ByteString.Base64 as B64
import qualified Data.CaseInsensitive as CI
import Data.Char (isAscii, isSpace)
import Data.Int (Int64)
import Data.List (sort)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)

import Paymos.Types (PaymosError (..), paymosTimestampHeader)
import Paymos.Validation
  ( hasControlOrC1
  , isAsciiHexDigit
  , isControlOrC1Char
  , percentDecodeStrictUtf8
  , validateApiKey
  , validateApiSecret
  , validateHttpMethod
  , validateRequestPath
  , validateTimestampInt
  , validateTimestampText
  )

-- | Result of canonical Paymos Merchant API HMAC-SHA256 request signing.
data SignedRequest = SignedRequest
  { signedTimestamp     :: !Text
  , signedBodyHash      :: !Text
  , signedStringToSign  :: !Text
  , signedSignature     :: !Text
  , signedAuthorization :: !Text
  , signedHeaders       :: ![(CI.CI BS.ByteString, BS.ByteString)]
  } deriving (Eq, Show)

digestToBytes :: Digest SHA256 -> BS.ByteString
digestToBytes = BA.convert

-- | Compute the lowercase hex SHA-256 digest of exact request body bytes, or
-- @\"\"@ when the body is empty.
--
-- Paymos canonical request signing defines @body_hash@ as the empty string for
-- body-less requests (never @sha256(\"\")@).
sha256Hex :: BS.ByteString -> Text
sha256Hex body
  | BS.null body = ""
  | otherwise    = TE.decodeLatin1 (B16.encode (digestToBytes (hashWith SHA256 body)))

-- | Compute the raw 32-byte HMAC-SHA256 digest over exact byte inputs.
hmacSha256Raw :: BS.ByteString -> BS.ByteString -> BS.ByteString
hmacSha256Raw secretBytes msgBytes =
  let mac :: HMAC SHA256
      mac = hmac secretBytes msgBytes
   in digestToBytes (hmacGetDigest mac)

-- | Compute the 64-character lowercase hexadecimal HMAC-SHA256 digest.
hmacSha256Hex :: BS.ByteString -> BS.ByteString -> Text
hmacSha256Hex secretBytes msgBytes =
  TE.decodeLatin1 (B16.encode (hmacSha256Raw secretBytes msgBytes))

-- | Compute the standard Base64-encoded HMAC-SHA256 digest.
hmacSha256Base64 :: BS.ByteString -> BS.ByteString -> Text
hmacSha256Base64 secretBytes msgBytes =
  TE.decodeLatin1 (B64.encode (hmacSha256Raw secretBytes msgBytes))

-- | Percent-encode UTF-8 'Text' strictly according to RFC 3986 unreserved
-- characters (@A-Z@, @a-z@, @0-9@, @-@, @.@, @_@, @~@) using uppercase hex.
--
-- Literal @+@ is encoded as @%2B@ (never space) and spaces as @%20@.
rfc3986Encode :: Text -> Text
rfc3986Encode =
  TE.decodeLatin1 . BS.concatMap encodeByte . TE.encodeUtf8
  where
    encodeByte :: Word8 -> BS.ByteString
    encodeByte w
      | isUnreserved w = BS.singleton w
      | otherwise =
          BS.pack
            [ 0x25
            , upperHexByte (shiftR w 4)
            , upperHexByte (w .&. 0x0F)
            ]

    isUnreserved :: Word8 -> Bool
    isUnreserved w =
      (w >= 0x41 && w <= 0x5A)
        || (w >= 0x61 && w <= 0x7A)
        || (w >= 0x30 && w <= 0x39)
        || w == 0x2D
        || w == 0x2E
        || w == 0x5F
        || w == 0x7E

    upperHexByte :: Word8 -> Word8
    upperHexByte n
      | n < 10    = 0x30 + n
      | otherwise = 0x41 + (n - 10)

-- | Percent-encode a single URI path segment using RFC 3986 rules.
encodePathSegment :: Text -> Text
encodePathSegment = rfc3986Encode

-- | Canonicalize a list of @(key, value)@ query pairs into a deterministic
-- RFC 3986 query string with a leading @?@ when non-empty.
--
-- Sorts lexicographically by key and then by value for repeated keys.
canonicalizeQueryPairs :: [(Text, Text)] -> Either PaymosError Text
canonicalizeQueryPairs [] = Right ""
canonicalizeQueryPairs pairs = do
  mapM_ validatePair pairs
  let sorted = sort pairs
      encoded = map (\(k, v) -> rfc3986Encode k <> "=" <> rfc3986Encode v) sorted
  Right ("?" <> T.intercalate "&" encoded)
  where
    validatePair :: (Text, Text) -> Either PaymosError ()
    validatePair (k, v)
      | T.null k || hasControlOrC1 k =
          Left (PaymosValidationError "Query parameter keys must be non-empty and contain no control characters.")
      | T.null v || hasControlOrC1 v =
          Left (PaymosValidationError "Query parameter values must be non-empty and contain no control characters.")
      | otherwise = Right ()

-- | Parse, validate, and canonicalize a raw query string according to RFC 3986.
--
-- Preserves literal @+@ as @%2B@ (never spaces), sorts keys and repeated
-- values lexicographically, and includes a leading @?@ when non-empty.
canonicalizeQueryString :: Text -> Either PaymosError Text
canonicalizeQueryString raw
  | T.null raw || raw == "?" = Right ""
  | not (T.all isAscii raw) || T.any isDisallowedQueryChar raw =
      Left (PaymosValidationError "Query string must be ASCII and contain no '#', whitespace, or control characters.")
  | otherwise = do
      let stripped = case T.stripPrefix "?" raw of
            Just rest -> rest
            Nothing   -> raw
      if T.null stripped
        then Right ""
        else
          if T.any (== '?') stripped
            then Left (PaymosValidationError "Query string must not contain multiple '?' characters.")
            else do
              decodedPairs <- mapM decodeSegment (T.splitOn "&" stripped)
              canonicalizeQueryPairs decodedPairs
  where
    isDisallowedQueryChar :: Char -> Bool
    isDisallowedQueryChar c = isControlOrC1Char c || isSpace c || c == '#'

    decodeSegment :: Text -> Either PaymosError (Text, Text)
    decodeSegment seg
      | T.null seg =
          Left (PaymosValidationError "Query string must not contain empty parameter segments.")
      | otherwise =
          let (rawKey, rest) = T.breakOn "=" seg
           in case T.uncons rest of
                Nothing ->
                  Left (PaymosValidationError "Each query parameter must be formatted as key=value.")
                Just (_, rawVal)
                  | T.null rawKey || T.null rawVal ->
                      Left (PaymosValidationError "Query parameters must have non-empty keys and values.")
                  | otherwise -> do
                      decKey <- percentDecodeStrictUtf8 rawKey
                      decVal <- percentDecodeStrictUtf8 rawVal
                      Right (decKey, decVal)

hasValidPercentEscapes :: Text -> Bool
hasValidPercentEscapes = go . T.unpack
  where
    go [] = True
    go ('%' : h1 : h2 : rest) = isAsciiHexDigit h1 && isAsciiHexDigit h2 && go rest
    go ('%' : _) = False
    go (_ : rest) = go rest

validateRawQuery :: Text -> Either PaymosError Text
validateRawQuery raw
  | T.null raw || raw == "?" = Right ""
  | not (T.all isAscii raw) || T.any isDisallowedQueryChar raw =
      Left (PaymosValidationError "Request query must be ASCII and contain no '#', whitespace, or control characters.")
  | otherwise =
      let stripped = case T.stripPrefix "?" raw of
            Just rest -> rest
            Nothing   -> raw
       in if T.null stripped
            then Right ""
            else
              if T.any (== '?') stripped
                then Left (PaymosValidationError "Request query must not contain multiple '?' characters.")
                else
                  if not (hasValidPercentEscapes stripped)
                    then Left (PaymosValidationError "Request query contains malformed percent-encoding.")
                    else Right ("?" <> stripped)
  where
    isDisallowedQueryChar c = isControlOrC1Char c || isSpace c || c == '#'

-- | Build the exact canonical Paymos string-to-sign:
-- @\"{timestamp}\\n{METHOD}\\n{path}\\n{query}\\n{body_hash}\"@.
buildStringToSign
  :: Text -- ^ Canonical positive Unix timestamp string
  -> Text -- ^ Uppercase HTTP method
  -> Text -- ^ Validated request path starting with @\/@
  -> Text -- ^ Canonical query string (with leading @?@ or empty)
  -> Text -- ^ Lowercase hex SHA-256 of body, or empty string when body is empty
  -> Text
buildStringToSign ts upperMethod path queryStr bodyHash =
  T.intercalate "\n" [ts, upperMethod, path, queryStr, bodyHash]

-- | Compute canonical Paymos HMAC-SHA256 request signing headers.
--
-- Produces:
--
-- * @X-Request-Timestamp: {timestamp}@
-- * @Authorization: HMAC-SHA256 {api_key}:{base64_signature}@
signRequest
  :: Text          -- ^ API key (@pk_*@ or @rk_*@)
  -> Text          -- ^ API secret
  -> Text          -- ^ Positive Unix timestamp in seconds (1..12 ASCII digits)
  -> Text          -- ^ HTTP method (e.g. @\"POST\"@, @\"GET\"@)
  -> Text          -- ^ Request path (e.g. @\"\/v1\/invoices\"@)
  -> Text          -- ^ Query string (e.g. @\"?limit=50\"@ or @\"\"@)
  -> BS.ByteString -- ^ Exact raw request body bytes (empty for body-less requests)
  -> Either PaymosError SignedRequest
signRequest apiKey apiSecret tsText method path rawQuery bodyBytes = do
  cleanKey    <- validateApiKey apiKey
  cleanSecret <- validateApiSecret apiSecret
  cleanTs     <- validateTimestampText tsText
  upperMethod <- validateHttpMethod method
  cleanPath   <- validateRequestPath path
  cleanQuery  <- validateRawQuery rawQuery
  let bodyHash = sha256Hex bodyBytes
      toSign   = buildStringToSign cleanTs upperMethod cleanPath cleanQuery bodyHash
      sig      = hmacSha256Base64 (TE.encodeUtf8 cleanSecret) (TE.encodeUtf8 toSign)
      auth     = "HMAC-SHA256 " <> cleanKey <> ":" <> sig
      hdrs     =
        [ (CI.mk "Authorization", TE.encodeUtf8 auth)
        , (CI.mk (TE.encodeUtf8 paymosTimestampHeader), TE.encodeUtf8 cleanTs)
        ]
  Right
    SignedRequest
      { signedTimestamp = cleanTs
      , signedBodyHash = bodyHash
      , signedStringToSign = toSign
      , signedSignature = sig
      , signedAuthorization = auth
      , signedHeaders = hdrs
      }

-- | Sign a Paymos Merchant API request using an integer timestamp and a list
-- of query parameters that are automatically canonicalized per RFC 3986.
signRequestWithParams
  :: Text            -- ^ API key
  -> Text            -- ^ API secret
  -> Int64           -- ^ Positive Unix timestamp in seconds
  -> Text            -- ^ HTTP method
  -> Text            -- ^ Request path
  -> [(Text, Text)]  -- ^ Query parameters (sorted and RFC 3986-encoded)
  -> BS.ByteString   -- ^ Exact raw request body bytes
  -> Either PaymosError SignedRequest
signRequestWithParams apiKey apiSecret tsInt method path queryParams bodyBytes = do
  tsText   <- validateTimestampInt tsInt
  queryStr <- canonicalizeQueryPairs queryParams
  signRequest apiKey apiSecret tsText method path queryStr bodyBytes
