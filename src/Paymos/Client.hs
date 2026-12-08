{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Paymos.Client
-- Description : Typed Merchant API HTTP client with anti-SSRF, no-redirect, bounded reads, and safe retries
-- Copyright   : (c) 2026 Paymos Labs
-- License     : MIT
-- Maintainer  : support@paymos.io
--
-- Official Haskell client for the Paymos custodial Merchant API (@\/v1\/*@).
--
-- Both Sandbox (@pk_test_*@ \/ @rk_test_*@) and Production (@pk_live_*@ \/ @rk_live_*@)
-- credentials use the single base URL <https://api.paymos.io>.
--
-- Security guarantees enforced on every request:
--
-- * HTTPS-only anti-SSRF base URL validation ('normalizeBaseUrl')
-- * HTTP redirects disabled (@redirectCount = 0@) so @Authorization@ never
--   leaks to a redirected host
-- * Bounded response body streaming (default 10 MiB cap)
-- * Fresh canonical HMAC-SHA256 signing per attempt
-- * Safe idempotent retries (@GET@\/@HEAD@\/@OPTIONS@ on @5xx@ and transport
--   errors; @GET@\/@HEAD@\/@OPTIONS@\/@POST@ on @429@ with bounded @Retry-After@)
module Paymos.Client
  ( -- * Transport abstraction and client configuration
    TransportRequest (..)
  , TransportResponse (..)
  , HttpTransport
  , ClientConfig (..)
  , defaultClientConfig
  , PaymosClient
  , clientBaseUrl
  , newClient
  , newClientWithManager
  , newClientWithTransport

    -- * Low-level signed request execution and pagination
  , requestJson
  , parseRetryAfterSeconds
  , formatHttpException
  , paginateCursor
  , paginateCursorFrom

    -- * Pure request validators
  , validateCreateInvoiceRequest
  , validateCreateRefundRequest
  , validateCancelReason

    -- * Merchant API operations
  , getServerTime
  , createInvoice
  , getInvoice
  , listInvoices
  , cancelInvoice
  , confirmInvoicePayment
  , simulateInvoicePayment
  , createRefund
  , getRefund
  , listRefunds
  , simulateRefund
  , getBalances
  ) where

import Control.Concurrent (threadDelay)
import Control.Exception (try)
import Data.Aeson (FromJSON, eitherDecodeStrict', encode, object, (.=))
import Data.Bits (shiftL)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import qualified Data.CaseInsensitive as CI
import Data.Char (ord)
import Data.Int (Int64)
import Data.Maybe (catMaybes)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Time.Clock (UTCTime, diffUTCTime)
import Data.Time.Clock.POSIX (POSIXTime, getPOSIXTime, posixSecondsToUTCTime)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import qualified Network.HTTP.Client as HTTP
import Network.HTTP.Client.TLS (newTlsManager)
import Network.HTTP.Types.Header (ResponseHeaders)
import Network.HTTP.Types.Status (statusCode)
import Network.URI (URI (..), parseURI)

import Paymos.Crypto
  ( canonicalizeQueryPairs
  , encodePathSegment
  , signRequest
  , signedAuthorization
  , signedTimestamp
  )
import Paymos.Types
  ( ApiErrorInfo (..)
  , Balance
  , CreateInvoiceRequest (..)
  , CreateRefundRequest (..)
  , CursorPage (..)
  , Invoice
  , InvoiceListItem
  , InvoiceListParams (..)
  , InvoiceProduct (..)
  , InvoiceSimulationStage
  , PaymosError (..)
  , Refund
  , RefundListParams (..)
  , RefundSimulationStatus
  , ServerTime
  , apiErrorKindFromStatus
  , defaultBaseDelayMs
  , defaultBaseUrl
  , defaultMaxRetries
  , defaultTimeoutSeconds
  , defaultUserAgent
  , invoiceStatusToText
  , isAcceptedCryptoAsset
  , maxResponseBytes
  , maxRetryDelayMs
  , maxTimeoutSeconds
  , parseProblemDetails
  , paymosTimestampHeader
  , withdrawalStatusToText
  )
import Paymos.Validation
  ( hasControlOrC1
  , hasNul
  , isAsciiDigit
  , isValidNonNegativeDecimal
  , isValidPositiveDecimal
  , normalizeBaseUrl
  , requirePathId
  , utf16Length
  , validateApiKey
  , validateApiSecret
  , validateHttpMethod
  , validateRequestPath
  , validateTimestampInt
  )

-- ---------------------------------------------------------------------------
-- Transport and client configuration
-- ---------------------------------------------------------------------------

-- | Low-level HTTP request passed to an 'HttpTransport'.
data TransportRequest = TransportRequest
  { trReqMethod         :: !BS.ByteString
  , trReqUrl            :: !Text
  , trReqHeaders        :: !ResponseHeaders
  , trReqBody           :: !(Maybe BS.ByteString)
  , trReqTimeoutSeconds :: !Int
  } deriving (Eq, Show)

-- | Low-level HTTP response returned by an 'HttpTransport'.
data TransportResponse = TransportResponse
  { trRespStatus  :: !Int
  , trRespHeaders :: !ResponseHeaders
  , trRespBody    :: !BS.ByteString
  } deriving (Eq, Show)

-- | Pluggable HTTP transport callback (defaults to @http-client-tls@ with
-- redirects disabled and bounded body streaming).
type HttpTransport = TransportRequest -> IO (Either PaymosError TransportResponse)

-- | Configuration for constructing a 'PaymosClient'.
data ClientConfig = ClientConfig
  { cfgApiKey           :: !Text
  , cfgApiSecret        :: !Text
  , cfgBaseUrl          :: !Text
  , cfgTimeoutSeconds   :: !Int
  , cfgMaxRetries       :: !Int
  , cfgBaseDelayMs      :: !Int
  , cfgMaxResponseBytes :: !Int
  , cfgUserAgent        :: !Text
  , cfgTransport        :: !(Maybe HttpTransport)
  , cfgClock            :: !(Maybe (IO Int64))
  , cfgSleepMs          :: !(Maybe (Int -> IO ()))
  }

-- | Default 'ClientConfig' targeting <https://api.paymos.io> with 30s timeout,
-- 2 retries, 150ms backoff base delay, and 10 MiB response cap.
defaultClientConfig
  :: Text -- ^ Paymos API key (@pk_*@ or @rk_*@)
  -> Text -- ^ Paymos API secret
  -> ClientConfig
defaultClientConfig apiKey apiSecret =
  ClientConfig
    { cfgApiKey = apiKey
    , cfgApiSecret = apiSecret
    , cfgBaseUrl = defaultBaseUrl
    , cfgTimeoutSeconds = defaultTimeoutSeconds
    , cfgMaxRetries = defaultMaxRetries
    , cfgBaseDelayMs = defaultBaseDelayMs
    , cfgMaxResponseBytes = maxResponseBytes
    , cfgUserAgent = defaultUserAgent
    , cfgTransport = Nothing
    , cfgClock = Nothing
    , cfgSleepMs = Nothing
    }

-- | Validated, thread-safe Paymos Merchant API client.
data PaymosClient = PaymosClient
  { clientApiKey           :: !Text
  , clientApiSecret        :: !Text
  , clientNormalizedBase   :: !Text
  , clientBaseUri          :: !URI
  , clientTimeoutSeconds   :: !Int
  , clientMaxRetries       :: !Int
  , clientBaseDelayMs      :: !Int
  , clientMaxResponseBytes :: !Int
  , clientUserAgent        :: !Text
  , clientTransport        :: !HttpTransport
  , clientClock            :: !(IO Int64)
  , clientSleepMs          :: !(Int -> IO ())
  }

-- | Return the validated, normalized HTTPS root origin configured on the client.
clientBaseUrl :: PaymosClient -> Text
clientBaseUrl = clientNormalizedBase

-- | Construct a 'PaymosClient' backed by a freshly allocated TLS 'HTTP.Manager'
-- (unless 'cfgTransport' is provided in 'ClientConfig').
newClient :: ClientConfig -> IO (Either PaymosError PaymosClient)
newClient cfg =
  case cfgTransport cfg of
    Just customTransport -> pure (newClientWithTransport customTransport cfg)
    Nothing -> do
      manager <- newTlsManager
      pure (newClientWithManager manager cfg)

-- | Construct a 'PaymosClient' reusing an existing TLS 'HTTP.Manager'.
newClientWithManager :: HTTP.Manager -> ClientConfig -> Either PaymosError PaymosClient
newClientWithManager manager cfg =
  let transport =
        case cfgTransport cfg of
          Just custom -> custom
          Nothing     -> httpClientTransport manager (cfgMaxResponseBytes cfg)
   in newClientWithTransport transport cfg

-- | Construct a 'PaymosClient' using an explicit 'HttpTransport' (ideal for
-- deterministic offline testing).
newClientWithTransport :: HttpTransport -> ClientConfig -> Either PaymosError PaymosClient
newClientWithTransport transport cfg = do
  cleanKey    <- validateApiKey (cfgApiKey cfg)
  cleanSecret <- validateApiSecret (cfgApiSecret cfg)
  normBase    <- normalizeBaseUrl (cfgBaseUrl cfg)
  baseUri     <-
    case parseURI (T.unpack normBase) of
      Just u  -> Right u
      Nothing -> Left (PaymosConfigurationError "Failed to parse normalized base_url.")
  if cfgTimeoutSeconds cfg <= 0 || cfgTimeoutSeconds cfg > maxTimeoutSeconds
    then Left (PaymosConfigurationError "timeout_seconds must be between 1 and 2147.")
    else Right ()
  if cfgMaxRetries cfg < 0
    then Left (PaymosConfigurationError "max_retries must be non-negative.")
    else Right ()
  if cfgBaseDelayMs cfg < 0
    then Left (PaymosConfigurationError "base_delay_ms must be non-negative.")
    else Right ()
  if cfgMaxResponseBytes cfg <= 0
    then Left (PaymosConfigurationError "max_response_bytes must be positive.")
    else Right ()
  if T.null (T.strip (cfgUserAgent cfg)) || hasControlOrC1 (cfgUserAgent cfg)
    then Left (PaymosConfigurationError "user_agent must be non-empty and contain no control characters.")
    else Right ()
  let clk =
        case cfgClock cfg of
          Just c  -> c
          Nothing -> (floor :: POSIXTime -> Int64) <$> getPOSIXTime
      slp =
        case cfgSleepMs cfg of
          Just s  -> s
          Nothing -> \ms -> threadDelay (ms * 1000)
  Right
    PaymosClient
      { clientApiKey = cleanKey
      , clientApiSecret = cleanSecret
      , clientNormalizedBase = normBase
      , clientBaseUri = baseUri
      , clientTimeoutSeconds = cfgTimeoutSeconds cfg
      , clientMaxRetries = cfgMaxRetries cfg
      , clientBaseDelayMs = cfgBaseDelayMs cfg
      , clientMaxResponseBytes = cfgMaxResponseBytes cfg
      , clientUserAgent = T.strip (cfgUserAgent cfg)
      , clientTransport = transport
      , clientClock = clk
      , clientSleepMs = slp
      }

-- ---------------------------------------------------------------------------
-- Default http-client-tls transport (no redirects, bounded body reads)
-- ---------------------------------------------------------------------------

-- | Format an 'HTTP.HttpException' safely without disclosing request headers
-- or signed credentials (including 'HTTP.InvalidRequestHeader').
formatHttpException :: HTTP.HttpException -> Text
formatHttpException (HTTP.InvalidUrlException _ reason) =
  "Invalid request URL: " <> T.pack reason
formatHttpException (HTTP.HttpExceptionRequest _ (HTTP.InvalidRequestHeader _)) =
  "HTTP transport error: InvalidRequestHeader <redacted>"
formatHttpException (HTTP.HttpExceptionRequest _ (HTTP.InvalidProxyEnvironmentVariable _ _)) =
  "HTTP transport error: InvalidProxyEnvironmentVariable <redacted>"
formatHttpException (HTTP.HttpExceptionRequest _ content) =
  "HTTP transport error: " <> T.pack (show content)

readBoundedBody :: Int -> HTTP.BodyReader -> IO (Either PaymosError BS.ByteString)
readBoundedBody limit reader = go 0 []
  where
    go :: Int -> [BS.ByteString] -> IO (Either PaymosError BS.ByteString)
    go !total acc = do
      chunk <- HTTP.brRead reader
      if BS.null chunk
        then pure (Right (BS.concat (reverse acc)))
        else
          let nextTotal = total + BS.length chunk
           in if nextTotal > limit
                then pure (Left (PaymosResponseTooLargeError limit))
                else go nextTotal (chunk : acc)

httpClientTransport :: HTTP.Manager -> Int -> HttpTransport
httpClientTransport manager limit req = do
  outcome <- try execute :: IO (Either HTTP.HttpException (Either PaymosError TransportResponse))
  pure $ case outcome of
    Left exc -> Left (PaymosTransportError (formatHttpException exc))
    Right res -> res
  where
    execute :: IO (Either PaymosError TransportResponse)
    execute = do
      baseReq <- HTTP.parseRequest (T.unpack (trReqUrl req))
      let httpReq =
            baseReq
              { HTTP.method = trReqMethod req
              , HTTP.requestHeaders = trReqHeaders req
              , HTTP.requestBody =
                  case trReqBody req of
                    Nothing -> HTTP.RequestBodyBS BS.empty
                    Just bs -> HTTP.RequestBodyBS bs
              , HTTP.redirectCount = 0
              , HTTP.responseTimeout =
                  HTTP.responseTimeoutMicro $
                    fromInteger
                      (min (toInteger (maxBound :: Int)) (toInteger (trReqTimeoutSeconds req) * 1000000))
              , HTTP.checkResponse = \_ _ -> pure ()
              }
      HTTP.withResponse httpReq manager $ \resp -> do
        let st = statusCode (HTTP.responseStatus resp)
            hdrs = HTTP.responseHeaders resp
        eBody <- readBoundedBody limit (HTTP.responseBody resp)
        pure $ case eBody of
          Left err   -> Left err
          Right body ->
            Right
              TransportResponse
                { trRespStatus = st
                , trRespHeaders = hdrs
                , trRespBody = body
                }

-- ---------------------------------------------------------------------------
-- Retry-After parsing, backoff, and signed request execution
-- ---------------------------------------------------------------------------

maxParsedRetryAfterSeconds :: Integer
maxParsedRetryAfterSeconds = 86400

-- | Parse an HTTP @Retry-After@ header (integer delta-seconds or RFC 7231
-- IMF-fixdate) into a non-negative integer number of seconds, capped at 86400s.
parseRetryAfterSeconds :: UTCTime -> ResponseHeaders -> Maybe Int
parseRetryAfterSeconds nowUtc hdrs =
  case lookup (CI.mk "Retry-After") hdrs of
    Nothing -> Nothing
    Just rawVal ->
      case TE.decodeUtf8' rawVal of
        Left _ -> Nothing
        Right txt ->
          let trimmed = T.strip txt
           in if T.null trimmed
                then Nothing
                else
                  if T.all isAsciiDigit trimmed
                    then Just (parseDeltaSeconds trimmed)
                    else parseHttpDate nowUtc trimmed
  where
    parseDeltaSeconds :: Text -> Int
    parseDeltaSeconds digits =
      let stripped = T.dropWhile (== '0') digits
       in if T.null stripped
            then 0
            else
              if T.length stripped > 10
                then fromInteger maxParsedRetryAfterSeconds
                else
                  let parsed = T.foldl' (\acc ch -> acc * 10 + toInteger (ord ch - ord '0')) 0 stripped
                   in fromInteger (min maxParsedRetryAfterSeconds parsed)

    parseHttpDate :: UTCTime -> Text -> Maybe Int
    parseHttpDate currentUtc rawDate =
      case parseTimeM True defaultTimeLocale "%a, %d %b %Y %H:%M:%S GMT" (T.unpack rawDate) of
        Nothing -> Nothing
        Just targetUtc ->
          let diff = diffUTCTime targetUtc currentUtc
           in if diff <= 0
                then Just 0
                else
                  let secs = ceiling diff :: Integer
                   in Just (fromInteger (min maxParsedRetryAfterSeconds secs))

isIdempotentMethod :: Text -> Bool
isIdempotentMethod "GET"     = True
isIdempotentMethod "HEAD"    = True
isIdempotentMethod "OPTIONS" = True
isIdempotentMethod _         = False

isRetryable429Method :: Text -> Bool
isRetryable429Method "POST" = True
isRetryable429Method m      = isIdempotentMethod m

computeBackoffMs :: Int -> Int -> Int
computeBackoffMs baseMs attempt =
  let cappedAttempt = min (max 0 attempt) 20
      factor        = shiftL (1 :: Integer) cappedAttempt
      rawDelay      = toInteger (max 0 baseMs) * factor
   in fromInteger (min (toInteger maxRetryDelayMs) rawDelay)

verifyTargetOrigin :: URI -> Text -> Either PaymosError ()
verifyTargetOrigin baseUri fullUrl =
  case parseURI (T.unpack fullUrl) of
    Nothing ->
      Left (PaymosConfigurationError "Constructed request URL is malformed.")
    Just targetUri ->
      if uriScheme targetUri == uriScheme baseUri
        && uriAuthority targetUri == uriAuthority baseUri
        then Right ()
        else Left (PaymosConfigurationError "Constructed request URL does not match configured base_url origin.")

clientUtcNow :: PaymosClient -> IO UTCTime
clientUtcNow client = posixSecondsToUTCTime . fromIntegral <$> clientClock client

-- | Execute a signed Merchant API request and decode the JSON response.
requestJson
  :: FromJSON a
  => PaymosClient
  -> Text           -- ^ HTTP method (e.g. @\"GET\"@, @\"POST\"@)
  -> Text           -- ^ Request path starting with @\/@
  -> [(Text, Text)] -- ^ Query parameters (canonicalized per RFC 3986)
  -> Maybe BS.ByteString -- ^ Optional raw UTF-8 JSON request body
  -> IO (Either PaymosError a)
requestJson client rawMethod rawPath queryParams mBody =
  case prepareRequest of
    Left err -> pure (Left err)
    Right (upperMethod, cleanPath, queryStr, fullUrl) ->
      attemptLoop upperMethod cleanPath queryStr fullUrl 0
  where
    prepareRequest :: Either PaymosError (Text, Text, Text, Text)
    prepareRequest = do
      upperMethod <- validateHttpMethod rawMethod
      cleanPath   <- validateRequestPath rawPath
      queryStr    <- canonicalizeQueryPairs queryParams
      let fullUrl = clientNormalizedBase client <> cleanPath <> queryStr
      verifyTargetOrigin (clientBaseUri client) fullUrl
      Right (upperMethod, cleanPath, queryStr, fullUrl)

    attemptLoop :: FromJSON a => Text -> Text -> Text -> Text -> Int -> IO (Either PaymosError a)
    attemptLoop upperMethod cleanPath queryStr fullUrl attempt = do
      tsInt <- clientClock client
      let bodyBytes = maybe BS.empty id mBody
      case validateTimestampInt tsInt >>= \tsText ->
        signRequest
          (clientApiKey client)
          (clientApiSecret client)
          tsText
          upperMethod
          cleanPath
          queryStr
          bodyBytes of
        Left err -> pure (Left err)
        Right signed -> do
          let baseHeaders =
                [ (CI.mk "Authorization", TE.encodeUtf8 (signedAuthorization signed))
                , (CI.mk (TE.encodeUtf8 paymosTimestampHeader), TE.encodeUtf8 (signedTimestamp signed))
                , (CI.mk "Accept", "application/json")
                , (CI.mk "User-Agent", TE.encodeUtf8 (clientUserAgent client))
                ]
              reqHeaders =
                case mBody of
                  Just _  -> baseHeaders <> [(CI.mk "Content-Type", "application/json")]
                  Nothing -> baseHeaders
              trReq =
                TransportRequest
                  { trReqMethod = TE.encodeUtf8 upperMethod
                  , trReqUrl = fullUrl
                  , trReqHeaders = reqHeaders
                  , trReqBody = mBody
                  , trReqTimeoutSeconds = clientTimeoutSeconds client
                  }
          trOutcome <- clientTransport client trReq
          case trOutcome of
            Left err@(PaymosTransportError _)
              | attempt < clientMaxRetries client && isIdempotentMethod upperMethod -> do
                  let delayMs = computeBackoffMs (clientBaseDelayMs client) attempt
                  if delayMs > 0 then clientSleepMs client delayMs else pure ()
                  attemptLoop upperMethod cleanPath queryStr fullUrl (attempt + 1)
              | otherwise -> pure (Left err)
            Left otherErr -> pure (Left otherErr)
            Right resp ->
              if BS.length (trRespBody resp) > clientMaxResponseBytes client
                then pure (Left (PaymosResponseTooLargeError (clientMaxResponseBytes client)))
                else do
                  let st = trRespStatus resp
                      shouldRetry =
                        (st == 429 && isRetryable429Method upperMethod)
                          || (st >= 500 && st <= 599 && isIdempotentMethod upperMethod)
                  if attempt < clientMaxRetries client && shouldRetry
                    then do
                      nowUtc <- clientUtcNow client
                      let retryAfterMs =
                            case parseRetryAfterSeconds nowUtc (trRespHeaders resp) of
                              Nothing -> 0
                              Just s  ->
                                fromInteger
                                  (min (toInteger maxRetryDelayMs) (toInteger s * 1000))
                          backoffMs = computeBackoffMs (clientBaseDelayMs client) attempt
                          delayMs = min maxRetryDelayMs (max backoffMs retryAfterMs)
                      if delayMs > 0 then clientSleepMs client delayMs else pure ()
                      attemptLoop upperMethod cleanPath queryStr fullUrl (attempt + 1)
                    else
                      if st < 200 || st >= 300
                        then do
                          nowUtc <- clientUtcNow client
                          let prob = parseProblemDetails (trRespBody resp) (Just st)
                              retrySecs = parseRetryAfterSeconds nowUtc (trRespHeaders resp)
                              rawText =
                                case TE.decodeUtf8' (trRespBody resp) of
                                  Right t -> t
                                  Left _  -> TE.decodeLatin1 (trRespBody resp)
                          pure $
                            Left $
                              PaymosApiError
                                ApiErrorInfo
                                  { apiErrorStatus = st
                                  , apiErrorKind = apiErrorKindFromStatus st
                                  , apiErrorProblem = prob
                                  , apiErrorRetryAfterSeconds = retrySecs
                                  , apiErrorRawBody = rawText
                                  }
                        else
                          case eitherDecodeStrict' (trRespBody resp) of
                            Left decodeMsg ->
                              pure (Left (PaymosDecodeError ("Failed to decode Paymos API JSON response: " <> T.pack decodeMsg)))
                            Right val -> pure (Right val)

-- ---------------------------------------------------------------------------
-- Pure request validation helpers
-- ---------------------------------------------------------------------------

maxInt32 :: Int
maxInt32 = 2147483647

requireNonEmptyField :: Text -> Text -> Either PaymosError Text
requireNonEmptyField fieldName rawVal
  | hasNul rawVal || hasControlOrC1 rawVal =
      Left (PaymosValidationError ("Parameter '" <> fieldName <> "' must not contain control characters."))
  | otherwise =
      let trimmed = T.strip rawVal
       in if T.null trimmed
            then Left (PaymosValidationError ("Parameter '" <> fieldName <> "' must be non-empty."))
            else Right trimmed

optionalFilterField :: Text -> Maybe Text -> Either PaymosError (Maybe Text)
optionalFilterField _ Nothing = Right Nothing
optionalFilterField fieldName (Just rawVal) = Just <$> requireNonEmptyField fieldName rawVal

validateInvoiceProduct :: InvoiceProduct -> Either PaymosError InvoiceProduct
validateInvoiceProduct prod
  | hasNul (productTitle prod) || T.null (T.strip (productTitle prod)) =
      Left (PaymosValidationError "products[].title must be non-empty and contain no NUL bytes.")
  | T.length (productTitle prod) > 200 =
      Left (PaymosValidationError "products[].title must be at most 200 Unicode scalar values.")
  | productQuantity prod < 1 || productQuantity prod > maxInt32 =
      Left (PaymosValidationError "products[].quantity must be between 1 and 2147483647.")
  | not (isValidNonNegativeDecimal (productUnitAmount prod)) =
      Left (PaymosValidationError "products[].unit_amount must be a non-negative decimal string without whitespace (1..20 int digits, 0..18 frac digits).")
  | otherwise = do
      cleanDesc <-
        case productDescription prod of
          Nothing -> Right Nothing
          Just d
            | hasNul d ->
                Left (PaymosValidationError "products[].description must not contain NUL bytes.")
            | otherwise ->
                let trimmedDesc = T.strip d
                 in if T.null trimmedDesc
                      then Right Nothing
                      else
                        if T.length trimmedDesc > 2000
                          then Left (PaymosValidationError "products[].description must be at most 2000 Unicode scalar values.")
                          else Right (Just trimmedDesc)
      Right
        InvoiceProduct
          { productTitle = T.strip (productTitle prod)
          , productDescription = cleanDesc
          , productQuantity = productQuantity prod
          , productUnitAmount = productUnitAmount prod
          }

-- | Validate and normalize a 'CreateInvoiceRequest' prior to serialization.
--
-- Enforces:
--
-- * Strictly positive decimal @amount@ without leading\/trailing whitespace
-- * Non-empty @external_order_id@ of 1..128 UTF-16 code units without NUL bytes
-- * @network@ MUST be 'Nothing' for fiat currencies (only accepted crypto
--   assets @USDT@, @USDC@, @USD1@, @DAI@, @XAUT@ may pin a deposit network)
-- * @customer_fee_percent@ within @0..100@ when supplied
-- * @client_id@ at most 200 UTF-16 code units without NUL bytes
-- * @products@ list of 1..50 validated 'InvoiceProduct' items when supplied
validateCreateInvoiceRequest :: CreateInvoiceRequest -> Either PaymosError CreateInvoiceRequest
validateCreateInvoiceRequest req = do
  cleanProject <- requireNonEmptyField "project_id" (createInvoiceProjectId req)
  if not (isValidPositiveDecimal (createInvoiceAmount req))
    then
      Left $
        PaymosValidationError
          "Parameter 'amount' must be a strictly positive decimal string without whitespace (1..20 int digits, 0..18 frac digits)."
    else Right ()
  cleanCurrency <- T.toUpper <$> requireNonEmptyField "currency" (createInvoiceCurrency req)
  let rawExtId = createInvoiceExternalOrderId req
  if hasNul rawExtId || T.null (T.strip rawExtId) || utf16Length rawExtId > 128
    then
      Left $
        PaymosValidationError
          "Parameter 'external_order_id' must be 1 to 128 UTF-16 code units without NUL bytes."
    else Right ()
  cleanNetwork <-
    case createInvoiceNetwork req of
      Nothing -> Right Nothing
      Just rawNet -> do
        trimmedNet <- requireNonEmptyField "network" rawNet
        if not (isAcceptedCryptoAsset cleanCurrency)
          then
            Left $
              PaymosValidationError
                "Parameter 'network' cannot be set for fiat-priced invoices; omit 'network' for fiat currencies."
          else Right (Just (T.toUpper trimmedNet))
  case createInvoiceCustomerFeePercent req of
    Just pct | pct < 0 || pct > 100 ->
      Left (PaymosValidationError "Parameter 'customer_fee_percent' must be between 0 and 100.")
    _ -> Right ()
  cleanClientId <-
    case createInvoiceClientId req of
      Nothing -> Right Nothing
      Just rawCid
        | hasNul rawCid ->
            Left (PaymosValidationError "Parameter 'client_id' must not contain NUL bytes.")
        | utf16Length rawCid > 200 ->
            Left (PaymosValidationError "Parameter 'client_id' must be at most 200 UTF-16 code units.")
        | T.null (T.strip rawCid) -> Right Nothing
        | otherwise -> Right (Just (T.strip rawCid))
  cleanProducts <-
    case createInvoiceProducts req of
      Nothing -> Right Nothing
      Just items
        | null items || length items > 50 ->
            Left (PaymosValidationError "Parameter 'products' must contain between 1 and 50 items.")
        | otherwise -> Just <$> mapM validateInvoiceProduct items
  Right
    CreateInvoiceRequest
      { createInvoiceProjectId = cleanProject
      , createInvoiceAmount = createInvoiceAmount req
      , createInvoiceCurrency = cleanCurrency
      , createInvoiceExternalOrderId = T.strip rawExtId
      , createInvoiceNetwork = cleanNetwork
      , createInvoiceCustomerFeePercent = createInvoiceCustomerFeePercent req
      , createInvoiceClientId = cleanClientId
      , createInvoiceProducts = cleanProducts
      }

-- | Validate an invoice cancellation reason (1..500 UTF-16 code units, non-blank,
-- no NUL bytes).
validateCancelReason :: Text -> Either PaymosError Text
validateCancelReason rawReason
  | hasNul rawReason || T.null (T.strip rawReason) || utf16Length rawReason > 500 =
      Left $
        PaymosValidationError
          "Parameter 'reason' is required and must be 1 to 500 UTF-16 code units without NUL bytes."
  | otherwise = Right (T.strip rawReason)

-- | Validate a 'CreateRefundRequest' prior to serialization.
--
-- Requires @invoice_id@, @mode@, and non-empty @external_order_id@ (1..200
-- UTF-16 code units, no NUL bytes).
validateCreateRefundRequest :: CreateRefundRequest -> Either PaymosError CreateRefundRequest
validateCreateRefundRequest req = do
  cleanInvoiceId <- requireNonEmptyField "invoice_id" (createRefundInvoiceId req)
  let rawExtId = createRefundExternalOrderId req
  if hasNul rawExtId || T.null (T.strip rawExtId) || utf16Length rawExtId > 200
    then
      Left $
        PaymosValidationError
          "Parameter 'external_order_id' is required and must be 1 to 200 UTF-16 code units without NUL bytes."
    else Right ()
  Right
    CreateRefundRequest
      { createRefundInvoiceId = cleanInvoiceId
      , createRefundMode = createRefundMode req
      , createRefundExternalOrderId = T.strip rawExtId
      }

validateStatusFilters :: [Text] -> Either PaymosError [Text]
validateStatusFilters [] =
  Left (PaymosValidationError "Status filter list cannot be empty.")
validateStatusFilters statuses = go Set.empty [] statuses
  where
    go _ acc [] = Right (reverse acc)
    go seen acc (s : rest)
      | hasNul s || hasControlOrC1 s || T.null (T.strip s) =
          Left (PaymosValidationError "Each status filter must be non-empty without control characters.")
      | otherwise =
          let clean = T.strip s
           in if Set.member clean seen
                then Left (PaymosValidationError ("Duplicate status filter: " <> clean))
                else go (Set.insert clean seen) (clean : acc) rest

-- ---------------------------------------------------------------------------
-- Merchant API operations
-- ---------------------------------------------------------------------------

-- | Fetch Paymos server Unix time via @GET \/v1\/time@.
getServerTime :: PaymosClient -> IO (Either PaymosError ServerTime)
getServerTime client = requestJson client "GET" "/v1/time" [] Nothing

-- | Create an invoice via @POST \/v1\/invoices@.
createInvoice :: PaymosClient -> CreateInvoiceRequest -> IO (Either PaymosError Invoice)
createInvoice client req =
  case validateCreateInvoiceRequest req of
    Left err -> pure (Left err)
    Right cleanReq ->
      let bodyBytes = BL.toStrict (encode cleanReq)
       in requestJson client "POST" "/v1/invoices" [] (Just bodyBytes)

-- | Retrieve an invoice by identifier via @GET \/v1\/invoices\/{id}@.
getInvoice :: PaymosClient -> Text -> IO (Either PaymosError Invoice)
getInvoice client invId =
  case requirePathId "invoice_id" invId of
    Left err -> pure (Left err)
    Right cleanId ->
      requestJson client "GET" ("/v1/invoices/" <> encodePathSegment cleanId) [] Nothing

-- | List one cursor-paginated page of invoices via @GET \/v1\/invoices@.
listInvoices :: PaymosClient -> InvoiceListParams -> IO (Either PaymosError (CursorPage InvoiceListItem))
listInvoices client params =
  case buildParams of
    Left err    -> pure (Left err)
    Right pairs -> requestJson client "GET" "/v1/invoices" pairs Nothing
  where
    buildParams :: Either PaymosError [(Text, Text)]
    buildParams = do
      mLimit <-
        case invoiceListLimit params of
          Nothing -> Right Nothing
          Just l
            | l < 1 || l > 100 ->
                Left (PaymosValidationError "Parameter 'limit' must be between 1 and 100.")
            | otherwise -> Right (Just ("limit", T.pack (show l)))
      mCursor <- fmap (\v -> ("cursor", v)) <$> optionalFilterField "cursor" (invoiceListCursor params)
      mExtId  <- fmap (\v -> ("external_order_id", v)) <$> optionalFilterField "external_order_id" (invoiceListExternalOrderId params)
      mProjId <- fmap (\v -> ("project_id", v)) <$> optionalFilterField "project_id" (invoiceListProjectId params)
      mFrom <-
        case invoiceListCreatedFrom params of
          Nothing -> Right Nothing
          Just v
            | v < 0     -> Left (PaymosValidationError "Parameter 'created_from' must be non-negative.")
            | otherwise -> Right (Just ("created_from", T.pack (show v)))
      mTo <-
        case invoiceListCreatedTo params of
          Nothing -> Right Nothing
          Just v
            | v < 0     -> Left (PaymosValidationError "Parameter 'created_to' must be non-negative.")
            | otherwise -> Right (Just ("created_to", T.pack (show v)))
      statusPairs <-
        case invoiceListStatus params of
          Nothing -> Right []
          Just sts ->
            map (\s -> ("status", s)) <$> validateStatusFilters (map invoiceStatusToText sts)
      Right (catMaybes [mLimit, mCursor, mExtId, mProjId, mFrom, mTo] <> statusPairs)

-- | Cancel an invoice via @POST \/v1\/invoices\/{id}\/cancel@.
--
-- Requires a non-empty cancellation @reason@ of 1 to 500 UTF-16 code units.
cancelInvoice :: PaymosClient -> Text -> Text -> IO (Either PaymosError Invoice)
cancelInvoice client invId rawReason =
  case (,) <$> requirePathId "invoice_id" invId <*> validateCancelReason rawReason of
    Left err -> pure (Left err)
    Right (cleanId, cleanReason) ->
      let path = "/v1/invoices/" <> encodePathSegment cleanId <> "/cancel"
          bodyBytes = BL.toStrict (encode (object ["reason" .= cleanReason]))
       in requestJson client "POST" path [] (Just bodyBytes)

-- | Confirm the customer's selected crypto asset and network on an invoice via
-- @POST \/v1\/invoices\/{id}\/confirm-payment@ (Host-to-Host flow).
confirmInvoicePayment :: PaymosClient -> Text -> Text -> Text -> IO (Either PaymosError Invoice)
confirmInvoicePayment client invId rawCurrency rawNetwork =
  case (,,)
    <$> requirePathId "invoice_id" invId
    <*> (T.toUpper <$> requireNonEmptyField "currency" rawCurrency)
    <*> (T.toUpper <$> requireNonEmptyField "network" rawNetwork) of
    Left err -> pure (Left err)
    Right (cleanId, cleanCurrency, cleanNetwork) ->
      let path = "/v1/invoices/" <> encodePathSegment cleanId <> "/confirm-payment"
          bodyBytes =
            BL.toStrict
              (encode (object ["currency" .= cleanCurrency, "network" .= cleanNetwork]))
       in requestJson client "POST" path [] (Just bodyBytes)

-- | Simulate a payment lifecycle stage on a Sandbox invoice via
-- @POST \/v1\/sandbox\/invoices\/{id}\/simulate-payment@.
simulateInvoicePayment :: PaymosClient -> Text -> InvoiceSimulationStage -> IO (Either PaymosError Invoice)
simulateInvoicePayment client invId stage =
  case requirePathId "invoice_id" invId of
    Left err -> pure (Left err)
    Right cleanId ->
      let path = "/v1/sandbox/invoices/" <> encodePathSegment cleanId <> "/simulate-payment"
          bodyBytes = BL.toStrict (encode (object ["stage" .= stage]))
       in requestJson client "POST" path [] (Just bodyBytes)

-- | Create a server-calculated invoice refund via @POST \/v1\/refunds@.
createRefund :: PaymosClient -> CreateRefundRequest -> IO (Either PaymosError Refund)
createRefund client req =
  case validateCreateRefundRequest req of
    Left err -> pure (Left err)
    Right cleanReq ->
      let bodyBytes = BL.toStrict (encode cleanReq)
       in requestJson client "POST" "/v1/refunds" [] (Just bodyBytes)

-- | Retrieve a refund by its withdrawal identifier via @GET \/v1\/refunds\/{id}@.
getRefund :: PaymosClient -> Text -> IO (Either PaymosError Refund)
getRefund client refId =
  case requirePathId "refund_id" refId of
    Left err -> pure (Left err)
    Right cleanId ->
      requestJson client "GET" ("/v1/refunds/" <> encodePathSegment cleanId) [] Nothing

-- | List one cursor-paginated page of refunds via @GET \/v1\/refunds@.
listRefunds :: PaymosClient -> RefundListParams -> IO (Either PaymosError (CursorPage Refund))
listRefunds client params =
  case buildParams of
    Left err    -> pure (Left err)
    Right pairs -> requestJson client "GET" "/v1/refunds" pairs Nothing
  where
    buildParams :: Either PaymosError [(Text, Text)]
    buildParams = do
      mLimit <-
        case refundListLimit params of
          Nothing -> Right Nothing
          Just l
            | l < 1 || l > 100 ->
                Left (PaymosValidationError "Parameter 'limit' must be between 1 and 100.")
            | otherwise -> Right (Just ("limit", T.pack (show l)))
      mCursor <- fmap (\v -> ("cursor", v)) <$> optionalFilterField "cursor" (refundListCursor params)
      mInvId  <- fmap (\v -> ("invoice_id", v)) <$> optionalFilterField "invoice_id" (refundListInvoiceId params)
      mFrom   <- fmap (\v -> ("created_from", v)) <$> optionalFilterField "created_from" (refundListCreatedFrom params)
      mTo     <- fmap (\v -> ("created_to", v)) <$> optionalFilterField "created_to" (refundListCreatedTo params)
      statusPairs <-
        case refundListStatus params of
          Nothing -> Right []
          Just sts ->
            map (\s -> ("status", s)) <$> validateStatusFilters (map withdrawalStatusToText sts)
      Right (catMaybes [mLimit, mCursor, mInvId, mFrom, mTo] <> statusPairs)

-- | Simulate a terminal Sandbox refund outcome via
-- @POST \/v1\/sandbox\/refunds\/{id}\/simulate@.
simulateRefund :: PaymosClient -> Text -> RefundSimulationStatus -> IO (Either PaymosError Refund)
simulateRefund client refId simStatus =
  case requirePathId "refund_id" refId of
    Left err -> pure (Left err)
    Right cleanId ->
      let path = "/v1/sandbox/refunds/" <> encodePathSegment cleanId <> "/simulate"
          bodyBytes = BL.toStrict (encode (object ["status" .= simStatus]))
       in requestJson client "POST" path [] (Just bodyBytes)

-- | Traverse a cursor-paginated endpoint up to @maxPages@ pages starting from
-- the first page ('Nothing'), rejecting repeated cursors.
--
-- Pass @defaultMaxPages@ (@100@) for the canonical page cap.
paginateCursor
  :: Int
  -> (Maybe Text -> IO (Either PaymosError (CursorPage a)))
  -> IO (Either PaymosError [a])
paginateCursor maxPages = paginateCursorFrom maxPages Nothing

-- | Traverse a cursor-paginated endpoint up to @maxPages@ pages starting from
-- an optional initial cursor, rejecting repeated cursors.
paginateCursorFrom
  :: Int
  -> Maybe Text
  -> (Maybe Text -> IO (Either PaymosError (CursorPage a)))
  -> IO (Either PaymosError [a])
paginateCursorFrom maxPages initialCursor fetchPage
  | maxPages <= 0 =
      pure (Left (PaymosValidationError "Pagination max_pages must be positive."))
  | otherwise =
      let initSeen =
            case initialCursor of
              Just c | not (T.null c) -> Set.singleton c
              _                       -> Set.empty
       in go 0 initSeen initialCursor []
  where
    go !pagesFetched seen mCursor accChunks = do
      ePage <- fetchPage mCursor
      case ePage of
        Left err -> pure (Left err)
        Right page ->
          let nextPages = pagesFetched + 1
              nextChunks = cursorPageItems page : accChunks
           in case cursorPageNextCursor page of
                Nothing -> pure (Right (concat (reverse nextChunks)))
                Just nextC
                  | T.null nextC ->
                      pure (Right (concat (reverse nextChunks)))
                  | Set.member nextC seen ->
                      pure (Left (PaymosValidationError "API returned a repeated pagination cursor."))
                  | nextPages >= maxPages ->
                      pure (Right (concat (reverse nextChunks)))
                  | otherwise ->
                      go nextPages (Set.insert nextC seen) (Just nextC) nextChunks

-- | Retrieve unified merchant balances grouped by asset via @GET \/v1\/balances@
-- (requires a Payout key @rk_*@).
getBalances :: PaymosClient -> IO (Either PaymosError [Balance])
getBalances client = requestJson client "GET" "/v1/balances" [] Nothing
