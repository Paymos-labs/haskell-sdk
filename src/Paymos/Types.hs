{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Paymos.Types
-- Description : Canonical product constants, request\/response types, and RFC 9457 error models for Paymos
-- Copyright   : (c) 2026 Paymos Labs
-- License     : MIT
-- Maintainer  : support@paymos.io
--
-- Core domain types, canonical product constants, JSON codecs, and RFC 9457
-- Problem Details error representations for the Paymos Merchant API.
--
-- Paymos is a custodial crypto payment processor accepting 4 stablecoins
-- (@USDT@, @USDC@, @USD1@, @DAI@) and 1 gold-backed asset (@XAUT@) across 13
-- mainnet deposit networks and 11 withdrawal networks (@NEAR@ and @SUI@ are
-- deposit-only) into a unified merchant balance per asset.
module Paymos.Types
  ( -- * SDK and API constants
    sdkVersion
  , defaultBaseUrl
  , defaultUserAgent
  , defaultTimeoutSeconds
  , maxTimeoutSeconds
  , defaultMaxRetries
  , defaultBaseDelayMs
  , maxRetryDelayMs
  , maxResponseBytes
  , defaultMaxPages
  , defaultWebhookToleranceSeconds
  , minWebhookToleranceSeconds
  , maxWebhookToleranceSeconds
  , maxUnixTimestamp
  , paymosTimestampHeader
  , paymosWebhookSignatureHeader

    -- * Canonical product catalog constants
  , acceptedStablecoins
  , acceptedGoldBackedAssets
  , acceptedCryptoAssets
  , depositNetworks
  , withdrawalNetworks
  , supportedFiatCurrencies
  , isAcceptedCryptoAsset
  , isSupportedFiatCurrency

    -- * Extensible status and mode enums
  , InvoiceStatus (..)
  , invoiceStatusToText
  , invoiceStatusFromText
  , WithdrawalStatus (..)
  , withdrawalStatusToText
  , withdrawalStatusFromText
  , RefundMode (..)
  , refundModeToText
  , RefundSimulationStatus (..)
  , refundSimulationStatusToText
  , InvoiceSimulationStage (..)
  , invoiceSimulationStageToText

    -- * Invoice models
  , InvoiceProduct (..)
  , CreateInvoiceRequest (..)
  , defaultCreateInvoiceRequest
  , InvoiceOrder (..)
  , InvoiceTransfer (..)
  , InvoicePayment (..)
  , Invoice (..)
  , InvoiceListItem (..)
  , InvoiceListParams (..)
  , defaultInvoiceListParams

    -- * Refund models
  , CreateRefundRequest (..)
  , Refund (..)
  , RefundListParams (..)
  , defaultRefundListParams

    -- * Pagination, balances, system time, and webhook envelope
  , CursorPage (..)
  , Balance (..)
  , ServerTime (..)
  , WebhookEvent (..)

    -- * Structured errors and RFC 9457 Problem Details
  , ApiErrorKind (..)
  , apiErrorKindFromStatus
  , ProblemError (..)
  , ProblemDetails (..)
  , ApiErrorInfo (..)
  , PaymosError (..)
  , parseProblemDetails
  ) where

import Control.Exception (Exception)
import Data.Aeson
  ( FromJSON (..)
  , Object
  , ToJSON (..)
  , Value (..)
  , eitherDecodeStrict'
  , object
  , withObject
  , withText
  , (.!=)
  , (.:)
  , (.:?)
  , (.=)
  )
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (parseMaybe)
import qualified Data.ByteString as BS
import Data.Int (Int64)
import Data.Maybe (catMaybes, isJust)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T

-- ---------------------------------------------------------------------------
-- SDK and API constants
-- ---------------------------------------------------------------------------

-- | Current @paymos-sdk@ package version.
sdkVersion :: Text
sdkVersion = "1.0.0.0"

-- | Single canonical Paymos Merchant API origin shared by Sandbox and Production.
defaultBaseUrl :: Text
defaultBaseUrl = "https://api.paymos.io"

-- | Default HTTP @User-Agent@ sent by the Haskell SDK.
defaultUserAgent :: Text
defaultUserAgent = "paymos-haskell/" <> sdkVersion

-- | Default per-request HTTP timeout in seconds.
defaultTimeoutSeconds :: Int
defaultTimeoutSeconds = 30

-- | Maximum allowed per-request HTTP timeout in seconds (prevents @Int@
-- microsecond overflow on 32-bit platforms).
maxTimeoutSeconds :: Int
maxTimeoutSeconds = 2147

-- | Default maximum number of automatic retries on retryable failures.
defaultMaxRetries :: Int
defaultMaxRetries = 2

-- | Default exponential-backoff base delay in milliseconds.
defaultBaseDelayMs :: Int
defaultBaseDelayMs = 150

-- | Upper bound on any single retry sleep delay in milliseconds (30 seconds).
maxRetryDelayMs :: Int
maxRetryDelayMs = 30000

-- | Maximum allowed HTTP response body size in bytes (10 MiB).
maxResponseBytes :: Int
maxResponseBytes = 10485760

-- | Default maximum number of pages traversed by bounded cursor pagination.
defaultMaxPages :: Int
defaultMaxPages = 100

-- | Default webhook replay window in seconds (5 minutes).
defaultWebhookToleranceSeconds :: Int64
defaultWebhookToleranceSeconds = 300

-- | Minimum allowed webhook replay tolerance in seconds.
minWebhookToleranceSeconds :: Int64
minWebhookToleranceSeconds = 0

-- | Maximum allowed webhook replay tolerance in seconds (24 hours).
maxWebhookToleranceSeconds :: Int64
maxWebhookToleranceSeconds = 86400

-- | Maximum accepted Unix timestamp in seconds (12 decimal digits).
maxUnixTimestamp :: Int64
maxUnixTimestamp = 999999999999

-- | Canonical request timestamp header name.
paymosTimestampHeader :: Text
paymosTimestampHeader = "X-Request-Timestamp"

-- | Canonical webhook signature header name.
paymosWebhookSignatureHeader :: Text
paymosWebhookSignatureHeader = "X-Webhook-Signature"

-- ---------------------------------------------------------------------------
-- Canonical product catalog constants
-- ---------------------------------------------------------------------------

-- | The 4 accepted stablecoins on Paymos.
acceptedStablecoins :: [Text]
acceptedStablecoins = ["USDT", "USDC", "USD1", "DAI"]

-- | The 1 accepted gold-backed asset on Paymos (@XAUT@ is gold-backed).
acceptedGoldBackedAssets :: [Text]
acceptedGoldBackedAssets = ["XAUT"]

-- | All 5 accepted crypto assets (4 stablecoins plus 1 gold-backed asset).
acceptedCryptoAssets :: [Text]
acceptedCryptoAssets = acceptedStablecoins <> acceptedGoldBackedAssets

acceptedCryptoAssetSet :: Set.Set Text
acceptedCryptoAssetSet = Set.fromList acceptedCryptoAssets

-- | All 13 mainnet networks supported for deposits.
depositNetworks :: [Text]
depositNetworks =
  [ "TRC20"
  , "ERC20"
  , "BEP20"
  , "POLYGON"
  , "ARBITRUM"
  , "OPTIMISM"
  , "BASE"
  , "TON"
  , "AVAX"
  , "SOL"
  , "NEAR"
  , "PLASMA"
  , "SUI"
  ]

-- | All 11 mainnet networks supported for withdrawals (@NEAR@ and @SUI@ are deposit-only).
withdrawalNetworks :: [Text]
withdrawalNetworks =
  [ "TRC20"
  , "ERC20"
  , "BEP20"
  , "POLYGON"
  , "ARBITRUM"
  , "OPTIMISM"
  , "BASE"
  , "TON"
  , "AVAX"
  , "SOL"
  , "PLASMA"
  ]

-- | All 45 ISO-4217 fiat currencies supported for invoice pricing.
supportedFiatCurrencies :: [Text]
supportedFiatCurrencies =
  [ "USD", "EUR", "GBP", "CHF", "CAD", "AUD", "NZD", "JPY"
  , "PLN", "CZK", "DKK", "SEK", "NOK", "HUF"
  , "RUB", "UAH", "GEL"
  , "CNY", "HKD", "KRW", "INR", "IDR", "MYR", "PHP", "THB", "VND", "PKR", "SGD"
  , "BRL", "MXN", "ARS", "CLP"
  , "TRY", "AED", "ILS", "NGN", "ZAR"
  , "BDT", "BHD", "BMD", "KWD", "LKR", "MMK", "SAR", "TWD"
  ]

supportedFiatCurrencySet :: Set.Set Text
supportedFiatCurrencySet = Set.fromList supportedFiatCurrencies

-- | Returns 'True' if the currency code (case-insensitive, trimmed) is one of
-- the 5 Paymos accepted crypto assets.
isAcceptedCryptoAsset :: Text -> Bool
isAcceptedCryptoAsset currency =
  Set.member (T.toUpper (T.strip currency)) acceptedCryptoAssetSet

-- | Returns 'True' if the currency code (case-insensitive, trimmed) is one of
-- the 45 supported fiat invoice-pricing currencies.
isSupportedFiatCurrency :: Text -> Bool
isSupportedFiatCurrency currency =
  Set.member (T.toUpper (T.strip currency)) supportedFiatCurrencySet

-- ---------------------------------------------------------------------------
-- Extensible status and mode enums
-- ---------------------------------------------------------------------------

-- | Forward-compatible invoice status returned by the Merchant API.
data InvoiceStatus
  = InvoiceAwaitingClient
  | InvoiceAwaitingPayment
  | InvoiceConfirming
  | InvoiceUnderpaidWaiting
  | InvoicePaid
  | InvoicePaidOver
  | InvoiceUnderpaid
  | InvoiceExpired
  | InvoiceCancelled
  | InvoiceStatusUnknown !Text
  deriving (Eq, Ord, Show)

-- | Convert an 'InvoiceStatus' to its exact snake_case wire string.
invoiceStatusToText :: InvoiceStatus -> Text
invoiceStatusToText InvoiceAwaitingClient   = "awaiting_client"
invoiceStatusToText InvoiceAwaitingPayment  = "awaiting_payment"
invoiceStatusToText InvoiceConfirming       = "confirming"
invoiceStatusToText InvoiceUnderpaidWaiting = "underpaid_waiting"
invoiceStatusToText InvoicePaid             = "paid"
invoiceStatusToText InvoicePaidOver         = "paid_over"
invoiceStatusToText InvoiceUnderpaid        = "underpaid"
invoiceStatusToText InvoiceExpired          = "expired"
invoiceStatusToText InvoiceCancelled        = "cancelled"
invoiceStatusToText (InvoiceStatusUnknown s) = s

-- | Parse an 'InvoiceStatus' from a wire string, preserving unknown future values.
invoiceStatusFromText :: Text -> InvoiceStatus
invoiceStatusFromText "awaiting_client"   = InvoiceAwaitingClient
invoiceStatusFromText "awaiting_payment"  = InvoiceAwaitingPayment
invoiceStatusFromText "confirming"        = InvoiceConfirming
invoiceStatusFromText "underpaid_waiting" = InvoiceUnderpaidWaiting
invoiceStatusFromText "paid"              = InvoicePaid
invoiceStatusFromText "paid_over"         = InvoicePaidOver
invoiceStatusFromText "underpaid"         = InvoiceUnderpaid
invoiceStatusFromText "expired"           = InvoiceExpired
invoiceStatusFromText "cancelled"         = InvoiceCancelled
invoiceStatusFromText other               = InvoiceStatusUnknown other

instance ToJSON InvoiceStatus where
  toJSON = String . invoiceStatusToText

instance FromJSON InvoiceStatus where
  parseJSON = withText "InvoiceStatus" (pure . invoiceStatusFromText)

-- | Forward-compatible withdrawal and refund status returned by the Merchant API.
data WithdrawalStatus
  = WithdrawalCreated
  | WithdrawalPendingReview
  | WithdrawalSigned
  | WithdrawalCancelling
  | WithdrawalCompleted
  | WithdrawalFailed
  | WithdrawalCancelled
  | WithdrawalStatusUnknown !Text
  deriving (Eq, Ord, Show)

-- | Convert a 'WithdrawalStatus' to its exact snake_case wire string.
withdrawalStatusToText :: WithdrawalStatus -> Text
withdrawalStatusToText WithdrawalCreated          = "created"
withdrawalStatusToText WithdrawalPendingReview    = "pending_review"
withdrawalStatusToText WithdrawalSigned           = "signed"
withdrawalStatusToText WithdrawalCancelling       = "cancelling"
withdrawalStatusToText WithdrawalCompleted        = "completed"
withdrawalStatusToText WithdrawalFailed           = "failed"
withdrawalStatusToText WithdrawalCancelled        = "cancelled"
withdrawalStatusToText (WithdrawalStatusUnknown s) = s

-- | Parse a 'WithdrawalStatus' from a wire string, preserving unknown future values.
withdrawalStatusFromText :: Text -> WithdrawalStatus
withdrawalStatusFromText "created"        = WithdrawalCreated
withdrawalStatusFromText "pending_review" = WithdrawalPendingReview
withdrawalStatusFromText "signed"         = WithdrawalSigned
withdrawalStatusFromText "cancelling"     = WithdrawalCancelling
withdrawalStatusFromText "completed"      = WithdrawalCompleted
withdrawalStatusFromText "failed"         = WithdrawalFailed
withdrawalStatusFromText "cancelled"      = WithdrawalCancelled
withdrawalStatusFromText other            = WithdrawalStatusUnknown other

instance ToJSON WithdrawalStatus where
  toJSON = String . withdrawalStatusToText

instance FromJSON WithdrawalStatus where
  parseJSON = withText "WithdrawalStatus" (pure . withdrawalStatusFromText)

-- | Server-calculated invoice refund mode.
data RefundMode
  = RefundFull
  | RefundOverpayment
  deriving (Eq, Ord, Show)

-- | Convert a 'RefundMode' to its wire value (@\"full\"@ or @\"overpayment\"@).
refundModeToText :: RefundMode -> Text
refundModeToText RefundFull        = "full"
refundModeToText RefundOverpayment = "overpayment"

instance ToJSON RefundMode where
  toJSON = String . refundModeToText

instance FromJSON RefundMode where
  parseJSON = withText "RefundMode" $ \t ->
    case t of
      "full"        -> pure RefundFull
      "overpayment" -> pure RefundOverpayment
      _             -> fail ("Unknown RefundMode: " <> T.unpack t)

-- | Terminal status for Sandbox refund simulation via
-- @POST \/v1\/sandbox\/refunds\/{id}\/simulate@.
data RefundSimulationStatus
  = SimRefundCompleted
  | SimRefundFailed
  | SimRefundCancelled
  deriving (Eq, Ord, Show)

-- | Convert a 'RefundSimulationStatus' to its wire value (@\"completed\"@,
-- @\"failed\"@, or @\"cancelled\"@).
refundSimulationStatusToText :: RefundSimulationStatus -> Text
refundSimulationStatusToText SimRefundCompleted = "completed"
refundSimulationStatusToText SimRefundFailed    = "failed"
refundSimulationStatusToText SimRefundCancelled = "cancelled"

instance ToJSON RefundSimulationStatus where
  toJSON = String . refundSimulationStatusToText

-- | Sandbox invoice payment simulation stage.
data InvoiceSimulationStage
  = SimPaid
  | SimOverpaid
  | SimUnderpay
  | SimCancel
  | SimPaidLate
  deriving (Eq, Ord, Show)

-- | Convert an 'InvoiceSimulationStage' to its wire value.
invoiceSimulationStageToText :: InvoiceSimulationStage -> Text
invoiceSimulationStageToText SimPaid     = "paid"
invoiceSimulationStageToText SimOverpaid = "overpaid"
invoiceSimulationStageToText SimUnderpay = "underpay"
invoiceSimulationStageToText SimCancel   = "cancel"
invoiceSimulationStageToText SimPaidLate = "paid_late"

instance ToJSON InvoiceSimulationStage where
  toJSON = String . invoiceSimulationStageToText

-- ---------------------------------------------------------------------------
-- Invoice models
-- ---------------------------------------------------------------------------

-- | Line item displayed on the checkout summary for an invoice.
data InvoiceProduct = InvoiceProduct
  { productTitle       :: !Text
  , productDescription :: !(Maybe Text)
  , productQuantity    :: !Int
  , productUnitAmount  :: !Text
  } deriving (Eq, Show)

instance ToJSON InvoiceProduct where
  toJSON p =
    object $
      catMaybes
        [ Just ("title" .= productTitle p)
        , fmap ("description" .=) (productDescription p)
        , Just ("quantity" .= productQuantity p)
        , Just ("unit_amount" .= productUnitAmount p)
        ]

instance FromJSON InvoiceProduct where
  parseJSON = withObject "InvoiceProduct" $ \o ->
    InvoiceProduct
      <$> o .: "title"
      <*> o .:? "description"
      <*> o .: "quantity"
      <*> o .: "unit_amount"

-- | Input payload for creating an invoice via @POST \/v1\/invoices@.
--
-- Monetary amounts are always dot-decimal strings. Fiat-priced invoices must
-- leave 'createInvoiceNetwork' as 'Nothing'.
data CreateInvoiceRequest = CreateInvoiceRequest
  { createInvoiceProjectId          :: !Text
  , createInvoiceAmount             :: !Text
  , createInvoiceCurrency           :: !Text
  , createInvoiceExternalOrderId    :: !Text
  , createInvoiceNetwork            :: !(Maybe Text)
  , createInvoiceCustomerFeePercent :: !(Maybe Int)
  , createInvoiceClientId           :: !(Maybe Text)
  , createInvoiceProducts           :: !(Maybe [InvoiceProduct])
  } deriving (Eq, Show)

-- | Construct a 'CreateInvoiceRequest' with required fields and all optional
-- fields set to 'Nothing'.
defaultCreateInvoiceRequest
  :: Text -- ^ Project identifier (@project_id@)
  -> Text -- ^ Strictly positive dot-decimal amount
  -> Text -- ^ Fiat or accepted crypto currency code (e.g. @\"USD\"@ or @\"USDT\"@)
  -> Text -- ^ Merchant idempotency identifier (@external_order_id@)
  -> CreateInvoiceRequest
defaultCreateInvoiceRequest projId amt curr extId =
  CreateInvoiceRequest
    { createInvoiceProjectId = projId
    , createInvoiceAmount = amt
    , createInvoiceCurrency = curr
    , createInvoiceExternalOrderId = extId
    , createInvoiceNetwork = Nothing
    , createInvoiceCustomerFeePercent = Nothing
    , createInvoiceClientId = Nothing
    , createInvoiceProducts = Nothing
    }

instance ToJSON CreateInvoiceRequest where
  toJSON req =
    object $
      catMaybes
        [ Just ("project_id" .= createInvoiceProjectId req)
        , Just ("amount" .= createInvoiceAmount req)
        , Just ("currency" .= createInvoiceCurrency req)
        , Just ("external_order_id" .= createInvoiceExternalOrderId req)
        , fmap ("network" .=) (createInvoiceNetwork req)
        , fmap ("customer_fee_percent" .=) (createInvoiceCustomerFeePercent req)
        , fmap ("client_id" .=) (createInvoiceClientId req)
        , fmap ("products" .=) (createInvoiceProducts req)
        ]

-- | Merchant order details embedded in an 'Invoice'.
data InvoiceOrder = InvoiceOrder
  { orderExternalId :: !Text
  , orderClientId   :: !(Maybe Text)
  , orderAmount     :: !Text
  , orderCurrency   :: !Text
  , orderNetwork    :: !(Maybe Text)
  , orderProducts   :: !(Maybe [InvoiceProduct])
  } deriving (Eq, Show)

instance FromJSON InvoiceOrder where
  parseJSON = withObject "InvoiceOrder" $ \o ->
    InvoiceOrder
      <$> o .: "external_id"
      <*> o .:? "client_id"
      <*> o .: "amount"
      <*> o .: "currency"
      <*> o .:? "network"
      <*> o .:? "products"

instance ToJSON InvoiceOrder where
  toJSON ord =
    object $
      catMaybes
        [ Just ("external_id" .= orderExternalId ord)
        , fmap ("client_id" .=) (orderClientId ord)
        , Just ("amount" .= orderAmount ord)
        , Just ("currency" .= orderCurrency ord)
        , fmap ("network" .=) (orderNetwork ord)
        , fmap ("products" .=) (orderProducts ord)
        ]

-- | Blockchain transfer contributing to an 'Invoice'.
data InvoiceTransfer = InvoiceTransfer
  { transferTxHash                  :: !Text
  , transferAmount                  :: !Text
  , transferStatus                  :: !Text
  , transferCreatedAt               :: !Int64
  , transferConfirmedAt             :: !(Maybe Int64)
  , transferRequiredConfirmations   :: !(Maybe Int)
  , transferEstimatedConfirmationAt :: !(Maybe Int64)
  , transferExplorerUrl             :: !(Maybe Text)
  } deriving (Eq, Show)

instance FromJSON InvoiceTransfer where
  parseJSON = withObject "InvoiceTransfer" $ \o ->
    InvoiceTransfer
      <$> o .: "tx_hash"
      <*> o .: "amount"
      <*> o .: "status"
      <*> o .: "created_at"
      <*> o .:? "confirmed_at"
      <*> o .:? "required_confirmations"
      <*> o .:? "estimated_confirmation_at"
      <*> o .:? "explorer_url"

-- | Payment settlement details attached to an 'Invoice'.
data InvoicePayment = InvoicePayment
  { paymentCurrency        :: !Text
  , paymentNetwork         :: !Text
  , paymentChainId         :: !(Maybe Int64)
  , paymentContractAddress :: !(Maybe Text)
  , paymentExpected        :: !Text
  , paymentAddress         :: !(Maybe Text)
  , paymentExchangeRate    :: !(Maybe Text)
  , paymentPaid            :: !(Maybe Text)
  , paymentRemaining       :: !(Maybe Text)
  , paymentFee             :: !(Maybe Text)
  , paymentNet             :: !(Maybe Text)
  , paymentTransfers       :: !(Maybe [InvoiceTransfer])
  } deriving (Eq, Show)

instance FromJSON InvoicePayment where
  parseJSON = withObject "InvoicePayment" $ \o ->
    InvoicePayment
      <$> o .: "currency"
      <*> o .: "network"
      <*> o .:? "chain_id"
      <*> o .:? "contract_address"
      <*> o .: "expected"
      <*> o .:? "address"
      <*> o .:? "exchange_rate"
      <*> o .:? "paid"
      <*> o .:? "remaining"
      <*> o .:? "fee"
      <*> o .:? "net"
      <*> o .:? "transfers"

-- | Full invoice resource returned by the Merchant API.
data Invoice = Invoice
  { invoiceId          :: !Text
  , invoiceProjectId   :: !Text
  , invoiceStatus      :: !InvoiceStatus
  , invoiceIsFinal     :: !Bool
  , invoiceIsTest      :: !Bool
  , invoicePaymentUrl  :: !Text
  , invoiceOrder       :: !InvoiceOrder
  , invoicePayment     :: !(Maybe InvoicePayment)
  , invoiceCreatedAt   :: !Int64
  , invoiceUpdatedAt   :: !Int64
  , invoiceExpiresAt   :: !(Maybe Int64)
  , invoiceCompletedAt :: !(Maybe Int64)
  , invoicePaidLateAt  :: !(Maybe Int64)
  } deriving (Eq, Show)

instance FromJSON Invoice where
  parseJSON = withObject "Invoice" $ \o ->
    Invoice
      <$> o .: "invoice_id"
      <*> o .: "project_id"
      <*> o .: "status"
      <*> o .: "is_final"
      <*> o .: "is_test"
      <*> o .: "payment_url"
      <*> o .: "order"
      <*> o .:? "payment"
      <*> o .: "created_at"
      <*> o .: "updated_at"
      <*> o .:? "expires_at"
      <*> o .:? "completed_at"
      <*> o .:? "paid_late_at"

-- | Compact invoice summary returned by @GET \/v1\/invoices@.
data InvoiceListItem = InvoiceListItem
  { invoiceListItemId              :: !Text
  , invoiceListItemProjectId       :: !Text
  , invoiceListItemExternalOrderId :: !Text
  , invoiceListItemClientId        :: !(Maybe Text)
  , invoiceListItemStatus          :: !InvoiceStatus
  , invoiceListItemIsFinal         :: !Bool
  , invoiceListItemIsTest          :: !Bool
  , invoiceListItemAmount          :: !Text
  , invoiceListItemCurrency        :: !Text
  , invoiceListItemNetwork         :: !(Maybe Text)
  , invoiceListItemCreatedAt       :: !Int64
  , invoiceListItemExpiresAt       :: !(Maybe Int64)
  , invoiceListItemCompletedAt     :: !(Maybe Int64)
  , invoiceListItemPaidLateAt      :: !(Maybe Int64)
  } deriving (Eq, Show)

instance FromJSON InvoiceListItem where
  parseJSON = withObject "InvoiceListItem" $ \o ->
    InvoiceListItem
      <$> o .: "invoice_id"
      <*> o .: "project_id"
      <*> o .: "external_order_id"
      <*> o .:? "client_id"
      <*> o .: "status"
      <*> o .: "is_final"
      <*> o .: "is_test"
      <*> o .: "amount"
      <*> o .: "currency"
      <*> o .:? "network"
      <*> o .: "created_at"
      <*> o .:? "expires_at"
      <*> o .:? "completed_at"
      <*> o .:? "paid_late_at"

-- | Query filters accepted by @GET \/v1\/invoices@.
data InvoiceListParams = InvoiceListParams
  { invoiceListLimit           :: !(Maybe Int)
  , invoiceListCursor          :: !(Maybe Text)
  , invoiceListStatus          :: !(Maybe [InvoiceStatus])
  , invoiceListExternalOrderId :: !(Maybe Text)
  , invoiceListProjectId       :: !(Maybe Text)
  , invoiceListCreatedFrom     :: !(Maybe Int64)
  , invoiceListCreatedTo       :: !(Maybe Int64)
  } deriving (Eq, Show)

-- | Empty 'InvoiceListParams' with no filters set.
defaultInvoiceListParams :: InvoiceListParams
defaultInvoiceListParams =
  InvoiceListParams
    { invoiceListLimit = Nothing
    , invoiceListCursor = Nothing
    , invoiceListStatus = Nothing
    , invoiceListExternalOrderId = Nothing
    , invoiceListProjectId = Nothing
    , invoiceListCreatedFrom = Nothing
    , invoiceListCreatedTo = Nothing
    }

-- ---------------------------------------------------------------------------
-- Refund models
-- ---------------------------------------------------------------------------

-- | Input payload for creating a server-calculated invoice refund via
-- @POST \/v1\/refunds@. Amount, currency, network, and recipient address are
-- determined exclusively by Paymos.
data CreateRefundRequest = CreateRefundRequest
  { createRefundInvoiceId       :: !Text
  , createRefundMode            :: !RefundMode
  , createRefundExternalOrderId :: !Text
  } deriving (Eq, Show)

instance ToJSON CreateRefundRequest where
  toJSON req =
    object
      [ "invoice_id" .= createRefundInvoiceId req
      , "mode" .= createRefundMode req
      , "external_order_id" .= createRefundExternalOrderId req
      ]

-- | Server-calculated invoice refund returned by the Merchant API.
data Refund = Refund
  { refundWithdrawalId       :: !Text
  , refundInvoiceId          :: !Text
  , refundMode               :: !RefundMode
  , refundExternalOrderId    :: !(Maybe Text)
  , refundStatus             :: !WithdrawalStatus
  , refundIsFinal            :: !Bool
  , refundIsTest             :: !Bool
  , refundAmount             :: !Text
  , refundFee                :: !(Maybe Text)
  , refundCurrency           :: !Text
  , refundNetwork            :: !Text
  , refundFirstSender        :: !Text
  , refundDestinationAddress :: !(Maybe Text)
  , refundTxHash             :: !(Maybe Text)
  , refundExplorerUrl        :: !(Maybe Text)
  , refundCreatedAt          :: !Int64
  , refundCompletedAt        :: !(Maybe Int64)
  , refundFailedAt           :: !(Maybe Int64)
  , refundCancelledAt        :: !(Maybe Int64)
  , refundType               :: !(Maybe Text)
  , refundProjectId          :: !(Maybe Text)
  } deriving (Eq, Show)

instance FromJSON Refund where
  parseJSON = withObject "Refund" $ \o ->
    Refund
      <$> o .: "withdrawal_id"
      <*> o .: "invoice_id"
      <*> o .: "mode"
      <*> o .:? "external_order_id"
      <*> o .: "status"
      <*> o .:? "is_final" .!= False
      <*> o .:? "is_test" .!= False
      <*> o .: "amount"
      <*> o .:? "fee"
      <*> o .: "currency"
      <*> o .: "network"
      <*> o .: "first_sender"
      <*> o .:? "destination_address"
      <*> o .:? "tx_hash"
      <*> o .:? "explorer_url"
      <*> o .: "created_at"
      <*> o .:? "completed_at"
      <*> o .:? "failed_at"
      <*> o .:? "cancelled_at"
      <*> o .:? "type"
      <*> o .:? "project_id"

-- | Query filters accepted by @GET \/v1\/refunds@.
data RefundListParams = RefundListParams
  { refundListLimit       :: !(Maybe Int)
  , refundListCursor      :: !(Maybe Text)
  , refundListInvoiceId   :: !(Maybe Text)
  , refundListStatus      :: !(Maybe [WithdrawalStatus])
  , refundListCreatedFrom :: !(Maybe Text)
  , refundListCreatedTo   :: !(Maybe Text)
  } deriving (Eq, Show)

-- | Empty 'RefundListParams' with no filters set.
defaultRefundListParams :: RefundListParams
defaultRefundListParams =
  RefundListParams
    { refundListLimit = Nothing
    , refundListCursor = Nothing
    , refundListInvoiceId = Nothing
    , refundListStatus = Nothing
    , refundListCreatedFrom = Nothing
    , refundListCreatedTo = Nothing
    }

-- ---------------------------------------------------------------------------
-- Pagination, balances, server time, and webhook envelope
-- ---------------------------------------------------------------------------

-- | One page from a cursor-paginated list endpoint.
data CursorPage a = CursorPage
  { cursorPageItems      :: ![a]
  , cursorPageNextCursor :: !(Maybe Text)
  } deriving (Eq, Show)

instance FromJSON a => FromJSON (CursorPage a) where
  parseJSON = withObject "CursorPage" $ \o ->
    CursorPage
      <$> o .: "items"
      <*> o .:? "next_cursor"

-- | Unified merchant balance entry for a single asset returned by @GET \/v1\/balances@.
data Balance = Balance
  { balanceCurrency  :: !Text
  , balanceAvailable :: !Text
  } deriving (Eq, Show)

instance FromJSON Balance where
  parseJSON = withObject "Balance" $ \o ->
    Balance
      <$> o .: "currency"
      <*> o .: "available"

-- | Server clock response returned by @GET \/v1\/time@.
newtype ServerTime = ServerTime
  { serverTime :: Int64
  } deriving (Eq, Show)

instance FromJSON ServerTime where
  parseJSON = withObject "ServerTime" $ \o ->
    ServerTime <$> o .: "server_time"

-- | Verified Paymos webhook event envelope.
data WebhookEvent = WebhookEvent
  { webhookEventId    :: !Text
  , webhookEventType  :: !Text
  , webhookVersion    :: !Int
  , webhookOccurredAt :: !Int64
  , webhookData       :: !Object
  } deriving (Eq, Show)

instance FromJSON WebhookEvent where
  parseJSON = withObject "WebhookEvent" $ \o ->
    WebhookEvent
      <$> o .: "event_id"
      <*> o .: "event_type"
      <*> o .: "version"
      <*> o .: "occurred_at"
      <*> o .: "data"

-- ---------------------------------------------------------------------------
-- Structured errors and RFC 9457 Problem Details
-- ---------------------------------------------------------------------------

-- | Stable error category derived from the HTTP status code.
data ApiErrorKind
  = ErrValidation
  | ErrAuthentication
  | ErrPermission
  | ErrNotFound
  | ErrConflict
  | ErrGone
  | ErrRateLimit
  | ErrServer
  | ErrUnavailable
  | ErrUnknownStatus
  deriving (Eq, Ord, Show)

-- | Map an HTTP status code to its canonical 'ApiErrorKind'.
apiErrorKindFromStatus :: Int -> ApiErrorKind
apiErrorKindFromStatus 400 = ErrValidation
apiErrorKindFromStatus 401 = ErrAuthentication
apiErrorKindFromStatus 403 = ErrPermission
apiErrorKindFromStatus 404 = ErrNotFound
apiErrorKindFromStatus 409 = ErrConflict
apiErrorKindFromStatus 410 = ErrGone
apiErrorKindFromStatus 429 = ErrRateLimit
apiErrorKindFromStatus 500 = ErrServer
apiErrorKindFromStatus 503 = ErrUnavailable
apiErrorKindFromStatus _   = ErrUnknownStatus

-- | Single field-level error item inside an RFC 9457 multi-error response.
data ProblemError = ProblemError
  { problemErrorCode    :: !Text
  , problemErrorField   :: !(Maybe Text)
  , problemErrorMessage :: !Text
  } deriving (Eq, Show)

instance FromJSON ProblemError where
  parseJSON = withObject "ProblemError" $ \o ->
    ProblemError
      <$> o .: "code"
      <*> o .:? "field"
      <*> o .: "message"

-- | Parsed RFC 9457 Problem Details payload returned on non-2xx API responses.
data ProblemDetails = ProblemDetails
  { problemType    :: !(Maybe Text)
  , problemTitle   :: !(Maybe Text)
  , problemStatus  :: !(Maybe Int)
  , problemDetail  :: !(Maybe Text)
  , problemCode    :: !(Maybe Text)
  , problemField   :: !(Maybe Text)
  , problemErrors  :: ![ProblemError]
  , problemTraceId :: !(Maybe Text)
  } deriving (Eq, Show)

-- | Structured details for an HTTP non-2xx error from the Paymos Merchant API.
data ApiErrorInfo = ApiErrorInfo
  { apiErrorStatus            :: !Int
  , apiErrorKind              :: !ApiErrorKind
  , apiErrorProblem           :: !(Maybe ProblemDetails)
  , apiErrorRetryAfterSeconds :: !(Maybe Int)
  , apiErrorRawBody           :: !Text
  } deriving (Eq, Show)

-- | Unified error type returned by all Paymos SDK operations.
data PaymosError
  = PaymosConfigurationError !Text
  | PaymosValidationError !Text
  | PaymosApiError !ApiErrorInfo
  | PaymosTransportError !Text
  | PaymosDecodeError !Text
  | PaymosResponseTooLargeError !Int
  | PaymosWebhookError !Text
  deriving (Eq, Show)

instance Exception PaymosError

lookupTextField :: Text -> Object -> Maybe Text
lookupTextField k o =
  case KM.lookup (Key.fromText k) o of
    Just (String s) -> Just s
    _               -> Nothing

-- | Strictly parse an RFC 9457 Problem Details JSON object.
--
-- Returns 'Nothing' if the body is not a JSON object, lacks any Problem Details
-- marker (@type@, @title@, @detail@, @code@, or array @errors@), or carries a
-- @status@ field that is non-integer or disagrees with the HTTP status code.
parseProblemDetails :: BS.ByteString -> Maybe Int -> Maybe ProblemDetails
parseProblemDetails rawBody expectedStatus
  | BS.null rawBody = Nothing
  | otherwise =
      case eitherDecodeStrict' rawBody of
        Right (Object obj) -> parseProblemObject obj expectedStatus
        _                  -> Nothing

parseProblemObject :: Object -> Maybe Int -> Maybe ProblemDetails
parseProblemObject obj expectedStatus = do
  resolvedStatus <- resolveStatus obj expectedStatus
  let pType   = lookupTextField "type" obj
      pTitle  = lookupTextField "title" obj
      pDetail = lookupTextField "detail" obj
      pCode   = lookupTextField "code" obj
      pField  = lookupTextField "field" obj
      pTrace  = lookupTextField "trace_id" obj
      mErrors =
        case KM.lookup (Key.fromText "errors") obj of
          Just arrVal@(Array _) -> parseMaybe parseJSON arrVal
          _                     -> Nothing
      hasMarker =
        isJust pType
          || isJust pTitle
          || isJust pDetail
          || isJust pCode
          || isJust mErrors
  if not hasMarker
    then Nothing
    else
      Just
        ProblemDetails
          { problemType = pType
          , problemTitle = pTitle
          , problemStatus = resolvedStatus
          , problemDetail = pDetail
          , problemCode = pCode
          , problemField = pField
          , problemErrors = maybe [] id mErrors
          , problemTraceId = pTrace
          }

resolveStatus :: Object -> Maybe Int -> Maybe (Maybe Int)
resolveStatus obj expectedStatus =
  case KM.lookup (Key.fromText "status") obj of
    Nothing   -> Just expectedStatus
    Just Null -> Just expectedStatus
    Just val  ->
      case parseMaybe parseJSON val :: Maybe Int of
        Nothing -> Nothing
        Just s  ->
          case expectedStatus of
            Just expS | s /= expS -> Nothing
            _                     -> Just (Just s)
