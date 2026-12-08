# paymos-sdk

Official Haskell SDK for the [Paymos](https://paymos.io) custodial crypto payment gateway Merchant API.

Paymos is a custodial crypto payment processor accepting **4 stablecoins** (`USDT`, `USDC`, `USD1`, `DAI`) and **1 gold-backed asset** (`XAUT`) across **13 mainnet deposit networks** (`TRC20`, `ERC20`, `BEP20`, `POLYGON`, `ARBITRUM`, `OPTIMISM`, `BASE`, `TON`, `AVAX`, `SOL`, `NEAR`, `PLASMA`, `SUI`) and **11 withdrawal networks** (`NEAR` and `SUI` are deposit-only) into a unified merchant balance per asset. Standard incoming processing fee is `1.0%` (`0.3%` on request), with no Paymos withdrawal commission and subsidised payout network fees.

- Website: [paymos.io](https://paymos.io)
- Overview Docs: [paymos.io/docs/overview](https://paymos.io/docs/overview)
- Server SDK Docs: [paymos.io/docs/server-sdks](https://paymos.io/docs/server-sdks)
- Webhooks Docs: [paymos.io/docs/webhooks](https://paymos.io/docs/webhooks)
- Repository: [github.com/Paymos-labs/haskell-sdk](https://github.com/Paymos-labs/haskell-sdk)

## Highlights

- **Single Canonical API Origin:** Both Sandbox (`pk_test_*` / `rk_test_*`) and Production (`pk_live_*` / `rk_live_*`) credentials use `https://api.paymos.io`.
- **Canonical HMAC-SHA256 Signing (`Paymos.Crypto`):** Signs every request with `X-Request-Timestamp` and `Authorization: HMAC-SHA256 {api_key}:{base64_signature}` using `crypton`, strict empty-body `body_hash = ""`, path traversal guards, and RFC 3986 query canonicalization.
- **Fail-Closed Webhook Verification (`Paymos.Webhook`):** Verifies `X-Webhook-Signature: t={unix},v1={hex}` over the exact raw `ByteString` body before UTF-8 or JSON decoding (preserving BOM, whitespace, and key order), supports dual-`v1` secret rotation with constant-time comparison (`Data.ByteArray.constEq`), and enforces a bounded replay window (`0..86400s`, default `300s`).
- **Hardened HTTP Client (`Paymos.Client`, `Paymos.Validation`):**
  - HTTPS-only anti-SSRF base URL validation (`isValidBaseUrl`) rejecting cleartext HTTP, userinfo, queries, fragments, non-root paths, IPv4/IPv6 literals, internal hostnames, single-label hosts, and invalid punycode TLDs.
  - HTTP redirects disabled (`redirectCount = 0`) so signed `Authorization` headers never leave the validated origin.
  - Bounded response reads (10 MiB default cap), RFC 9457 Problem Details error decoding (`PaymosApiError`), and safe retries (`GET`/`HEAD`/`OPTIONS` on `5xx`/transport errors; `+POST` on `429` honoring bounded `Retry-After`).
  - Strict client-side input checks: fiat invoices must omit `network`, decimal amounts reject whitespace, UTF-16 code unit limits count astral surrogate pairs accurately, `cancelInvoice` requires `reason`, and `createRefund` requires `external_order_id`.

## Installation

Add `paymos-sdk` to your `.cabal` file:

```cabal
build-depends:
  , base >= 4.17 && < 5
  , paymos-sdk >= 1.0 && < 1.1
```

Supported compilers: **GHC 9.4.8**, **GHC 9.6.6**, and **GHC 9.8.4**.

## Quick Start

### 1. Create Invoices, Cancel Invoices, Issue Refunds, and Check Balances

```haskell
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Paymos

main :: IO ()
main = do
  eClient <- newClient (defaultClientConfig "pk_test_your_key" "sk_test_your_secret")
  case eClient of
    Left err -> putStrLn ("Client config error: " <> show err)
    Right client -> do
      -- Fiat-priced invoice: omit `network` so the payer chooses asset and network at checkout
      let fiatReq =
            (defaultCreateInvoiceRequest "prj_1" "47.00" "USD" "order-1001")
              { createInvoiceProducts =
                  Just
                    [ InvoiceProduct
                        { productTitle = "Studio Pro"
                        , productDescription = Just "One-month access"
                        , productQuantity = 2
                        , productUnitAmount = "24.50"
                        }
                    ]
              }
      eInv <- createInvoice client fiatReq
      print eInv

      -- Crypto-priced invoice pinning USDT on TRC20
      let cryptoReq =
            (defaultCreateInvoiceRequest "prj_1" "100.00" "USDT" "order-1002")
              { createInvoiceNetwork = Just "TRC20"
              }
      eCryptoInv <- createInvoice client cryptoReq
      print eCryptoInv

      -- List invoices with sorted RFC 3986 query filters
      let filters =
            defaultInvoiceListParams
              { invoiceListLimit = Just 50
              , invoiceListStatus = Just [InvoicePaid, InvoicePaidOver]
              }
      print =<< listInvoices client filters

      -- Cancel an invoice (requires non-empty reason, 1..500 UTF-16 code units)
      print =<< cancelInvoice client "inv_74BPZFhr9qy9Uz2fbRkdJX" "Customer requested cancellation"

      -- Issue a server-calculated refund (mode: RefundFull | RefundOverpayment)
      let refundReq =
            CreateRefundRequest
              { createRefundInvoiceId = "inv_74BPZFhr9qy9Uz2fbRkdJX"
              , createRefundMode = RefundFull
              , createRefundExternalOrderId = "refund-order-1001"
              }
      print =<< createRefund client refundReq
```

To read unified merchant balances via `getBalances`, initialize `defaultClientConfig` with your Payout key (`rk_test_*` or `rk_live_*`).

### 2. Verify Webhooks (`X-Webhook-Signature`)

Always pass the **exact raw request body `ByteString`** without parsing or re-encoding JSON first:

```haskell
{-# LANGUAGE OverloadedStrings #-}

import qualified Data.ByteString as BS
import Data.Text (Text)
import Paymos

handleWebhook :: BS.ByteString -> Text -> Text -> IO ()
handleWebhook rawBody sigHeader webhookSecret = do
  eEvent <- constructWebhookEvent rawBody sigHeader webhookSecret defaultWebhookVerifyOptions
  case eEvent of
    Left err -> putStrLn ("Rejected webhook: " <> show err)
    Right ev ->
      case webhookEventType ev of
        "invoice.paid" -> putStrLn ("Paid event: " <> show (webhookEventId ev))
        "invoice.paid_late" -> putStrLn ("Late payment notice: " <> show (webhookEventId ev))
        "withdrawal.completed" -> putStrLn ("Payout/refund completed: " <> show (webhookEventId ev))
        _ -> putStrLn ("Unhandled event: " <> show (webhookEventType ev))
```

### 3. Standalone Signing and Validation

```haskell
{-# LANGUAGE OverloadedStrings #-}

import qualified Data.ByteString as BS
import Paymos

exampleSign :: Either PaymosError SignedRequest
exampleSign =
  signRequestWithParams
    "pk_test_key"
    "sk_test_secret"
    1700000000
    "GET"
    "/v1/invoices"
    [("limit", "50"), ("project_id", "prj/a"), ("status", "paid_over"), ("status", "paid")]
    BS.empty
```

## Module Overview

- `Paymos` — Top-level re-export of all public modules.
- `Paymos.Client` — Typed Merchant API client (`createInvoice`, `getInvoice`, `listInvoices`, `cancelInvoice`, `confirmInvoicePayment`, `simulateInvoicePayment`, `createRefund`, `getRefund`, `listRefunds`, `simulateRefund`, `getBalances`, `getServerTime`, `paginateCursor`, `paginateCursorFrom`, `requestJson`).
- `Paymos.Crypto` — Canonical HMAC-SHA256 signing (`signRequest`, `signRequestWithParams`, `sha256Hex`, `canonicalizeQueryPairs`, `canonicalizeQueryString`, `rfc3986Encode`, `encodePathSegment`).
- `Paymos.Webhook` — Fail-closed `X-Webhook-Signature` verification (`extractWebhookSignatureHeader`, `parseWebhookSignatureHeader`, `verifyWebhookSignature`, `verifyWebhookSignaturePure`, `constructWebhookEvent`, `constructWebhookEventPure`).
- `Paymos.Validation` — Anti-SSRF HTTPS base URL checks (`isValidBaseUrl`, `normalizeBaseUrl`), `validateRequestPath`, `utf16Length`, `isValidPositiveDecimal`, `isValidNonNegativeDecimal`.
- `Paymos.Types` — Product catalog constants, status enums, request/response records, `PaymosError`, and `parseProblemDetails`.

## Building and Testing

```bash
cabal check
cabal build --enable-tests --ghc-options="-Werror"
cabal test --test-show-details=direct
cabal haddock
cabal sdist
```

## License

MIT — Copyright (c) 2026 Paymos Labs
