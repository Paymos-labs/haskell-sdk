-- |
-- Module      : Paymos
-- Description : Official Haskell SDK for the Paymos custodial crypto payment gateway API
-- Copyright   : (c) 2026 Paymos Labs
-- License     : MIT
-- Maintainer  : support@paymos.io
--
-- Top-level entry point re-exporting the full @paymos-sdk@ surface:
--
-- * "Paymos.Client" - Typed Merchant API HTTP client with anti-SSRF validation,
--   disabled redirects, bounded response reads, and safe retries
-- * "Paymos.Crypto" - Canonical HMAC-SHA256 request signing and RFC 3986 query
--   canonicalization
-- * "Paymos.Webhook" - Fail-closed @X-Webhook-Signature@ verification over exact
--   raw @ByteString@ payloads with dual-@v1@ rotation and constant-time comparison
-- * "Paymos.Validation" - HTTPS-only anti-SSRF base URL checks, path validation,
--   decimal validation, and UTF-16 code unit counting
-- * "Paymos.Types" - Canonical product constants, request\/response models, and
--   RFC 9457 Problem Details error types
--
-- Documentation: <https://paymos.io/docs/server-sdks>
module Paymos
  ( module Paymos.Types
  , module Paymos.Validation
  , module Paymos.Crypto
  , module Paymos.Webhook
  , module Paymos.Client
  ) where

import Paymos.Client
import Paymos.Crypto
import Paymos.Types
import Paymos.Validation
import Paymos.Webhook
