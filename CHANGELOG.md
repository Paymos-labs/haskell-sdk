# Changelog

All notable changes to `paymos-sdk` are documented in this file.

The format follows [Keep a Changelog](https://keepachangelog.com/en/1.1.0/), and this project adheres to the [Haskell Package Versioning Policy (PVP)](https://pvp.haskell.org/).

## 1.0.0.0 - 2026-12-08

### Added

- Initial release of the official Paymos Haskell SDK (`paymos-sdk`).
- Canonical HMAC-SHA256 Merchant API request signing (`Paymos.Crypto`) with `X-Request-Timestamp`, `Authorization: HMAC-SHA256 {api_key}:{base64_sig}`, empty-body `body_hash = ""`, strict path validation, and RFC 3986 query canonicalization.
- Fail-closed webhook signature verification (`Paymos.Webhook`) for `X-Webhook-Signature: t={unix},v1={hex}` over exact raw `ByteString` payloads with dual-`v1` secret rotation, constant-time digest comparison (`Data.ByteArray.constEq`), bounded replay tolerance (`0..86400s`, default `300s`), and strict JSON object envelope decoding.
- Anti-SSRF HTTPS-only base URL validation (`Paymos.Validation`) rejecting cleartext HTTP, userinfo, queries, fragments, non-root paths, IPv4/IPv6 literals, internal/localhost hostnames, single-label hosts, and invalid punycode TLDs, plus strict UTF-16 code unit counting and decimal amount validation.
- Typed Merchant API client (`Paymos.Client`, `Paymos.Types`) over `http-client-tls` with disabled HTTP redirects (`redirectCount = 0`), 10 MiB bounded response reads, RFC 9457 Problem Details error decoding, and safe idempotent retries (`GET`/`HEAD`/`OPTIONS` on `5xx`/transport errors; `+POST` on `429` with bounded `Retry-After`).
- Standalone conformance and security test suite (`test/Spec.hs`) pinning all core signing and webhook vectors plus all 16 TON webhook vectors.
