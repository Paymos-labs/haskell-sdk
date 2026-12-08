{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Paymos.Validation
-- Description : Anti-SSRF URL validation, request path checks, decimal validation, and UTF-16 counting
-- Copyright   : (c) 2026 Paymos Labs
-- License     : MIT
-- Maintainer  : support@paymos.io
--
-- Strict input validators for Paymos Merchant API credentials, HTTPS base URLs,
-- request paths, decimal amounts, timestamps, and UTF-16 length limits.
module Paymos.Validation
  ( -- * UTF-16 and character checks
    utf16Length
  , isControlOrC1Char
  , hasControlOrC1
  , hasNul
  , isAsciiDigit
  , isAsciiAlpha
  , isAsciiHexDigit
  , isLowerHexDigit

    -- * Credential, timestamp, method, and path validation
  , isCanonicalPositiveUnixTs
  , parseCanonicalPositiveUnixTs
  , validateTimestampText
  , validateTimestampInt
  , validateApiKey
  , validateApiSecret
  , validateHttpMethod
  , percentDecodeStrictUtf8
  , validateRequestPath
  , requirePathId

    -- * Decimal amount validation
  , isValidNonNegativeDecimal
  , isValidPositiveDecimal

    -- * Anti-SSRF HTTPS base URL validation
  , isValidBaseUrl
  , normalizeBaseUrl
  ) where

import Data.Bits (shiftL, (.|.))
import qualified Data.ByteString as BS
import Data.Char (chr, isAlpha, isAscii, isSpace, ord, toLower)
import Data.Either (isRight)
import Data.Int (Int64)
import qualified Data.List as L
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Data.Word (Word8)
import Network.URI (URI (..), URIAuth (..), parseURI)

import Paymos.Types (PaymosError (..), maxUnixTimestamp)

-- ---------------------------------------------------------------------------
-- UTF-16 and character predicates
-- ---------------------------------------------------------------------------

-- | Compute the exact UTF-16 code unit length of a 'Text' value.
--
-- Unicode scalar values above @U+FFFF@ (surrogate pairs, such as emoji) count
-- as 2 UTF-16 code units, matching Paymos API field-length validation rules.
utf16Length :: Text -> Int
utf16Length = T.foldl' (\acc ch -> acc + if ord ch > 0xFFFF then 2 else 1) 0

-- | Returns 'True' for ASCII control characters (@0x00..0x1F@, @0x7F@) and C1
-- control characters (@0x80..0x9F@).
isControlOrC1Char :: Char -> Bool
isControlOrC1Char c =
  let code = ord c
   in code <= 0x1F || (code >= 0x7F && code <= 0x9F)

-- | Returns 'True' if any character in the text is an ASCII or C1 control character.
hasControlOrC1 :: Text -> Bool
hasControlOrC1 = T.any isControlOrC1Char

-- | Returns 'True' if the text contains a NUL (@0x00@) byte.
hasNul :: Text -> Bool
hasNul = T.any (== '\0')

-- | ASCII decimal digit predicate (@\'0\'..\'9\'@).
isAsciiDigit :: Char -> Bool
isAsciiDigit c = c >= '0' && c <= '9'

-- | ASCII alphabetic predicate (@\'A\'..\'Z\'@ or @\'a\'..\'z\'@).
isAsciiAlpha :: Char -> Bool
isAsciiAlpha c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')

isLowerAsciiAlpha :: Char -> Bool
isLowerAsciiAlpha c = c >= 'a' && c <= 'z'

-- | ASCII hexadecimal digit predicate (uppercase or lowercase).
isAsciiHexDigit :: Char -> Bool
isAsciiHexDigit c =
  (c >= '0' && c <= '9')
    || (c >= 'a' && c <= 'f')
    || (c >= 'A' && c <= 'F')

-- | Strict lowercase ASCII hexadecimal digit predicate (@0-9@, @a-f@).
isLowerHexDigit :: Char -> Bool
isLowerHexDigit c = (c >= '0' && c <= '9') || (c >= 'a' && c <= 'f')

-- ---------------------------------------------------------------------------
-- Timestamps, credentials, methods, and paths
-- ---------------------------------------------------------------------------

-- | Returns 'True' if the text is a canonical positive Unix timestamp string:
-- 1 to 12 ASCII digits, strictly positive, with no leading zeros.
isCanonicalPositiveUnixTs :: Text -> Bool
isCanonicalPositiveUnixTs t =
  case T.uncons t of
    Nothing -> False
    Just (firstCh, rest) ->
      firstCh >= '1'
        && firstCh <= '9'
        && T.length rest <= 11
        && T.all isAsciiDigit rest

-- | Parse a canonical positive Unix timestamp string into 'Int64'.
parseCanonicalPositiveUnixTs :: Text -> Maybe Int64
parseCanonicalPositiveUnixTs t
  | not (isCanonicalPositiveUnixTs t) = Nothing
  | otherwise =
      let val = T.foldl' (\acc ch -> acc * 10 + toInteger (ord ch - ord '0')) 0 t
       in if val >= 1 && val <= toInteger maxUnixTimestamp
            then Just (fromInteger val)
            else Nothing

-- | Validate a request timestamp text (1..12 ASCII digits, positive, no leading zeros).
validateTimestampText :: Text -> Either PaymosError Text
validateTimestampText t =
  case parseCanonicalPositiveUnixTs t of
    Just _  -> Right t
    Nothing ->
      Left $
        PaymosValidationError
          "Request timestamp must be a canonical positive Unix integer string (1 to 12 ASCII digits, no leading zeros)."

-- | Validate a positive Unix timestamp integer (@1..999999999999@) and render it.
validateTimestampInt :: Int64 -> Either PaymosError Text
validateTimestampInt ts
  | ts >= 1 && ts <= maxUnixTimestamp = Right (T.pack (show ts))
  | otherwise =
      Left $
        PaymosValidationError
          "Request timestamp must be a positive Unix timestamp between 1 and 999999999999."

-- | Validate a Paymos API key: non-empty printable ASCII (@0x21..0x7E@)
-- excluding whitespace and colon (@:@).
validateApiKey :: Text -> Either PaymosError Text
validateApiKey key
  | T.null key =
      Left (PaymosConfigurationError "api_key must not be empty.")
  | T.all isValidApiKeyChar key = Right key
  | otherwise =
      Left $
        PaymosConfigurationError
          "api_key must be printable ASCII (0x21..0x7E) without whitespace, colons, or control characters."
  where
    isValidApiKeyChar c = c >= '!' && c <= '~' && c /= ':'

-- | Validate a Paymos API secret: non-empty, non-blank, with no ASCII or C1
-- control characters.
validateApiSecret :: Text -> Either PaymosError Text
validateApiSecret secret
  | T.null (T.strip secret) =
      Left (PaymosConfigurationError "api_secret must not be empty or blank.")
  | hasControlOrC1 secret =
      Left (PaymosConfigurationError "api_secret must not contain control characters.")
  | otherwise = Right secret

-- | Validate an HTTP method token (non-empty ASCII letters) and uppercase it.
validateHttpMethod :: Text -> Either PaymosError Text
validateHttpMethod meth
  | T.null meth || not (T.all isAsciiAlpha meth) =
      Left (PaymosValidationError "HTTP method must be a non-empty ASCII alphabetic token.")
  | otherwise = Right (T.toUpper meth)

hexNibble :: Word8 -> Maybe Word8
hexNibble w
  | w >= 0x30 && w <= 0x39 = Just (w - 0x30)
  | w >= 0x61 && w <= 0x66 = Just (w - 0x61 + 10)
  | w >= 0x41 && w <= 0x46 = Just (w - 0x41 + 10)
  | otherwise              = Nothing

-- | Strictly percent-decode a URI component into UTF-8 'Text'.
--
-- Rejects malformed @%XX@ escape sequences and invalid UTF-8 byte sequences.
-- Literal @\'+\'@ characters are preserved verbatim (never decoded as space).
percentDecodeStrictUtf8 :: Text -> Either PaymosError Text
percentDecodeStrictUtf8 raw = do
  decodedBytes <- decodeBytes (BS.unpack (TE.encodeUtf8 raw))
  case TE.decodeUtf8' (BS.pack decodedBytes) of
    Left _    -> Left (PaymosValidationError "Component contains invalid UTF-8 percent-encoding.")
    Right txt -> Right txt
  where
    decodeBytes :: [Word8] -> Either PaymosError [Word8]
    decodeBytes [] = Right []
    decodeBytes (0x25 : hi : lo : rest) =
      case (hexNibble hi, hexNibble lo) of
        (Just h, Just l) -> do
          tailBytes <- decodeBytes rest
          Right ((shiftL h 4 .|. l) : tailBytes)
        _ -> Left (PaymosValidationError "Component contains malformed percent-encoding.")
    decodeBytes (0x25 : _) =
      Left (PaymosValidationError "Component contains truncated percent-encoding.")
    decodeBytes (b : rest) = do
      tailBytes <- decodeBytes rest
      Right (b : tailBytes)

-- | Validate a Paymos Merchant API request path against traversal, percent-encoding
-- smuggling, query\/fragment injection, and control characters.
validateRequestPath :: Text -> Either PaymosError Text
validateRequestPath path
  | T.null path
      || not (T.all isAscii path)
      || not ("/" `T.isPrefixOf` path)
      || "//" `T.isPrefixOf` path
      || T.any isDisallowedRawPathChar path =
        Left $
          PaymosValidationError
            "Request path must be ASCII, start with a single '/', and contain no '?', '#', '\\', whitespace, or control characters."
  | otherwise = do
      mapM_ validateSegment (T.splitOn "/" path)
      Right path
  where
    isDisallowedRawPathChar c =
      isControlOrC1Char c
        || isSpace c
        || c == '?'
        || c == '#'
        || c == '\\'

    validateSegment :: Text -> Either PaymosError ()
    validateSegment seg
      | seg == "." || seg == ".." =
          Left (PaymosValidationError "Request path must not contain dot traversal segments.")
      | otherwise = do
          decoded <- percentDecodeStrictUtf8 seg
          if decoded == "."
            || decoded == ".."
            || T.any (\c -> c == '/' || c == '\\' || c == '\0' || isControlOrC1Char c) decoded
            then
              Left $
                PaymosValidationError
                  "Request path contains disallowed percent-encoded traversal, separator, or control characters."
            else Right ()

-- | Validate a resource identifier path parameter (e.g. invoice ID or refund ID).
requirePathId :: Text -> Text -> Either PaymosError Text
requirePathId fieldName rawVal
  | hasNul rawVal || hasControlOrC1 rawVal =
      Left (PaymosValidationError ("Parameter '" <> fieldName <> "' must not contain control characters."))
  | otherwise =
      let clean = T.strip rawVal
       in if T.null clean
            || clean == "."
            || clean == ".."
            || T.any (\c -> c == '/' || c == '\\') clean
            then Left (PaymosValidationError ("Parameter '" <> fieldName <> "' is invalid."))
            else Right clean

-- ---------------------------------------------------------------------------
-- Decimal amount validation
-- ---------------------------------------------------------------------------

-- | Validate a non-negative dot-decimal string without leading or trailing
-- whitespace: 1 to 20 integer digits (no leading zeros except single @\"0\"@)
-- and 0 to 18 fractional digits.
isValidNonNegativeDecimal :: Text -> Bool
isValidNonNegativeDecimal txt =
  case T.splitOn "." txt of
    [intPart]           -> validIntPart intPart
    [intPart, fracPart] -> validIntPart intPart && validFracPart fracPart
    _                   -> False
  where
    validIntPart s
      | s == "0" = True
      | otherwise =
          case T.uncons s of
            Nothing -> False
            Just (c, rest) ->
              c >= '1'
                && c <= '9'
                && T.length rest <= 19
                && T.all isAsciiDigit rest

    validFracPart s =
      not (T.null s)
        && T.length s <= 18
        && T.all isAsciiDigit s

-- | Validate a strictly positive dot-decimal string without leading or
-- trailing whitespace (1..20 integer digits, 0..18 fractional digits).
isValidPositiveDecimal :: Text -> Bool
isValidPositiveDecimal txt =
  isValidNonNegativeDecimal txt && T.any (\c -> c >= '1' && c <= '9') txt

-- ---------------------------------------------------------------------------
-- Anti-SSRF HTTPS base URL validation
-- ---------------------------------------------------------------------------

blockedHostnames :: Set.Set Text
blockedHostnames =
  Set.fromList
    [ "localhost"
    , "ip6-localhost"
    , "ip6-loopback"
    , "localhost.localdomain"
    ]

blockedHostnameSuffixes :: [Text]
blockedHostnameSuffixes =
  [ ".localhost"
  , ".local"
  , ".internal"
  , ".home.arpa"
  , ".localdomain"
  , ".lan"
  , ".arpa"
  , ".corp"
  , ".intranet"
  , ".private"
  , ".localnet"
  ]

lastMaybe :: [a] -> Maybe a
lastMaybe []       = Nothing
lastMaybe [x]      = Just x
lastMaybe (_ : xs) = lastMaybe xs

isValidDnsLabel :: Text -> Bool
isValidDnsLabel lbl =
  let len = T.length lbl
   in len >= 1
        && len <= 63
        && case (T.uncons lbl, T.unsnoc lbl) of
          (Just (firstCh, _), Just (_, lastCh)) ->
            isLabelAlnum firstCh
              && isLabelAlnum lastCh
              && T.all isLabelChar lbl
          _ -> False
  where
    isLabelAlnum c = isLowerAsciiAlpha c || isAsciiDigit c
    isLabelChar c  = isLabelAlnum c || c == '-'

parseCanonicalPort :: Text -> Maybe Int
parseCanonicalPort rawPort =
  case T.uncons rawPort of
    Nothing -> Nothing
    Just (firstCh, rest)
      | firstCh >= '1'
          && firstCh <= '9'
          && T.length rest <= 4
          && T.all isAsciiDigit rest ->
            let val = T.foldl' (\acc c -> acc * 10 + (ord c - ord '0')) 0 rawPort
             in if val >= 1 && val <= 65535 then Just val else Nothing
      | otherwise -> Nothing

-- | Validate a Paymos API base URL against SSRF, credential leakage, and URL
-- parser differentials.
--
-- Accepts ONLY public root @https:\/\/@ URLs with valid multi-label DNS hostnames
-- and valid ICANN alphabetic or RFC 3492 punycode TLDs. Rejects:
--
-- * Cleartext @http:\/\/@ or any non-HTTPS scheme
-- * Userinfo credentials, query strings (@?@), fragments (@#@), or backslashes
-- * Non-root paths (such as @\/v1@ or @\/..@)
-- * CR, LF, NUL, whitespace, or ASCII\/C1 control characters
-- * All IPv4 and IPv6 literals (dotted, hex, octal, integer, short-form, mapped)
-- * @localhost@, internal suffixes (@.local@, @.internal@, @.arpa@, etc.),
--   single-label hostnames, and malformed punycode TLDs
isValidBaseUrl :: Text -> Bool
isValidBaseUrl = isRight . normalizeBaseUrl

-- | Validate and normalize a Paymos API base URL to a lowercase @https:\/\/@
-- root origin without a trailing slash (and omitting default port @:443@).
normalizeBaseUrl :: Text -> Either PaymosError Text
normalizeBaseUrl raw
  | T.null raw
      || not (T.all isAscii raw)
      || raw /= T.strip raw
      || T.any isDisallowedRawUrlChar raw =
        Left invalidBaseUrlErr
  | otherwise = do
      let (schemePart, afterScheme) = T.splitAt 8 raw
      if T.toLower schemePart /= "https://"
        then Left invalidBaseUrlErr
        else do
          let (rawAuth, rawPath) = T.breakOn "/" afterScheme
          if (rawPath /= "" && rawPath /= "/")
            || T.null rawAuth
            || T.any (\c -> c == '@' || c == '[' || c == ']' || c == '%') rawAuth
            then Left invalidBaseUrlErr
            else do
              (rawHost, mPort) <- splitHostPort rawAuth
              let host = T.toLower rawHost
              if not (isValidPublicDnsHost host)
                then Left invalidBaseUrlErr
                else do
                  verifyWithNetworkUri raw host mPort
                  case mPort of
                    Just p | p /= 443 -> Right ("https://" <> host <> ":" <> T.pack (show p))
                    _                 -> Right ("https://" <> host)
  where
    invalidBaseUrlErr :: PaymosError
    invalidBaseUrlErr =
      PaymosConfigurationError
        "Invalid base_url: must be a public root https:// DNS URL without userinfo, query, fragment, IP literal, or non-root path."

    isDisallowedRawUrlChar :: Char -> Bool
    isDisallowedRawUrlChar c =
      isControlOrC1Char c
        || isSpace c
        || c == '\\'
        || c == '?'
        || c == '#'

    splitHostPort :: Text -> Either PaymosError (Text, Maybe Int)
    splitHostPort auth =
      case T.splitOn ":" auth of
        [h] | not (T.null h) -> Right (h, Nothing)
        [h, p] | not (T.null h) ->
          case parseCanonicalPort p of
            Just portNum -> Right (h, Just portNum)
            Nothing      -> Left invalidBaseUrlErr
        _ -> Left invalidBaseUrlErr

    verifyWithNetworkUri :: Text -> Text -> Maybe Int -> Either PaymosError ()
    verifyWithNetworkUri rawUrl expectedHost expectedPort =
      case parseURI (T.unpack rawUrl) of
        Nothing -> Left invalidBaseUrlErr
        Just uri ->
          let schemeOk = map toLower (uriScheme uri) == "https:"
              pathOk   = uriPath uri == "" || uriPath uri == "/"
              qfOk     = null (uriQuery uri) && null (uriFragment uri)
           in case uriAuthority uri of
                Nothing -> Left invalidBaseUrlErr
                Just auth ->
                  let userOk = null (uriUserInfo auth)
                      hostOk = T.toLower (T.pack (uriRegName auth)) == expectedHost
                      portOk = uriPort auth == maybe "" (\p -> ":" <> show p) expectedPort
                   in if schemeOk && pathOk && qfOk && userOk && hostOk && portOk
                        then Right ()
                        else Left invalidBaseUrlErr

isValidPublicDnsHost :: Text -> Bool
isValidPublicDnsHost host
  | T.null host || T.length host > 253 = False
  | "." `T.isPrefixOf` host || "." `T.isSuffixOf` host || ".." `T.isInfixOf` host = False
  | Set.member host blockedHostnames = False
  | any (`T.isSuffixOf` host) blockedHostnameSuffixes = False
  | otherwise =
      let labels = T.splitOn "." host
       in case labels of
            (_ : _ : _) ->
              all isValidDnsLabel labels
                && maybe False isValidIcannTld (lastMaybe labels)
            _ -> False

isValidIcannTld :: Text -> Bool
isValidIcannTld tld
  | T.length tld >= 2 && T.length tld <= 63 && T.all isLowerAsciiAlpha tld = True
  | Just body <- T.stripPrefix "xn--" tld
  , not (T.null body)
  , T.length tld <= 63 =
      case punycodeDecode body of
        Nothing -> False
        Just decoded ->
          not (T.null decoded)
            && T.all isAlpha decoded
            && ("xn--" <> punycodeEncode decoded) == tld
  | otherwise = False

-- ---------------------------------------------------------------------------
-- Pure RFC 3492 Bootstring / Punycode for strict IDN TLD validation
-- ---------------------------------------------------------------------------

punycodeDigit :: Char -> Maybe Integer
punycodeDigit c
  | c >= 'a' && c <= 'z' = Just (toInteger (ord c - ord 'a'))
  | c >= '0' && c <= '9' = Just (toInteger (ord c - ord '0' + 26))
  | otherwise            = Nothing

encodePunycodeDigit :: Integer -> Char
encodePunycodeDigit d
  | d < 26    = chr (fromInteger d + ord 'a')
  | otherwise = chr (fromInteger (d - 26) + ord '0')

punycodeAdapt :: Integer -> Integer -> Bool -> Integer
punycodeAdapt delta0 numPoints firstTime =
  let d1 = if firstTime then delta0 `div` 700 else delta0 `div` 2
      d2 = d1 + (d1 `div` numPoints)
   in go d2 0
  where
    go d k
      | d > 455   = go (d `div` 35) (k + 36)
      | otherwise = k + ((36 * d) `div` (d + 38))

splitLastDash :: String -> (String, String)
splitLastDash s =
  case break (== '-') (reverse s) of
    (_, [])                 -> ("", s)
    (revRest, _ : revBasic) -> (reverse revBasic, reverse revRest)

insertAt :: Int -> a -> [a] -> [a]
insertAt idx val xs =
  let (before, after) = splitAt idx xs
   in before <> (val : after)

punycodeDecode :: Text -> Maybe Text
punycodeDecode input =
  let rawStr = T.unpack input
      (basicPart, extPart) = splitLastDash rawStr
   in if any (\c -> ord c >= 128) basicPart
        then Nothing
        else go 128 0 72 True (map (toInteger . ord) basicPart) extPart
  where
    maxLimit :: Integer
    maxLimit = 0x10FFFF * 64

    go :: Integer -> Integer -> Integer -> Bool -> [Integer] -> String -> Maybe Text
    go _ _ _ _ out [] =
      if null out || all (< 128) out
        then Nothing
        else Just (T.pack (map (chr . fromInteger) out))
    go n i bias firstTime out rest = do
      (i', remaining) <- decodeVarInt i 1 36 bias rest
      let outLen = toInteger (length out) + 1
          bias'  = punycodeAdapt (i' - i) outLen firstTime
          n'     = n + (i' `div` outLen)
          pos    = i' `mod` outLen
      if n' > 0x10FFFF || (n' >= 0xD800 && n' <= 0xDFFF)
        then Nothing
        else
          let out' = insertAt (fromInteger pos) n' out
           in go n' (pos + 1) bias' False out' remaining

    decodeVarInt :: Integer -> Integer -> Integer -> Integer -> String -> Maybe (Integer, String)
    decodeVarInt _ _ _ _ [] = Nothing
    decodeVarInt curI w k bias (ch : rest) = do
      d <- punycodeDigit ch
      let nextI = curI + d * w
      if nextI > maxLimit
        then Nothing
        else
          let t =
                if k <= bias
                  then 1
                  else if k >= bias + 26 then 26 else k - bias
           in if d < t
                then Just (nextI, rest)
                else
                  let nextW = w * (36 - t)
                   in if nextW > maxLimit
                        then Nothing
                        else decodeVarInt nextI nextW (k + 36) bias rest

punycodeEncode :: Text -> Text
punycodeEncode txt =
  let chars      = T.unpack txt
      cps        = map (toInteger . ord) chars
      basicChars = filter (\c -> ord c < 128) chars
      b          = toInteger (length basicChars)
      totalLen   = toInteger (length cps)
      prefix     = if b > 0 then basicChars <> "-" else basicChars
   in T.pack (prefix <> encodeLoop cps totalLen b b 128 0 72 [])
  where
    minAtLeast :: Integer -> [Integer] -> Maybe Integer
    minAtLeast threshold = L.foldl' step Nothing
      where
        step acc cp
          | cp < threshold = acc
          | otherwise =
              case acc of
                Nothing -> Just cp
                Just cur -> Just (min cur cp)

    encodeLoop :: [Integer] -> Integer -> Integer -> Integer -> Integer -> Integer -> Integer -> String -> String
    encodeLoop cps totalLen b h n delta bias revOut
      | h >= totalLen = reverse revOut
      | otherwise =
          case minAtLeast n cps of
            Nothing -> reverse revOut
            Just m ->
              let delta1 = delta + (m - n) * (h + 1)
                  (delta2, h2, bias2, revOut2) =
                    L.foldl' (stepCp m b) (delta1, h, bias, revOut) cps
               in encodeLoop cps totalLen b h2 (m + 1) (delta2 + 1) bias2 revOut2

    stepCp :: Integer -> Integer -> (Integer, Integer, Integer, String) -> Integer -> (Integer, Integer, Integer, String)
    stepCp m b (curDelta, curH, curBias, revOut) cp
      | cp < m    = (curDelta + 1, curH, curBias, revOut)
      | cp == m   =
          let digits = encodeDelta curDelta 36 curBias []
              nextBias = punycodeAdapt curDelta (curH + 1) (curH == b)
           in (0, curH + 1, nextBias, digits <> revOut)
      | otherwise = (curDelta, curH, curBias, revOut)

    encodeDelta :: Integer -> Integer -> Integer -> String -> String
    encodeDelta q k bias revAcc =
      let t =
            if k <= bias
              then 1
              else if k >= bias + 26 then 26 else k - bias
       in if q < t
            then encodePunycodeDigit q : revAcc
            else
              let digit = t + ((q - t) `mod` (36 - t))
                  nextQ = (q - t) `div` (36 - t)
               in encodeDelta nextQ (k + 36) bias (encodePunycodeDigit digit : revAcc)
