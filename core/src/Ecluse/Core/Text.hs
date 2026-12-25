-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE MagicHash #-}

{- | Shared text parsing, character classes, rendering and storage without dependencies on other core modules.
Inbound routes and outbound artifact filenames share the same path-component gate.
-}
module Ecluse.Core.Text (
    nonBlank,
    stripTrailingSlash,
    joinUrlPath,
    resolveReference,
    urlFilename,
    urlFilenameComponent,
    isSafeComponent,
    afterFirst,
    LowerPrefix,
    httpsPrefix,
    httpPrefix,
    lowerPrefixChars,
    isPrefixOfLowered,
    toLowerUnlessAsciiUnchanged,
    registryPath,
    isAsciiAlphaNum,
    readDecimalText,
    readHexText,
    writeDigits,
    displayExceptionT,
    joinAlternatives,
    textStorageBytes,
) where

import Control.Monad.ST (ST)
import Data.Array.Byte (ByteArray (..))
import Data.Char (isAsciiLower, isAsciiUpper, isControl, isDigit)
import Data.Primitive.ByteArray (MutableByteArray, writeByteArray)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.Internal qualified as TI
import Data.Text.Read qualified as TR
import GHC.Exts (Int (I#), sizeofByteArray#)
import Network.HTTP.Types.URI (urlDecode)

-- | The text trimmed of surrounding whitespace, or 'Nothing' when nothing remains. An empty or all-whitespace value therefore counts as absent.
nonBlank :: Text -> Maybe Text
nonBlank t =
    let trimmed = T.strip t
     in if T.null trimmed then Nothing else Just trimmed

-- | Drop every trailing slash from a URL base, so @https:\/\/host\/\/@ and @https:\/\/host@ agree.
stripTrailingSlash :: Text -> Text
stripTrailingSlash = T.dropWhileEnd (== '/')

-- | Join a URL base and an already-encoded path with exactly one slash, whatever trailing slashes the base writes. It appends the path verbatim, and neither encodes nor validates it.
joinUrlPath :: Text -> Text -> Text
joinUrlPath b path = stripTrailingSlash b <> "/" <> path

{- | Resolve a relative reference against the URL of the document that wrote it, as RFC 3986 section 5 does for a path.
An absolute URL, a scheme-relative one and a bare query or fragment come back as written, for the caller to judge.
-}
resolveReference :: Text -> Text -> Text
resolveReference document reference
    | hasScheme || "//" `T.isPrefixOf` reference || T.null path = reference
    | "/" `T.isPrefixOf` path = root <> withoutDots path <> suffix
    | otherwise = root <> withoutDots (directory <> path) <> suffix
  where
    -- Read first and alone, since nearly every index writes absolute URLs.
    hasScheme = T.any (== ':') (T.takeWhile (\ch -> ch /= '/' && not (endsPath ch)) reference)
    (path, suffix) = T.break endsPath reference
    (scheme, afterScheme) = T.breakOnEnd "://" (T.takeWhile (not . endsPath) document)
    (authority, documentPath) = T.break (== '/') afterScheme
    root = scheme <> authority
    directory = if T.null documentPath then "/" else T.dropWhileEnd (/= '/') documentPath
    endsPath ch = ch == '?' || ch == '#'

    -- A segment that climbs past the root stays there.
    withoutDots = T.intercalate "/" . ("" :) . reverse . foldl' climb [] . drop 1 . T.splitOn "/"
    climb kept = \case
        "." -> kept
        ".." -> drop 1 kept
        segment -> segment : kept

-- | The final URL path component, preserving its encoded spelling without query or fragment. Both the raw and once-decoded component must pass 'isSafeComponent', with valid decoded UTF-8.
urlFilename :: Text -> Maybe Text
urlFilename url = do
    let filename = urlFilenameComponent url
    guard (isSafeComponent filename)
    when (T.any (== '%') filename) $ do
        decoded <- rightToMaybe (TE.decodeUtf8' (urlDecode False (encodeUtf8 filename)))
        guard (isSafeComponent decoded)
    pure filename

-- | The raw final URL path component without query or fragment, possibly empty. No decoding or validation occurs. Callers must validate and encode it before URL construction.
urlFilenameComponent :: Text -> Text
urlFilenameComponent = T.takeWhileEnd (/= '/') . T.takeWhile inPath
  where
    inPath ch = ch /= '?' && ch /= '#'

-- | Refuse empty components, traversal, separators, and controls. Callers must still percent-encode on URL construction.
isSafeComponent :: Text -> Bool
isSafeComponent c =
    not (T.null c)
        && c /= "."
        && c /= ".."
        && T.all safeChar c
  where
    safeChar ch = ch /= '/' && ch /= '\\' && not (isControl ch)

-- | The text after @needle@'s first occurrence, or all of @hay@ if absent. The scheme separator matches first, so a crafted "https://169.254.169.254/x?u=https://ok" gates on the host dialled.
afterFirst :: Text -> Text -> Text
afterFirst needle hay = fromMaybe hay (T.stripPrefix needle (snd (T.breakOn needle hay)))

-- | A lower-case prefix with its length in characters, so checking for it never measures a text. The constructor stays private, so each count sits beside its prefix in this module.
data LowerPrefix = LowerPrefix Int Text
    deriving stock (Show)

-- | The @https://@ scheme prefix.
httpsPrefix :: LowerPrefix
httpsPrefix = LowerPrefix 8 "https://"

-- | The @http://@ scheme prefix.
httpPrefix :: LowerPrefix
httpPrefix = LowerPrefix 7 "http://"

-- | The prefix's length in characters.
lowerPrefixChars :: LowerPrefix -> Int
lowerPrefixChars (LowerPrefix chars _) = chars

-- | Whether the prefix begins the lower-cased text. It lowers only the prefix's length of the text, which suffices because 'Data.Text.toLower' maps each character on its own to at least one.
isPrefixOfLowered :: LowerPrefix -> Text -> Bool
isPrefixOfLowered (LowerPrefix chars prefix) t = lowered == prefix
  where
    -- Equality, not 'Data.Text.isPrefixOf', which streams both texts and allocates for each character.
    lowered = T.take chars (T.toLower (T.take chars t))

-- | Unicode lowercase, retaining the input when every character is ASCII and none is uppercase.
toLowerUnlessAsciiUnchanged :: Text -> Text
toLowerUnlessAsciiUnchanged t
    | T.all unchanged t = t
    | otherwise = T.toLower t
  where
    unchanged c = c <= '\x7f' && not (isAsciiUpper c)

-- | The path half of an absolute URL, from the first slash after the authority. It splits on the first scheme separator, so a later one inside the URL cannot move where the path starts.
registryPath :: Text -> Text
registryPath raw = T.dropWhile (/= '/') (afterFirst "://" raw)

-- | An ASCII letter or an ASCII digit. 'Data.Char.isAlphaNum' also takes the letters and digits outside ASCII.
isAsciiAlphaNum :: Char -> Bool
isAsciiAlphaNum c = isAsciiUpper c || isAsciiLower c || isDigit c

-- | The non-negative integer a bare decimal digit run spells, 'Nothing' for anything else. Stricter than 'readMaybe', which also takes a sign, @0x10@, @0o10@, @  5@, and @(5)@.
readDecimalText :: (Integral a) => Text -> Maybe a
readDecimalText = readWholly TR.decimal

-- | The non-negative integer a bare hexadecimal digit run spells. The @0x@ prefix that @Data.Text.Read.hexadecimal@ takes is refused, so a caller strips and judges the prefix itself.
readHexText :: (Integral a) => Text -> Maybe a
readHexText t
    | isPrefixOfLowered hexPrefix t = Nothing
    | otherwise = readWholly TR.hexadecimal t

hexPrefix :: LowerPrefix
hexPrefix = LowerPrefix 2 "0x"

-- The value a reader produced, only when it consumed the whole input. Trailing text is a
-- refusal rather than a silent prefix parse.
readWholly :: TR.Reader a -> Text -> Maybe a
readWholly textReader t = case textReader t of
    Right (n, rest) | T.null rest -> Just n
    _ -> Nothing

-- | Write a magnitude in decimal, its last digit at the offset and the digits before it at the offsets below. No write is bounds-checked: the caller must have reserved room for every digit.
writeDigits :: MutableByteArray st -> Int -> Word -> ST st ()
writeDigits buffer !at !value = do
    writeByteArray buffer at (0x30 + fromIntegral (value `rem` 10) :: Word8)
    if value >= 10 then writeDigits buffer (at - 1) (value `quot` 10) else pass

-- | Render an exception as 'Text' for a log line or error value.
displayExceptionT :: (Exception e) => e -> Text
displayExceptionT = toText . displayException

-- | Join items as prose alternatives: @a@, @a or b@, @a, b or c@.
joinAlternatives :: [Text] -> Text
joinAlternatives items = case reverse items of
    final : earlier@(_ : _) -> T.intercalate ", " (reverse earlier) <> " or " <> final
    _ -> T.intercalate ", " items

-- | The byte size of the array behind a text. A slice keeps the whole array of the text it came from.
textStorageBytes :: Text -> Int
textStorageBytes (TI.Text (ByteArray array) _ _) = I# (sizeofByteArray# array)
