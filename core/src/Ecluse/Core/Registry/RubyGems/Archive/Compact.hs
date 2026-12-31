-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Build the compact specification of a gem from the metadata inside it, as a registry does when it indexes one.

@gem install@ reads that file before the gem, and a private registry can hold a gem without serving it. The fields and
their order are those of @Gem::Specification#_dump@. The result is unchecked: a caller validates it as it would a
registry's own.
-}
module Ecluse.Core.Registry.RubyGems.Archive.Compact (
    compactSpecOf,
    nativePlatformParts,
) where

import Data.Bits (shiftL, (.|.))
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, toLazyByteString, word16LE, word32BE, word32LE, word8)
import Data.ByteString.Lazy qualified as LBS
import Data.Char (isAlphaNum, isDigit)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time.Calendar (Day, fromGregorian, toGregorian)
import Data.Time.Format (defaultTimeLocale, parseTimeM)
import Text.Libyaml qualified as Y

import Ecluse.Core.Registry (ParseError (ParseError))
import Ecluse.Core.Registry.RubyGems.Archive.Yaml
import Ecluse.Core.Registry.RubyGems.Marshal (MarshalValue (..), encodeMarshal, nativeString)

-- | The zlib-compressed specification for one decoded @metadata.gz@ document.
compactSpecOf :: YamlValue -> Either ParseError ByteString
compactSpecOf document = do
    fields <- yamlMapping document
    let field name = yamlField name fields
        orElse absent convert name = maybe (Right absent) convert (Map.lookup name fields)
        text = orElse (nativeString "") (fmap nativeString . yamlText)
        nullable = orElse MNil nullableValue
        listed = orElse (MArray []) stringList
    name <- field "name" >>= yamlNativeText
    version <- field "version" >>= versionValue
    schema <- field "specification_version" >>= yamlText >>= maybeToRight (ParseError "invalid gem specification version") . schemaNumber
    requiredRuby <- field "required_ruby_version" >>= requirementValue
    requiredGems <- maybe (Right anyVersion) requirementValue (mfilter (not . isYamlNull) (Map.lookup "required_rubygems_version" fields))
    dependencies <- field "dependencies" >>= yamlSequence >>= traverse dependencyValue
    platform <- field "platform" >>= platformText
    summary <- text "summary"
    toolVersion <- text "rubygems_version"
    email <- nullable "email"
    description <- nullable "description"
    homepage <- nullable "homepage"
    authors <- listed "authors"
    licences <- listed "licenses"
    metadata <- orElse (MHash []) stringHash "metadata"
    let released = fromMaybe defaultDate (Map.lookup "date" fields >>= rightToMaybe . yamlText >>= releaseDate)
    pure . storedZlib . encodeMarshal . MUserDefined "Gem::Specification" . encodeMarshal $
        MArray
            [ toolVersion
            , MInteger schema
            , nativeString name
            , version
            , timeValue released
            , summary
            , requiredRuby
            , requiredGems
            , nativeString platform
            , MArray dependencies
            , nativeString ""
            , email
            , authors
            , description
            , homepage
            , MBool True
            , platformValue platform
            , licences
            , metadata
            ]

-- Every known schema is one digit, or -1. A longer spelling is not worth parsing.
schemaNumber :: Text -> Maybe Integer
schemaNumber written = guard (T.compareLength written 2 /= GT) >> readMaybe (toString written)

nullableValue :: YamlValue -> Either ParseError MarshalValue
nullableValue value = case value of
    YamlSequence{} -> stringList value
    YamlScalar tag Y.Plain written | tag `elem` [Y.NoTag, Y.NullTag] && T.toLower written `elem` ["", "~", "null"] -> Right MNil
    _ -> nativeString <$> yamlText value

stringList :: YamlValue -> Either ParseError MarshalValue
stringList = \case
    -- RubyGems keeps only the strings of a list of authors.
    value@YamlSequence{} -> MArray . filter (/= MNil) <$> (yamlSequence value >>= traverse nullableValue)
    -- An old gem can write one author, or none, as a scalar.
    value -> nullableValue value <&> \case MNil -> MArray []; author -> MArray [author]

stringHash :: YamlValue -> Either ParseError MarshalValue
stringHash value = MHash . map (bimap nativeString nativeString) . Map.toAscList <$> (yamlMapping value >>= traverse yamlText)

-- What RubyGems assumes of a gem that states no requirement on it.
anyVersion :: MarshalValue
anyVersion = MUserMarshal "Gem::Requirement" (MArray [MArray [MArray [nativeString ">=", MUserMarshal "Gem::Version" (MArray [nativeString "0"])]]])

versionValue :: YamlValue -> Either ParseError MarshalValue
versionValue value = do
    raw <- yamlMapping value >>= yamlField "version" >>= yamlNativeText
    pure (MUserMarshal "Gem::Version" (MArray [nativeString raw]))

requirementValue :: YamlValue -> Either ParseError MarshalValue
requirementValue value = do
    clauses <- yamlMapping value >>= yamlField "requirements" >>= yamlSequence >>= traverse clause
    pure (MUserMarshal "Gem::Requirement" (MArray [MArray clauses]))
  where
    clause raw =
        yamlSequence raw >>= \case
            [operator, version] -> (\op held -> MArray [nativeString op, held]) <$> yamlText operator <*> versionValue version
            _ -> Left (ParseError "invalid gem metadata requirement clause")

dependencyValue :: YamlValue -> Either ParseError MarshalValue
dependencyValue value = do
    fields <- yamlMapping value
    name <- yamlField "name" fields >>= yamlNativeText
    unless (maybe True isYamlNull (Map.lookup "version_requirement" fields)) (Left (ParseError "unsupported Gem::Dependency YAML field"))
    -- Gems built before RubyGems 1.4 state the requirement under its older name alone.
    wanted <- maybe (yamlField "version_requirements" fields) Right (Map.lookup "requirement" fields) >>= requirementValue
    kind <- maybe (Right "runtime") yamlText (Map.lookup "type" fields)
    let prerelease = (Map.lookup "prerelease" fields >>= rightToMaybe . yamlText) == Just "true"
    pure . MObject "Gem::Dependency" $
        [ ("@name", nativeString name)
        , ("@requirement", wanted)
        , ("@type", MSymbol (encodeUtf8 (fromMaybe kind (T.stripPrefix ":" kind))))
        , ("@prerelease", MBool prerelease)
        , ("@version_requirements", wanted)
        ]

platformText :: YamlValue -> Either ParseError Text
platformText = \case
    value@YamlScalar{} -> yamlText value
    value -> do
        fields <- yamlMapping value
        parts <- traverse (\name -> yamlField name fields >>= yamlNativeString) ["cpu", "os", "version"]
        pure (T.intercalate "-" (filter (not . T.null) (catMaybes parts)))

platformValue :: Text -> MarshalValue
platformValue raw
    | raw == "ruby" || T.null raw = nativeString "ruby"
    | otherwise = MObject "Gem::Platform" [("@cpu", part cpu), ("@os", part os), ("@version", part version)]
  where
    (cpu, os, version) = nativePlatformParts raw
    part = maybe MNil nativeString

{- | The CPU, system and version @Gem::Platform.new@ reads from a platform name, which an installer compares with its
own. The order of the systems is that of RubyGems, because one name can contain another.
-}
nativePlatformParts :: Text -> (Maybe Text, Maybe Text, Maybe Text)
nativePlatformParts raw = case rejoined (T.splitOn "-" raw) of
    [cpu, os, version] | numeric version -> (Just (canonical cpu), Just os, Just version)
    [alone] -> system Nothing alone
    cpu : os : _ -> system (Just (canonical cpu)) os
    [] -> (Nothing, Just "unknown", Nothing)
  where
    -- A trailing part that is not a version belongs to the system, as in x86_64-linux-musl.
    rejoined parts = case reverse parts of
        extra : previous : rest@(_ : _) | not (endsNumeric extra) -> reverse (previous <> "-" <> extra : rest)
        _ -> parts
    canonical cpu = if any i86 (T.tails cpu) then "x86" else cpu
    i86 part = case toString (T.take 4 part) of
        ['i', digit, '8', '6'] -> isDigit digit
        _ -> False
    numeric version = case T.splitOn "." version of
        [whole] -> digits whole
        [whole, fraction] -> digits whole && digits fraction
        _ -> False
    digits part = not (T.null part) && T.all isDigit part
    endsNumeric part = maybe False (isDigit . snd) (T.unsnoc part)
    system cpu os = fromMaybe (cpu, Just "unknown", Nothing) (asum (map (\known -> known cpu os) systems))
    systems =
        [ within "aix" digitsAfter
        , within "cygwin" (const Nothing)
        , within "darwin" digitsAfter
        , exactly "macruby" "macruby"
        , within "freebsd" digitsAfter
        , exactly "java" "java"
        , exactly "jruby" "java"
        , leading "java"
        , leading "dalvik"
        , leading "dotnet"
        , within "linux" wordAfter
        , within "mingw32" (const Nothing)
        , within "mingw" wordAfter
        , mswin
        , within "netbsdelf" (const Nothing)
        , within "openbsd" decimalAfter
        , within "solaris" decimalAfter
        , within "wasi" (const Nothing)
        ]
    exactly spelling name cpu os = (cpu, Just name, Nothing) <$ guard (os == spelling)
    leading name cpu os = (\rest -> (cpu, Just name, nonEmptyText (T.takeWhile (\c -> isDigit c || c == '.') rest))) <$> T.stripPrefix name os
    within name version cpu os = case T.breakOn name os of
        (_, found) | Just rest <- T.stripPrefix name found -> Just (cpu, Just name, version rest)
        _ -> Nothing
    mswin cpu os = do
        found <- T.stripPrefix "mswin" (snd (T.breakOn "mswin" os))
        let (bits, rest) = T.span isDigit found
        guard (not (T.null bits))
        let version = nonEmptyText . T.takeWhile isDigit =<< T.stripPrefix "_" rest
        pure (cpu <|> ("x86" <$ guard ("32" `T.isSuffixOf` bits)), Just ("mswin" <> bits), version)
    digitsAfter = nonEmptyText . T.takeWhile isDigit
    wordAfter rest = nonEmptyText (T.takeWhile (\c -> isAlphaNum c || c == '_') (fromMaybe rest (T.stripPrefix "-" rest)))
    decimalAfter rest =
        let (whole, point) = T.span isDigit rest
            fraction = maybe "" (T.takeWhile isDigit) (T.stripPrefix "." point)
         in whole <> "." <> fraction <$ guard (not (T.null whole) && not (T.null fraction))
    nonEmptyText part = part <$ guard (not (T.null part))

-- RubyGems keeps the release day alone, as midnight in UTC.
releaseDate :: Text -> Maybe Day
releaseDate = parseTimeM False defaultTimeLocale "%Y-%m-%d" . toString . T.take 10

-- The day RubyGems gives a gem that states none.
defaultDate :: Day
defaultDate = fromGregorian 1980 1 2

-- Ruby's packed Time: two little-endian words, the first holding the UTC mark, year, month, day and hour.
timeValue :: Day -> MarshalValue
timeValue day = MInstance (MUserDefined "Time" (built (word32LE packed <> word32LE 0))) [("zone", MInstance (MString "UTC") [("E", MBool False)])]
  where
    (year, month, dayOfMonth) = toGregorian day
    packed = 3 `shiftL` 30 .|. fromInteger (year - 1900) `shiftL` 14 .|. fromIntegral (month - 1) `shiftL` 10 .|. fromIntegral dayOfMonth `shiftL` 5

-- A zlib stream of stored blocks. A specification is a few kilobytes, so it is framed and not compressed.
storedZlib :: ByteString -> ByteString
storedZlib raw = built (word8 0x78 <> word8 0x01 <> blocks raw <> word32BE (adler32 raw))
  where
    blocks bytes =
        let (block, rest) = BS.splitAt 65535 bytes
            size = fromIntegral (BS.length block) :: Word16
         in word8 (if BS.null rest then 1 else 0) <> word16LE size <> word16LE (maxBound - size) <> byteString block <> if BS.null rest then mempty else blocks rest

adler32 :: ByteString -> Word32
adler32 = pack . BS.foldl' step (1, 0)
  where
    step (!low, !high) byte = let next = (low + fromIntegral byte) `mod` 65521 in (next, (high + next) `mod` 65521)
    pack (low, high) = high `shiftL` 16 .|. low

built :: Builder -> ByteString
built = LBS.toStrict . toLazyByteString
