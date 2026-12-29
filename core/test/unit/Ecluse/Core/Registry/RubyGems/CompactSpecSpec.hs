-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Genuine Ruby-generated specifications preserve native bytes and independent identity observations.
module Ecluse.Core.Registry.RubyGems.CompactSpecSpec (spec) where

import Codec.Compression.Zlib qualified as Zlib
import Data.Aeson (Value (..), eitherDecodeStrict', object, toJSON, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Hedgehog (evalIO)
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog, modifyMaxShrinks)

import Ecluse.Core.Package (renderPackageName)
import Ecluse.Core.Package.Entry (EntryKey (RecordEntry))
import Ecluse.Core.Package.Hash (HashAlg (SHA256), mkHash, sha256Hex)
import Ecluse.Core.Registry (ParseError (..))
import Ecluse.Core.Registry.RubyGems.CompactSpec
import Ecluse.Core.Registry.RubyGems.Document
import Ecluse.Core.Registry.RubyGems.Marshal
import Ecluse.Core.Registry.RubyGems.Project (unGemPlatform)
import Ecluse.Core.Security.Limits (Limits (..), defaultLimits)
import Ecluse.Core.Version (renderVersion)
import Ecluse.Test.Mutation (damageShrinks, survivesDamage)
import Ecluse.Test.Support (expectRight)

spec :: Spec
spec = do
    nativeSpec
    damagedSpec

nativeSpec :: Spec
nativeSpec = describe "native compact specifications" $ do
    it "matches Ruby's independent manifest for every genuine specification" $ do
        manifest <- readFileBS "test/fixtures/rubygems/manifest.json" >>= expectRight . eitherDecodeStrict'
        releases <- case manifest of
            Object fields | Just (Array rows) <- KeyMap.lookup "releases" fields -> pure (toList rows)
            _ -> fail "native manifest has no releases"
        for_ releases $ \case
            Object fields | Just (String path) <- KeyMap.lookup "compact" fields -> do
                bytes <- readFileBS ("test/fixtures/rubygems/" <> toString path)
                compact <- decodeCompactSpec defaultLimits (const (pure ())) bytes >>= expectRight
                compactSpecBytes compact `shouldBe` bytes
                let specification = compactSpecification compact
                    observed = object ["name" .= renderPackageName (specificationName specification), "version" .= renderVersion (specificationVersion specification), "platform" .= unGemPlatform (specificationPlatform specification)]
                    expected = Object (KeyMap.filterWithKey (\key _ -> key `elem` ["name", "version", "platform"]) fields)
                observed `shouldBe` expected
                Just (String (T.intercalate ", " (toList (specificationRequiredRuby specification)))) `shouldBe` KeyMap.lookup "required_ruby_version" fields
                Just (String (T.intercalate ", " (toList (specificationRequiredRubyGems specification)))) `shouldBe` KeyMap.lookup "required_rubygems_version" fields
                Just (toJSON (specificationMetadata specification)) `shouldBe` KeyMap.lookup "metadata" fields
                manifestRuntime <$> KeyMap.lookup "dependencies" fields `shouldBe` Just (runtimeOf specification)
            _ -> fail "native manifest contains an invalid release"
    it "binds runtime requirements and exact identity to the selected native source row" $ do
        bytes <- readFileBS "test/fixtures/rubygems/quick/Marshal.4.8/ecluse-fixture-root-1.0.0.gemspec.rz"
        artifact <- readFileBS "test/fixtures/rubygems/gems/ecluse-fixture-root-1.0.0.gem"
        compact <- decodeCompactSpec defaultLimits (const (pure ())) bytes >>= expectRight
        checksum <- expectRight (mkHash SHA256 (sha256Hex artifact))
        let specification = compactSpecification compact
        coordinate <- expectRight (specificationCoordinate specification)
        let row = GemRow (RecordEntry 0) coordinate (specificationDependencies specification) (">=3.2" :| []) (">=3.4" :| []) checksum Nothing Map.empty ""
        checkGemSpecification coordinate row specification `shouldBe` Right specification
        for_ [(row{grDependencies = []}, "runtime dependencies"), (row{grRequiredRuby = ">= 999" :| []}, "required Ruby"), (row{grRequiredRubyGems = ">= 999" :| []}, "required RubyGems")] $ \(changed, fact) -> do
            result <- validateCompactSpec defaultLimits (const (pure ())) coordinate changed bytes
            void result `shouldBe` Left (ParseError ("native specification " <> fact <> " disagree" <> (if fact == "runtime dependencies" then "" else "s") <> " with source metadata"))
        -- rubygems.org writes an empty field for a requirement its index lost.
        let unstated = row{grRequiredRubyGems = ">= 0" :| []}
        checkGemSpecification coordinate unstated specification `shouldSatisfy` isLeft
        checkGemSpecification coordinate unstated{grExtras = Map.singleton "rubygems" ""} specification `shouldBe` Right specification
    it "accepts historical native layouts observed through Ruby's reference loader" $ do
        manifest <- readFileBS "test/fixtures/rubygems/legacy.json" >>= expectRight . eitherDecodeStrict'
        layouts <- case manifest of
            Object fields | Just (Array rows) <- KeyMap.lookup "layouts" fields -> pure (toList rows)
            _ -> fail "legacy manifest has no layouts"
        for_ layouts $ \case
            Object fields | Just (String path) <- KeyMap.lookup "path" fields -> do
                bytes <- readFileBS ("test/fixtures/rubygems/" <> toString path)
                compact <- decodeCompactSpec defaultLimits (const (pure ())) bytes >>= expectRight
                compactSpecBytes compact `shouldBe` bytes
                let specification = compactSpecification compact
                Just (String (renderPackageName (specificationName specification))) `shouldBe` KeyMap.lookup "decoded_name" fields
                Just (String (renderVersion (specificationVersion specification))) `shouldBe` KeyMap.lookup "decoded_version" fields
                Just (String (unGemPlatform (specificationPlatform specification))) `shouldBe` KeyMap.lookup "decoded_platform" fields
                -- Ruby reports a layout without a metadata field as null, which the reader keeps as no entries.
                Just (toJSON (specificationMetadata specification)) `shouldBe` (KeyMap.lookup "decoded_metadata" fields <&> \case Null -> Object mempty; other -> other)
                legacyRuntime <$> KeyMap.lookup "dependencies" fields `shouldBe` Just [(name, T.intercalate ", " clauses) | (name, clauses) <- runtimeOf specification]
            _ -> fail "legacy manifest contains an invalid layout"
    it "refuses each Marshal class and instance variable outside the specification allowlist"
        $ for_
            [ (marshal (userDefined "Evil" "x"), "unsupported Marshal user-defined class")
            , (specificationOf ("[\x06U" <> symbol "Evil" <> "0"), "unsupported Marshal user-marshal class")
            , (specificationOf ("[\x06o" <> symbol "Evil" <> "\x00"), "unsupported Marshal object class")
            , (specificationOf ("[\x06I\x22\x06x\x06" <> symbol "@evil" <> "\x22\x06y"), "unsupported Marshal instance variable")
            , (specificationOf ("[\x06I\x22\x06x\x06" <> symbol "E" <> "o" <> symbol "Evil" <> "\x00"), "unsupported Marshal object class")
            ]
        $ \(bytes, reason) -> decodeGemSpecification defaultLimits bytes `shouldBe` Left (ParseError reason)
    it "refuses a dependency whose oldest requirement field holds a value, which Ruby reads first" $ do
        layout <- BSL.toStrict . Zlib.decompress . BSL.fromStrict <$> readFileBS "test/fixtures/rubygems/legacy/spec-untyped-dependency.gemspec.rz"
        let oldest = "@version_requirement"
            (kept, held) = BS.breakSubstring (oldest <> "0") layout
            stated = kept <> oldest <> "T" <> BS.drop (BS.length oldest + 1) held
        decodeGemSpecification defaultLimits layout `shouldSatisfy` isRight
        decodeGemSpecification defaultLimits stated `shouldBe` Left (ParseError "unsupported Gem::Dependency field")
    it "refuses a field that holds another type than any RubyGems release wrote" $ do
        layout <- BSL.toStrict . Zlib.decompress . BSL.fromStrict <$> readFileBS "test/fixtures/rubygems/quick/Marshal.4.8/ecluse-fixture-root-1.0.0.gemspec.rz"
        fields <-
            expectRight (decodeMarshal defaultLimits layout) >>= \outer -> case stripInstanceVariables outer of
                MUserDefined _ body ->
                    expectRight (decodeMarshal defaultLimits body) >>= \case
                        MArray fields -> pure fields
                        _ -> fail "the specification is not an array"
                _ -> fail "the fixture is not a specification"
        let holding held index = encodeMarshal (MUserDefined "Gem::Specification" (encodeMarshal (MArray [if at == index then held else field | (at, field) <- zip [0 :: Int ..] fields])))
            decoded held index = decodeGemSpecification defaultLimits (holding held index)
            (rubygems, dependencies, rubyforge, email, authors, documentation) = (7, 9, 10, 11, 12, 15)
        for_ [rubygems, rubyforge, email, authors, documentation] $ \index -> decoded MNil index `shouldSatisfy` isRight
        specificationRequiredRubyGems <$> decoded MNil rubygems `shouldBe` Right (">= 0" :| [])
        for_ [email, authors] $ \index -> decoded (MArray [nativeString "a", MNil]) index `shouldSatisfy` isRight
        decoded (MInteger 1) documentation `shouldBe` Left (ParseError "invalid specification documentation flag")
        for_ [rubyforge, email] $ \index -> decoded (MInteger 1) index `shouldBe` Left (ParseError "expected Marshal string")
        for_ [email, authors] $ \index -> decoded (MArray [MInteger 1]) index `shouldBe` Left (ParseError "expected Marshal string")
        decoded (MInteger 1) rubygems `shouldSatisfy` isLeft
        decoded (MArray [MObject "Gem::Dependency" [("@evil", MNil)]]) dependencies `shouldBe` Left (ParseError "unsupported Gem::Dependency field")
    it "rejects trailing compressed or Marshal bytes and checks body/depth bounds" $ do
        bytes <- readFileBS "test/fixtures/rubygems/quick/Marshal.4.8/ecluse-fixture-root-1.0.0.gemspec.rz"
        for_ [bytes <> "junk", BS.take (BS.length bytes - 1) bytes, BSL.toStrict (Zlib.compress "\x04\x08\x30")] $ \malformed -> do
            result <- decodeCompactSpec defaultLimits (const (pure ())) malformed
            result `shouldSatisfy` isLeft
        decodeGemSpecification defaultLimits (BSL.toStrict (Zlib.decompress (BSL.fromStrict bytes)) <> "junk") `shouldSatisfy` isLeft
        result <- decodeCompactSpec defaultLimits{maxMetadataBytes = BS.length bytes - 1} (const (pure ())) bytes
        result `shouldSatisfy` isLeft
        deep <- decodeCompactSpec defaultLimits{maxNestingDepth = 1} (const (pure ())) bytes
        deep `shouldSatisfy` isLeft

-- Hand-built Marshal 4.8: a version header, then lengths under 123 as one byte offset by five.
marshal :: ByteString -> ByteString
marshal body = "\x04\x08" <> body

specificationOf :: ByteString -> ByteString
specificationOf inner = marshal (userDefined "Gem::Specification" (marshal inner))

userDefined :: ByteString -> ByteString -> ByteString
userDefined name payload = "u" <> symbol name <> counted payload

symbol :: ByteString -> ByteString
symbol name = ":" <> counted name

counted :: ByteString -> ByteString
counted bytes = BS.singleton (fromIntegral (BS.length bytes + 5)) <> bytes

-- Each runtime dependency's name and native requirement clauses, as the reader keeps them.
runtimeOf :: GemSpecification -> [(Text, [Text])]
runtimeOf specification = [(renderPackageName (gdName dependency), toList (gdRequirement dependency)) | dependency <- specificationDependencies specification]

-- Ruby's runtime dependencies in manifest.json: objects with a type and operator-version pairs.
manifestRuntime :: Value -> [(Text, [Text])]
manifestRuntime = \case
    Array rows ->
        [ (name, [operator <> " " <> version | Array clause <- toList requirements, [String operator, String version] <- [toList clause]])
        | Object row <- toList rows
        , Just (String "runtime") <- [KeyMap.lookup "type" row]
        , Just (String name) <- [KeyMap.lookup "name" row]
        , Just (Array requirements) <- [KeyMap.lookup "requirements" row]
        ]
    _ -> []

-- Ruby's runtime dependencies in legacy.json: name, type and the requirement Ruby renders.
legacyRuntime :: Value -> [(Text, Text)]
legacyRuntime = \case
    Array rows -> [(name, requirement) | Array row <- toList rows, [String name, String "runtime", String requirement] <- [toList row]]
    _ -> []

damagedSpec :: Spec
damagedSpec = describe "damaged input" . modifyMaxShrinks (const damageShrinks) $ do
    it "answers every damaged compressed specification with a specification or a refusal" $ hedgehog $ do
        seeds <- evalIO (traverse readFileBS quickSeeds)
        survivesDamage seeds show decode
    -- Damage under intact compression reaches the Marshal reader and the specification checks.
    it "answers every damaged specification under intact compression with a specification or a refusal" $ hedgehog $ do
        seeds <- evalIO (traverse (fmap inflate . readFileBS) quickSeeds)
        survivesDamage seeds show (decode . BSL.toStrict . Zlib.compress . BSL.fromStrict)
  where
    decode = decodeCompactSpec defaultLimits (const pass)
    inflate = BSL.toStrict . Zlib.decompress . BSL.fromStrict

-- The quick specifications of four genuine gems, plain, native and platform releases among them.
quickSeeds :: NonEmpty FilePath
quickSeeds =
    fmap
        (\gem -> "test/fixtures/rubygems/quick/Marshal.4.8/ecluse-fixture-" <> gem <> ".gemspec.rz")
        ("root-1.0.0" :| ["native-1.0.0", "leaf-2.1.0.pre.1", "platform-1.0.0-x86_64-linux-musl"])
