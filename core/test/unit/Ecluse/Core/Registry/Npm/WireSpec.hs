-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
-- The totality properties below are polymorphic in the decoded type @a@, which appears
-- only under a type application at each call site (e.g. @valueDecodeIsTotal \@Dist@).
-- That is what AllowAmbiguousTypes is for.
{-# LANGUAGE AllowAmbiguousTypes #-}

module Ecluse.Core.Registry.Npm.WireSpec (spec) where

import Data.Aeson (
    FromJSON,
    Result (Error, Success),
    eitherDecode,
    eitherDecodeStrict,
    fromJSON,
 )
import Data.Map.Strict qualified as Map
import Hedgehog (PropertyT, annotateShow, forAll)
import Hedgehog qualified as H
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec (Expectation, Spec, describe, it, shouldBe)
import Test.Hspec.Hedgehog (hedgehog)

import Ecluse.Core.Package (Availability (Available, Deprecated))
import Ecluse.Core.Registry.Npm.Wire
import Ecluse.Test.Json (genValue)
import Ecluse.Test.Registry.Npm (VersionSpec (vsExtraPairs), deprecatedForms, versionSpec, versionValue)
import Ecluse.Test.Support (decodeJsonOrFail)

-- | Offline decoding cases pin rule evidence and lenient advisory fields.
spec :: Spec
spec = do
    versionManifestSpec
    deprecatedSpec
    distSpec
    advisoryFieldLeniencySpec
    jsonListSpec
    totalitySpec

versionManifestSpec :: Spec
versionManifestSpec = describe "VersionManifest" $ do
    it "decodes a standalone full manifest (core-js)" $ do
        vm <- decodeFixture @VersionManifest "core-js.manifest.json"
        vmName vm `shouldBe` "core-js"
        vmVersion vm `shouldBe` "3.49.0"

    it "captures the full-form scripts map (no hasInstallScript key)" $ do
        -- The core-js full manifest has scripts.postinstall but NO hasInstallScript.
        -- The projection derives install-script presence from this map.
        vm <- decodeFixture @VersionManifest "core-js.manifest.json"
        vmHasInstallScript vm `shouldBe` Nothing
        Map.keys (vmScripts vm) `shouldBe` ["postinstall"]

deprecatedSpec :: Spec
deprecatedSpec = describe "deprecated" $ do
    it "reads a captured notice as deprecated (request)" $ do
        vm <- decodeFixture @VersionManifest "request.manifest.json"
        vmAvailability vm `shouldBe` Deprecated

    for_ deprecatedForms $ \(form, member, deprecated) ->
        it ("reads " <> form <> " as " <> (if deprecated then "deprecated" else "not deprecated")) $
            vmAvailability <$> fromJSON (versionValue (versionSpec "x" "1.0.0" "https://e.test/x.tgz"){vsExtraPairs = member})
                `shouldBe` Success (if deprecated then Deprecated else Available)

distSpec :: Spec
distSpec = describe "Dist" $ do
    it "captures the integrity triple (tarball, shasum, integrity)" $ do
        vm <- decodeFixture @VersionManifest "core-js.manifest.json"
        let d = vmDist vm
        distTarball d `shouldBe` "https://registry.npmjs.org/core-js/-/core-js-3.49.0.tgz"
        distShasum d `shouldBe` Just "aaaabbbbccccddddeeeeffff0000111122223333"
        distIntegrity d
            `shouldBe` Just "sha512-AAAABBBBCCCCDDDDEEEEFFFF00001111222233334444555566667777888899=="

    it "captures unpackedSize when present" $ do
        vm <- decodeFixture @VersionManifest "core-js.manifest.json"
        distUnpackedSize (vmDist vm) `shouldBe` Just 6789012

    it "tolerates a dist with only the required tarball field" $
        decodesTo @Dist
            "{\"tarball\":\"https://example.test/x.tgz\"}"
            (bareDist "https://example.test/x.tgz")

-- A malformed advisory field must not discard rule-decisive metadata.
-- ProjectSpec holds the same constraint through the full production decoder.
advisoryFieldLeniencySpec :: Spec
advisoryFieldLeniencySpec =
    describe "an undecodable advisory number degrades to Nothing rather than failing the Dist" $ do
        it "maps an out-of-range unpackedSize (1e400) to Nothing" $
            decodesTo @Dist
                "{\"tarball\":\"https://e.test/x.tgz\",\"unpackedSize\":1e400}"
                (bareDist "https://e.test/x.tgz")
        it "maps an Int-overflowing unpackedSize to Nothing" $
            decodesTo @Dist
                "{\"tarball\":\"https://e.test/x.tgz\",\"unpackedSize\":99999999999999999999}"
                (bareDist "https://e.test/x.tgz")
        it "maps a fractional unpackedSize to Nothing" $
            decodesTo @Dist
                "{\"tarball\":\"https://e.test/x.tgz\",\"unpackedSize\":1.5}"
                (bareDist "https://e.test/x.tgz")
        it "maps a wrong-typed unpackedSize (a string) to Nothing" $
            decodesTo @Dist
                "{\"tarball\":\"https://e.test/x.tgz\",\"unpackedSize\":\"big\"}"
                (bareDist "https://e.test/x.tgz")
        it "still reads a well-formed unpackedSize" $
            decodesTo @Dist
                "{\"tarball\":\"https://e.test/x.tgz\",\"unpackedSize\":4096}"
                (bareDist "https://e.test/x.tgz"){distUnpackedSize = Just 4096}

-- List decoding has its own parseJSONList path, distinct from scalar decoding.
jsonListSpec :: Spec
jsonListSpec = describe "decoding JSON arrays of the wire types" $ do
    it "decodes a list of dist objects" $
        decodesTo @[Dist]
            "[{\"tarball\":\"https://x/a.tgz\"},{\"tarball\":\"https://x/b.tgz\",\"shasum\":\"abc\"}]"
            [ Dist "https://x/a.tgz" Nothing Nothing Nothing
            , Dist "https://x/b.tgz" (Just "abc") Nothing Nothing
            ]

    it "decodes a list of version manifests" $ do
        vms <-
            decodeJsonOrFail @[VersionManifest]
                "[{\"name\":\"a\",\"version\":\"1.0.0\",\"dist\":{\"tarball\":\"https://x/a.tgz\"}}\
                \,{\"name\":\"b\",\"version\":\"2.0.0\",\"dist\":{\"tarball\":\"https://x/b.tgz\"}}]"
        map vmName vms `shouldBe` ["a", "b"]
        map vmVersion vms `shouldBe` ["1.0.0", "2.0.0"]

-- Arbitrary upstream JSON must yield a typed result rather than bottom.
-- ProjectSpec holds the corresponding projection properties.
totalitySpec :: Spec
totalitySpec = describe "decoder totality (arbitrary input never bottoms)" $ do
    describe "every wire decoder is total over an arbitrary Value" $ do
        it "Dist" $ hedgehog (valueDecodeIsTotal @Dist)
        it "VersionManifest" $ hedgehog (valueDecodeIsTotal @VersionManifest)

    -- The bytes-level entry ('eitherDecodeStrict') must be total over arbitrary
    -- bytes too: garbage decodes to a typed 'Left', never a crash.
    describe "every bytes-level decode is total over arbitrary bytes" $ do
        it "Dist" $ hedgehog (bytesDecodeIsTotal @Dist)
        it "VersionManifest" $ hedgehog (bytesDecodeIsTotal @VersionManifest)

-- Force the full Show result to detect bottom inside the decoded structure.
valueDecodeIsTotal :: forall a. (FromJSON a, Show a) => PropertyT IO ()
valueDecodeIsTotal = do
    v <- forAll (genValue wireKeys)
    annotateShow v
    _ <- H.eval (resultRendering (fromJSON v :: Result a))
    H.success

-- Arbitrary bytes must yield a typed decode result without a crash.
bytesDecodeIsTotal :: forall a. (FromJSON a, Show a) => PropertyT IO ()
bytesDecodeIsTotal = do
    bytes <- forAll (Gen.bytes (Range.linear 0 64))
    _ <- H.eval (length (show (eitherDecodeStrict bytes :: Either String a) :: String))
    H.success

resultRendering :: (Show a) => Result a -> Int
resultRendering = \case
    Success a -> length (show a :: String)
    Error e -> length e

-- Without recognised keys, generated objects would rarely reach the success arm.
wireKeys :: [Text]
wireKeys =
    [ "name"
    , "version"
    , "modified"
    , "dist"
    , "dist-tags"
    , "versions"
    , "time"
    , "tarball"
    , "shasum"
    , "integrity"
    , "unpackedSize"
    , "scripts"
    , "license"
    , "type"
    , "url"
    , "email"
    , "maintainers"
    , "dependencies"
    , "deprecated"
    , "hasInstallScript"
    ]

-- Cabal runs these tests from the package root.
decodeFixture :: forall a. (FromJSON a) => FilePath -> IO a
decodeFixture name = do
    bytes <- readFileBS ("core/test/unit/fixtures/npm/" <> name)
    case eitherDecodeStrict bytes of
        Right a -> pure a
        Left e -> fail ("failed to decode " <> name <> ": " <> e)

decodesTo :: forall a. (FromJSON a, Eq a, Show a) => LByteString -> a -> Expectation
decodesTo json expected = eitherDecode json `shouldBe` Right expected

-- An invalid advisory field must leave the required tarball usable.
bareDist :: Text -> Dist
bareDist tarball =
    Dist
        { distTarball = tarball
        , distShasum = Nothing
        , distIntegrity = Nothing
        , distUnpackedSize = Nothing
        }
