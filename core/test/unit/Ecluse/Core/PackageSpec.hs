-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Core.PackageSpec (spec) where

import Data.Aeson (Value (Null))
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (..), fromGregorian)
import Hedgehog (forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog)

import Ecluse.Core.Ecosystem (Ecosystem (..))
import Ecluse.Core.Package
import Ecluse.Core.Version (mkVersion)
import Ecluse.Test.Package (sampleDetails)

spec :: Spec
spec = do
    describe "Scope" $ do
        it "mkScope strips a leading '@'" $
            unScope (mkScope "@myorg") `shouldBe` "myorg"
        it "mkScope leaves an unprefixed scope unchanged" $
            unScope (mkScope "myorg") `shouldBe` "myorg"
        it "renderScope adds the leading '@'" $
            renderScope (mkScope "@myorg") `shouldBe` "@myorg"
        it "normalises scopes regardless of a leading '@'" $
            hedgehog $ do
                s <- forAll (Gen.text (Range.linear 1 16) Gen.alphaNum)
                mkScope ("@" <> s) === mkScope s

    describe "mkPackageName" $ do
        it "renders a scoped npm package as @scope/name" $
            renderPackageName (mkPackageName Npm (Just (mkScope "myorg")) "thing")
                `shouldBe` "@myorg/thing"
        it "renders an unscoped package as just the name" $
            renderPackageName (mkPackageName Npm Nothing "thing") `shouldBe` "thing"
        it "keeps npm canonical names verbatim (case-sensitive)" $
            pkgCanonical (mkPackageName Npm Nothing "Thing") `shouldBe` "Thing"
        it "normalises PyPI names per PEP 503" $
            pkgCanonical (mkPackageName PyPI Nothing "Flask_Thing.X")
                `shouldBe` "flask-thing-x"

    describe "Cargo package identity" $ do
        it "folds ASCII case while retaining native published spelling" $ do
            let published = mkPackageName Cargo Nothing "Acme_Tools"
            published `shouldBe` mkPackageName Cargo Nothing "acme_tools"
            renderPackageName published `shouldBe` "Acme_Tools"
            pkgCanonical published `shouldBe` "acme_tools"
        it "keeps hyphen and underscore lookup names distinct" $
            mkPackageName Cargo Nothing "acme-tools" `shouldNotBe` mkPackageName Cargo Nothing "acme_tools"

    describe "droppedEveryEntry" $ do
        let emptied kinds =
                PackageInfo
                    { infoName = mkPackageName PyPI Nothing "demo"
                    , infoVersions = Map.empty
                    , infoDistTags = Map.empty
                    , infoInvalidEntries = [mkInvalidEntry kind "1.0" Null "malformed" | kind <- kinds]
                    }
        for_ [(InvalidVersionManifest, True), (InvalidIndexFile, True), (UnsupportedArtifact, True), (InvalidDistTag, False), (InvalidPublishTime, False), (InvalidVersionListing, False)] $ \(kind, dropped) ->
            it (toString ("reads a document emptied by its " <> renderInvalidEntryKind kind <> " entries as " <> if dropped then "a failed read" else "holding no version")) $
                droppedEveryEntry (emptied [kind]) `shouldBe` dropped
        it "keeps a document that still lists a version" $
            droppedEveryEntry (emptied [InvalidIndexFile]){infoVersions = Map.singleton "2.0" (sampleDetails (mkPackageName PyPI Nothing "demo") (mkVersion PyPI "2.0"))} `shouldBe` False
        it "keeps a document that listed nothing" $
            droppedEveryEntry (emptied []) `shouldBe` False

    describe "isAsciiNameComponent" $ do
        it "accepts an ordinary ASCII component" $
            isAsciiNameComponent "left-pad" `shouldBe` True
        it "refuses a codepoint above U+007F, whatever its Unicode class" $
            -- A Hangul filler (Lo), a blank braille cell (So), and a variation selector (Mn).
            -- None is a format character, so a deny-list on that class admits all three.
            for_ ["left-\x3164\&pad", "left-\x2800\&pad", "left-pad\xFE0F"] $ \component ->
                isAsciiNameComponent component `shouldBe` False
        it "refuses an ASCII control character, at the low end and at DEL" $
            for_ ["left\x01\&pad", "left-pad\x7F"] $ \component ->
                isAsciiNameComponent component `shouldBe` False
        it "says nothing about an empty component, which each grammar refuses on its own" $
            isAsciiNameComponent "" `shouldBe` True

    describe "unscopedName / pkgBaseName" $ do
        it "drops the @scope/ prefix of a scoped name" $
            unscopedName (mkPackageName Npm (Just (mkScope "babel")) "code-frame")
                `shouldBe` "code-frame"
        it "is the whole name for an unscoped package" $
            unscopedName (mkPackageName Npm Nothing "left-pad") `shouldBe` "left-pad"
        it "reads the stored base field (no display-slicing round-trip)" $
            pkgBaseName (mkPackageName Npm (Just (mkScope "babel")) "code-frame")
                `shouldBe` "code-frame"
        it "does not enter identity: two names differing only in base are equal" $ do
            -- Identity is (ecosystem, namespace, canonical). PEP 503 folds both spellings to one
            -- canonical key, so this pair differs in the base name alone.
            let published = mkPackageName PyPI Nothing "Flask_Thing"
                normalised = mkPackageName PyPI Nothing "flask-thing"
            unscopedName published `shouldNotBe` unscopedName normalised
            published `shouldBe` normalised

    describe "PackageInfo" $ do
        let name = mkPackageName Npm Nothing "thing"
            version = mkVersion Npm "1.0.0"
            publishedAt = UTCTime (fromGregorian 2026 6 21) 0
            versionDetails = (sampleDetails name version){pkgPublishedAt = Just publishedAt}
            info =
                PackageInfo
                    { infoName = name
                    , infoVersions = Map.singleton "1.0.0" versionDetails
                    , infoDistTags = Map.singleton "latest" version
                    , infoInvalidEntries = []
                    }
        it "round-trips the package identity through infoName" $
            infoName info `shouldBe` name
        it "retrieves a version's details by its raw version-string key" $
            -- The version put in under "1.0.0" is the one that comes back out. It
            -- still carries its own parsed 'Version': the map key is just Text.
            (pkgVersion <$> Map.lookup "1.0.0" (infoVersions info)) `shouldBe` Just version
        it "resolves a dist-tag to the version it points at" $
            Map.lookup "latest" (infoDistTags info) `shouldBe` Just version
        it "carries the per-version publish time on the version snapshot" $
            -- The publish time sits on the version's own 'PackageDetails', not a sibling
            -- map. Serialisation rebuilds the npm wire @time@ object from it.
            (pkgPublishedAt <$> Map.lookup "1.0.0" (infoVersions info)) `shouldBe` Just (Just publishedAt)
        it "is equal exactly when every field agrees" $ do
            -- Equality is structural over every field of 'PackageInfo'.
            info `shouldBe` info{infoDistTags = Map.singleton "latest" version}
            info `shouldNotBe` info{infoDistTags = Map.singleton "latest" (mkVersion Npm "2.0.0")}
