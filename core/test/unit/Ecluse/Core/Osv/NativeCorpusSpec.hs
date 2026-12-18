-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | The committed crates.io and RubyGems corpus compiles to each ecosystem's own rows and opens as a served artifact.
module Ecluse.Core.Osv.NativeCorpusSpec (spec) where

import Test.Hspec
import UnliftIO.Exception (finally)

import Ecluse.Core.Cve (AdvisoryRange (..), CveDb (..), CveLookup (..), affecting, fixedAt, packageAdvisories)
import Ecluse.Core.Ecosystem (Ecosystem (Cargo, RubyGems))
import Ecluse.Core.Osv.Schema (EpssRequirement (EpssOptional))
import Ecluse.Core.Osv.Types (UpperBound (FixedBefore))
import Ecluse.Core.Version (mkVersion)
import Ecluse.Test.Osv (nativeCorpusZip)
import Ecluse.Test.OsvDb (openCveDb, withOsvZipDb)

spec :: Spec
spec = describe "crates.io and RubyGems advisory corpus" $ do
    it "compiles crates.io rows under normalised crate names and drops the other ecosystems" $
        withNativeLookup Cargo $ \lookup' -> do
            covered <- cveCoveredNames lookup'
            sort covered `shouldBe` ["acme_tools", "shared-name"]
            cveAdvisoriesFor lookup' "acme_tools" `shouldReturn` [AdvisoryRange "GHSA-native-cargo-0001" (Just 8.9) Nothing (FixedBefore "1.2.0") Nothing]
            cveAdvisoriesFor lookup' "shared-name" `shouldReturn` [AdvisoryRange "GHSA-native-shared-0001" (Just 3.9) Nothing (FixedBefore "3.0.0") Nothing]
            cveAdvisoriesFor lookup' "acme-gem" `shouldReturn` []

    it "compiles RubyGems rows with canonical bounds and drops the other ecosystems" $
        withNativeLookup RubyGems $ \lookup' -> do
            covered <- cveCoveredNames lookup'
            sort covered `shouldBe` ["acme-gem", "shared-name"]
            cveAdvisoriesFor lookup' "acme-gem" `shouldReturn` [AdvisoryRange "GHSA-native-gem-0001" (Just 6.9) (Just "2") (FixedBefore "2.5.1") Nothing]
            cveAdvisoriesFor lookup' "shared-name" `shouldReturn` [AdvisoryRange "GHSA-native-shared-0001" (Just 3.9) Nothing (FixedBefore "4") Nothing]
            cveAdvisoriesFor lookup' "acme_tools" `shouldReturn` []

    it "matches each ecosystem's versions against its own fix" $ do
        withNativeLookup Cargo $ \lookup' -> do
            advisories <- packageAdvisories Cargo <$> cveAdvisoriesFor lookup' "shared-name"
            affecting advisories (mkVersion Cargo "2.9.9") `shouldSatisfy` (not . null)
            affecting advisories (mkVersion Cargo "3.0.0") `shouldBe` []
            map arCveId (fixedAt advisories (mkVersion Cargo "3.0.0")) `shouldBe` ["GHSA-native-shared-0001"]
        withNativeLookup RubyGems $ \lookup' -> do
            advisories <- packageAdvisories RubyGems <$> cveAdvisoriesFor lookup' "shared-name"
            affecting advisories (mkVersion RubyGems "3.9") `shouldSatisfy` (not . null)
            affecting advisories (mkVersion RubyGems "4.0") `shouldBe` []
            map arCveId (fixedAt advisories (mkVersion RubyGems "4.0.0")) `shouldBe` ["GHSA-native-shared-0001"]

withNativeLookup :: Ecosystem -> (CveLookup -> IO ()) -> IO ()
withNativeLookup eco use = do
    archive <- nativeCorpusZip
    withOsvZipDb eco archive $
        openCveDb eco EpssOptional >=> \case
            Left rejection -> expectationFailure ("native corpus artifact rejected: " <> show rejection)
            Right db -> use (cveDbLookup db) `finally` cveDbClose db
