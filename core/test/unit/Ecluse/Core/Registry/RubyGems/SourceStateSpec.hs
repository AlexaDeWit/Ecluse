-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}

-- | Native source records survive restart without borrowing target publication facts.
module Ecluse.Core.Registry.RubyGems.SourceStateSpec (spec) where

import Test.Hspec

import Ecluse.Core.Ecosystem (Ecosystem (RubyGems))
import Ecluse.Core.Package
import Ecluse.Core.Registry.CachedDocument (rubyGemsCached)
import Ecluse.Core.Registry.Metadata (VersionDoc (..))
import Ecluse.Core.Registry.MirrorUpload
import Ecluse.Core.Registry.RubyGems.Document
import Ecluse.Core.Registry.RubyGems.Mirror (pattern RubyGemsMirrorRead)
import Ecluse.Core.Registry.RubyGems.Project
import Ecluse.Core.Registry.RubyGems.SourceState
import Ecluse.Core.Registry.WireSupport (newestUpload)
import Ecluse.Core.Server.Path (unFilename)
import Ecluse.Core.Version (Version, mkVersion)
import Ecluse.Test.Registry.RubyGems.Fixtures (loadFixtureInfo)
import Ecluse.Test.Support (expectRight)

spec :: Spec
spec = describe "RubyGems paired source" $ do
    it "rejects native row changes, missing platforms and inconsistent artifact digests" $ do
        (document, details, _) <- fixture
        row :| remaining <- maybe (fail "missing source rows") pure (nonEmpty (gemRows document))
        let artifact :| artifacts = pkgArtifacts details
        validateGemSource details document{gemRows = remaining} `shouldSatisfy` isLeft
        validateGemSource details document{gemRows = row{grRequiredRuby = ">= 99" :| []} : remaining} `shouldSatisfy` isLeft
        validateGemSource details{pkgArtifacts = artifact{artHashes = []} :| artifacts} document `shouldSatisfy` isLeft

nativeVersion :: Version
nativeVersion = mkVersion RubyGems "1.0.0"

fixture :: IO (GemDocument, PackageDetails, MirrorInventory)
fixture = do
    (name, rows) <- loadFixtureInfo "ecluse-fixture-platform"
    members <- maybe (fail "fixture has no native rows") pure (nonEmpty rows)
    let artifacts = fmap (\row -> let filename = unFilename (coordinateFilename (grCoordinate row)) in Artifact (grEntryKey row) filename ("https://public.test/gems/" <> filename) [grChecksum row] Nothing Nothing) members
        firstRow :| otherRows = members
        published = foldl' (\instant row -> newestUpload instant (grPublishedAt row)) (grPublishedAt firstRow) otherRows
        document = GemDocument name "---\n" rows
        details = PackageDetails name nativeVersion published CodeExecUnknown DependencySourcesUnknown Available artifacts
        doc = VersionDoc details (Just (fst rubyGemsCached document))
    inventory <- expectRight (checkedMirrorInventory name nativeVersion doc (RubyGemsMirrorRead document))
    pure (document, details, inventory)
