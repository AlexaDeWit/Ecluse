-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Checks that `/info` rows and the artifacts read from them agree.
module Ecluse.Core.Registry.RubyGems.SourceState (
    validateGemSource,
) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Ecluse.Core.Package
import Ecluse.Core.Package.Entry (validRecordKey)
import Ecluse.Core.Registry.RubyGems.Document
import Ecluse.Core.Registry.RubyGems.Project
import Ecluse.Core.Registry.RubyGems.Wire (decodeInfoRow)
import Ecluse.Core.Server.Path (unFilename)
import Ecluse.Core.Version (renderVersion)

-- | Require each row to agree with its admitted artifact and exact native identity.
validateGemSource :: PackageDetails -> GemDocument -> Either Text ()
validateGemSource details document = do
    unless (gemName document == pkgName details) (Left "RubyGems source names another package")
    let entries = Map.fromList [(grEntryKey row, row) | row <- gemRows document]
        expected = Set.fromList (map artEntryKey (toList (pkgArtifacts details)))
    unless (all validRecordKey (Map.keys entries)) (Left "RubyGems source position is not a physical record")
    unless (Map.keysSet entries == expected && Map.size entries == length (gemRows document) && Set.size expected == length (pkgArtifacts details)) (Left "RubyGems source membership disagrees with its artifacts")
    unless (pkgInstallCode details == CodeExecUnknown && pkgAvailability details == Available) (Left "RubyGems source has inconsistent policy facts")
    for_ (pkgArtifacts details) $ \artifact -> do
        row <- maybeToRight "missing RubyGems source row" (Map.lookup (artEntryKey artifact) entries)
        reparsed <- first show (decodeInfoRow (gemName document) (grEntryKey row) (grSource row))
        unless (reparsed == row) (Left "RubyGems row differs from its source bytes")
        case (grPublishedAt row, pkgPublishedAt details) of
            (Nothing, Just _) -> Left "RubyGems unknown source time became a known admission time"
            (Just published, Just admitted) | published > admitted -> Left "RubyGems source upload is newer than its admitted version"
            _ -> pure ()
        let coordinate = grCoordinate row
        unless (coordinateName coordinate == pkgName details && renderVersion (coordinateVersion coordinate) == renderVersion (pkgVersion details)) (Left "RubyGems source identity disagrees with its admitted version")
        unless (unFilename (coordinateFilename coordinate) == artFilename artifact && artHashes artifact == [grChecksum row] && isNothing (artCoreMetadata artifact) && isNothing (artSize artifact)) (Left "RubyGems artifact disagrees with its native source")
