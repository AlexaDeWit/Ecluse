-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Conservative accounting for selectively decoded releases.
The cache charges backing allocations and repeated structures without deduplicating sharing.
A retained raw version object is charged on the shared wire-to-resident model, without encoding it.
-}
module Ecluse.Core.Server.Cache.VersionWeight (weighVersion, weighEntryKey) where

import Data.Map.Strict qualified as Map
import Data.Text.Short qualified as TS
import Data.Text.Unsafe (lengthWord8)
import Data.Time (UTCTime (..), diffTimeToPicoseconds, toModifiedJulianDay)

import Ecluse.Core.Package
import Ecluse.Core.Package.Entry (EntryKey (..))
import Ecluse.Core.Registry.CachedDocument (CachedDoc, weighCachedDoc)
import Ecluse.Core.Registry.Metadata (VersionDoc (vdDetails, vdRaw), VersionRead (vrUpstreamLatest, vrVersion))
import Ecluse.Core.Server.MemoryModel (expandWireBytes)
import Ecluse.Core.Text (textStorageBytes)
import Ecluse.Core.Version (renderVersion)

-- | Estimate retained release bytes. 'maxBound' marks an uncacheable saturated estimate.
weighVersion :: VersionRead -> Int
weighVersion versionRead =
    fromInteger (min (toInteger (maxBound :: Int)) (versionPart + latestPart))
  where
    versionPart = maybe 1024 pairWeight (vrVersion versionRead)
    latestPart = maybe 0 (textWeight . renderVersion) (vrUpstreamLatest versionRead)

pairWeight :: VersionDoc -> Integer
pairWeight doc = 16 * 1024 + detailsFieldsWeight (vdDetails doc) + maybe 0 rawWeight (vdRaw doc)

-- Charge compact source size on the shared expansion without encoding.
rawWeight :: CachedDoc -> Integer
rawWeight = toInteger . expandWireBytes . fromIntegral . weighCachedDoc

-- Preserve variable release charges independently of the selected-entry shell.
detailsFieldsWeight :: PackageDetails -> Integer
detailsFieldsWeight details =
    nameWeight (pkgName details)
        + textWeight rawVersion
        + 256 * toInteger rawLength
        + maybe 0 timeWeight (pkgPublishedAt details)
        + installWeight (pkgInstallCode details)
        + dependencyWeight (pkgDependencySources details)
        + itemsWeight artifactWeight (pkgArtifacts details)
  where
    -- Parsed tokens and bounded numeric components use this allowance, which also covers RubyGems hyphen expansion and copied parser text.
    rawVersion = renderVersion (pkgVersion details)
    rawLength = lengthWord8 rawVersion

-- Charge all package spellings, including aliases.
nameWeight :: PackageName -> Integer
nameWeight name =
    sum (map (textWeight . TS.toText) [pkgCanonical name, pkgBaseName name])
        + textWeight (renderPackageName name)
        + maybe 0 (textWeight . renderScope) (pkgNamespace name)

-- Decimal digits overestimate Integer payload bytes without depending on its heap layout.
timeWeight :: UTCTime -> Integer
timeWeight (UTCTime day time) =
    textWeight (show (toModifiedJulianDay day)) + textWeight (show (diffTimeToPicoseconds time))

-- Count the complete backing allocation of each text occurrence.
textWeight :: Text -> Integer
textWeight text = 128 + toInteger (textStorageBytes text)

-- Include a list or map element allowance for each occurrence.
itemsWeight :: (Foldable f) => (a -> Integer) -> f a -> Integer
itemsWeight weigh = foldl' (\total value -> total + 256 + weigh value) 0

installWeight :: CodeExecSignal -> Integer
installWeight = \case
    NoCodeOnInstall -> 0
    RunsCodeOnInstall reason -> textWeight reason
    CodeExecUnknown -> 0

dependencyWeight :: DependencySources -> Integer
dependencyWeight = \case
    RegistryDependencies -> 0
    FetchesOutsideRegistry reason -> textWeight reason
    DependencySourcesUnknown -> 0

-- Charge coordinates, source strings, digests and companion declarations.
artifactWeight :: Artifact -> Integer
artifactWeight artifact =
    weighEntryKey (artEntryKey artifact)
        + textWeight (artFilename artifact)
        + textWeight (artUrl artifact)
        + itemsWeight (textWeight . hashValue) (artHashes artifact)
        + maybe 0 metadataWeight (artCoreMetadata artifact)

metadataWeight :: CoreMetadata -> Integer
metadataWeight (MetadataAvailable _) = 64
metadataWeight (MetadataDigests digests) = 64 + itemsWeight (\(name, value) -> textWeight name + textWeight value) (Map.toList digests)

-- | Charge an entry coordinate, including any retained text backing allocation.
weighEntryKey :: EntryKey -> Integer
weighEntryKey = \case
    ArrayEntry _ -> 64
    RecordEntry _ -> 64
    ObjectEntry key -> 64 + textWeight key
    SingletonEntry -> 16
