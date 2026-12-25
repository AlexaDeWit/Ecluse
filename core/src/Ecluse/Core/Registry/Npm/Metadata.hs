-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
-- The reads specialise here. Full laziness would float each member's rarely taken continuation out
-- of the element's continuation, and every member of a read would allocate it.
{-# OPTIONS_GHC -fno-full-laziness #-}

{- | npm's part of a metadata read, which "Ecluse.Core.Registry.Metadata.Fetch" drives.
Both reads fetch the full packument because publish-age rules need its @time@ map.
Selective reads materialise only the requested version and timestamp. A version read pairs the
typed projection with the selected version object, which the mirror write republishes.
-}
module Ecluse.Core.Registry.Npm.Metadata (
    -- * What the read driver runs
    npmReadWith,
    prepareNpmRead,

    -- * The memory budget
    npmChargeFactors,

    -- * Walking a packument
    npmPackumentWalk,
    NpmFullRead,
    npmFullWalk,
    npmFullTable,

    -- * Pure projection
    projectNpmStream,
    projectNpmPacked,
    selectNpmRead,
    selectNpmVersionDoc,
) where

import Control.Monad.ST (ST, stToIO)
import Data.Aeson (Value (Object))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.JsonStream.Lexer (Cursor)
import Data.Map.Strict qualified as Map
import Data.Primitive.PrimVar (PrimVar)

import Ecluse.Core.Package (PackageInfo (..), PackageName, renderPackageName)
import Ecluse.Core.Package.Filter (enforceArtifactLocations, enforceArtifactLocationsOf)
import Ecluse.Core.Registry.CachedDocument (CachedDoc, npmCached, npmPacked)
import Ecluse.Core.Registry.Json.Intern (InternTable, Interned (..), decodedName, internName, tableTexts)
import Ecluse.Core.Registry.Json.Packed (docTable)
import Ecluse.Core.Registry.Json.Shape (Trees (..))
import Ecluse.Core.Registry.Json.Walk (Step, Steps, Walked (..), pureStep, readJsonWalk)
import Ecluse.Core.Registry.JsonStream (StreamResult (..))
import Ecluse.Core.Registry.Metadata (MetadataError, VersionDoc (..), VersionRead (..))
import Ecluse.Core.Registry.Metadata.EntryFloor (ReleaseCheck, countingEntries, readFlooredWalk, releaseCheck)
import Ecluse.Core.Registry.Metadata.Fetch.Preparation (PrepareRead (PrepareRead))
import Ecluse.Core.Registry.Metadata.Fetch.Types (DocumentWalk, EcosystemRead (..))
import Ecluse.Core.Registry.Metadata.Projection (streamError)
import Ecluse.Core.Registry.Npm.Document (PackedPackument)
import Ecluse.Core.Registry.Npm.Reader (PackumentRead (..), npmWalk, releaseUniqueFields)
import Ecluse.Core.Registry.Npm.Request (MetadataForm (Full), metadataRequestUnder, npmArtifactHosts, packageUrl)
import Ecluse.Core.Registry.Npm.StreamingProjection (PackedRead, TreeRead, emptyPackedRead, emptyTreeRead, finishPacked, finishTree, keepsPackedRelease, keepsTreeRelease, keptEntries, packedStep, retainedEntries, treeStep)
import Ecluse.Core.Registry.Npm.VersionWriter (VersionWriter, newVersionWriter)
import Ecluse.Core.Registry.Origin (OriginClient (ocChargeFullReadWorkspace))
import Ecluse.Core.Registry.ServedDocument (objectField)
import Ecluse.Core.Security (AllowedHostPorts, Limits, ecosystemArtifactAuthorities, maxNestingDepth)
import Ecluse.Core.Server.Admission.Types (ChargeFactors (..))
import Ecluse.Core.Version (Version, renderVersion)

-- | Bind the selected origin's full-read workspace, which pays the per-entry floor. With none bound, the full read counts versions.
prepareNpmRead :: PrepareRead
prepareNpmRead = PrepareRead (pure . Right . npmReadWith . ocChargeFullReadWorkspace)

-- | What the read driver needs to read a packument, with the full read's absolute workspace payer.
npmReadWith :: Maybe (Int -> IO ()) -> EcosystemRead
npmReadWith pay =
    EcosystemRead
        { erRequest = \base token -> metadataRequestUnder base token Full
        , erUniqueFields = releaseUniqueFields
        , erWalkFull = readNpmFull pay
        , erFinishFull = finishNpmFull
        , erRetainedEntries = \(Walked _ acc) -> keptEntries acc
        , erWalkSelected = \limits name version -> readNpmPackument limits name (OneRelease (renderVersion version))
        , erFinishSelected = finishNpmVersion
        }

-- | Per-byte charges from the corpus read, retained-entry and output measurements in @docs/testing.md@.
npmChargeFactors :: ChargeFactors
npmChargeFactors = ChargeFactors{cfFullReadPermille = 1100, cfKeptPermille = 900, cfOutputPermille = 2000}

readNpmPackument :: Limits -> PackageName -> PackumentRead -> DocumentWalk (Walked TreeRead)
readNpmPackument limits name mode bound table = readJsonWalk bound (npmPackumentWalk limits name mode table)

-- | The production packument walk into aeson's tree over a caller's intern table.
npmPackumentWalk :: Limits -> PackageName -> PackumentRead -> InternTable -> Cursor -> Step (Walked TreeRead)
npmPackumentWalk limits name mode table = npmWalk Trees (maxNestingDepth limits) mode (pureStep (\acc field -> Right $! treeStep name acc field)) keepsTreeRelease table emptyTreeRead

-- | What a full read finishes with: the read's table, and its typed facts and packed releases.
type NpmFullRead = Walked PackedRead

readNpmFull :: Maybe (Int -> IO ()) -> Limits -> PackageName -> Text -> DocumentWalk NpmFullRead
readNpmFull pay limits name base bound table0 readChunk = do
    (table, writer) <- stToIO (npmFullTable base name table0)
    readFlooredWalk (fromMaybe (const pass) pay) (cfFullReadPermille npmChargeFactors) bound (\owed -> npmFullWalk (releaseCheck limits pay) owed writer limits name table) readChunk

-- | Seed the source author pointer and observe policy facts beside the packed writer.
npmFullTable :: Text -> PackageName -> InternTable -> ST st (InternTable, VersionWriter st)
npmFullTable base name table0 = (seeded,) <$> newVersionWriter (Just (authorKey, pointer))
  where
    Interned authorKey withKey = internName (decodedName "author") table0
    Interned pointer seeded = internName (decodedName (authorPointer base name)) withKey

{- | Pack retained releases and collect direct typed facts over the caller's table, publishing the
floors its retained entries owe and checking its retained versions after each step.
-}
npmFullWalk :: ReleaseCheck -> PrimVar st Int -> VersionWriter st -> Limits -> PackageName -> InternTable -> Cursor -> ST st (Steps (ST st) NpmFullRead)
npmFullWalk check owed writer limits name table = npmWalk writer (maxNestingDepth limits) WholePackument step keepsPackedRelease table emptyPackedRead
  where
    step acc field next = packedStep writer name acc field (countingEntries check owed retainedEntries next . Right)
{-# INLINE npmFullWalk #-}

finishNpmFull :: Limits -> PackageName -> Text -> StreamResult NpmFullRead -> Either MetadataError (PackageInfo, CachedDoc)
finishNpmFull limits name base streamed =
    bimap (enforceArtifactLocations npmArtifactAuthorities base) (fst npmPacked) <$> projectNpmPacked limits name base streamed

-- | Finish a full read over its sealed table, keeping its typed error classification.
projectNpmPacked :: Limits -> PackageName -> Text -> StreamResult NpmFullRead -> Either MetadataError (PackageInfo, PackedPackument)
projectNpmPacked limits name base streamed = do
    Walked table acc <- first (streamError limits) (streamValue streamed)
    finishPacked name (authorPointer base name) (docTable (tableTexts table)) acc

finishNpmVersion :: Limits -> PackageName -> Text -> Version -> StreamResult (Walked TreeRead) -> Either MetadataError VersionRead
finishNpmVersion limits name base version streamed = do
    projected <- projectNpmStream limits name base streamed
    let selected = selectNpmRead version (streamBytes streamed) projected
    pure selected{vrVersion = vrVersion selected >>= locationCheckedDoc base}

-- | Finish a streamed source, keeping its typed error classification.
projectNpmStream :: Limits -> PackageName -> Text -> StreamResult (Walked TreeRead) -> Either MetadataError (PackageInfo, Value)
projectNpmStream limits name base streamed = do
    Walked _ acc <- first (streamError limits) (streamValue streamed)
    finishTree name (authorPointer base name) acc

-- | Pair one release with its compact source object and the same document's latest tag.
selectNpmRead :: Version -> Int -> (PackageInfo, Value) -> VersionRead
selectNpmRead version bodyBytes (info, raw) =
    VersionRead
        { vrVersion = do
            details <- Map.lookup (renderVersion version) (infoVersions info)
            selected <- selectNpmVersionDoc version (fst npmCached raw)
            pure VersionDoc{vdDetails = details, vdRaw = Just selected}
        , vrBodyBytes = bodyBytes
        , vrUpstreamLatest = Map.lookup "latest" (infoDistTags info)
        , vrUnusable = False
        }

authorPointer :: Text -> PackageName -> Text
authorPointer base name = "See " <> fromRight (base <> "/" <> renderPackageName name) (packageUrl base name)

locationCheckedDoc :: Text -> VersionDoc -> Maybe VersionDoc
locationCheckedDoc upstreamBaseUrl doc =
    (\details -> doc{vdDetails = details})
        <$> enforceArtifactLocationsOf npmArtifactAuthorities upstreamBaseUrl (vdDetails doc)

npmArtifactAuthorities :: AllowedHostPorts
npmArtifactAuthorities = ecosystemArtifactAuthorities npmArtifactHosts

-- | Select the object paired with a warm full projection under the same rendered version key.
selectNpmVersionDoc :: Version -> CachedDoc -> Maybe CachedDoc
selectNpmVersionDoc version doc = do
    Object packument <- snd npmCached doc
    versions <- objectField "versions" packument
    fst npmCached <$> KeyMap.lookup (Key.fromText (renderVersion version)) versions
