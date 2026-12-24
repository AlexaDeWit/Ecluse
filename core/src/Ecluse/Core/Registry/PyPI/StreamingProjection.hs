-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Join supported PyPI fields while preserving source positions and existing read limits.
module Ecluse.Core.Registry.PyPI.StreamingProjection (
    PyPIProjection,
    emptyProjection,
    collectField,
    keepsFile,
    claimsEnvelope,
    retainedEntries,
    statesNoRelease,
    finishProjection,
    packedFileStep,
    finishPackedProjection,
) where

import Control.Monad.ST (ST)
import Data.Aeson (Value)
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)

import Ecluse.Core.Package (InvalidEntry, InvalidEntryKind (InvalidVersionListing), PackageInfo, PackageName, mkInvalidEntry)
import Ecluse.Core.Package.Entry (EntryKey (ArrayEntry))
import Ecluse.Core.Registry.Json.Packed (DocTable, Packed)
import Ecluse.Core.Registry.Json.Writer (Writer, decodeWhole, discard, sealValue)
import Ecluse.Core.Registry.Metadata (MetadataError (MetadataUndecodable))
import Ecluse.Core.Registry.Metadata.EntryFloor (RetainedEntries (RetainedEntries))
import Ecluse.Core.Registry.Metadata.Projection (validateNameAgreement)
import Ecluse.Core.Registry.PyPI.Document (PackedSimple, SimpleDocument, packedSimple, simpleDocument, urlHole)
import Ecluse.Core.Registry.PyPI.FileWriter (FileValue (..))
import Ecluse.Core.Registry.PyPI.Project (FilenameMemo, ProjectedFile, filenameMemo, projectFile, projectName, projectSimpleIndex, projectedEntryKey, readCoordinate)
import Ecluse.Core.Registry.PyPI.Streaming (PyPIField (..))
import Ecluse.Core.Registry.PyPI.Wire (IndexFile (ifEntryKey, ifFilename, ifUrl), checkApiVersion, decodeIndexFiles)
import Ecluse.Core.Registry.ServedDocument (artifactUrlPacked)

-- | Pending files wait for the reported name so member order cannot change the package identity.
data PyPIProjection = PyPIProjection
    { projectedEnvelope :: KeyMap.KeyMap Value
    , projectedFiles :: [(ProjectedFile, FilePayload)]
    , projectedMemo :: FilenameMemo
    , projectedFileDrops :: [InvalidEntry]
    , projectedVersionDrops :: [InvalidEntry]
    , projectedReleases :: Int
    , projectedOthers :: Int
    , projectedOtherRelease :: Bool
    , projectedUnreadable :: Bool
    , projectedShape :: Bool
    , projectedFilesSeen :: Bool
    , projectedFilesActive :: Bool
    , projectedVersionsSeen :: Bool
    , projectedVersionsActive :: Bool
    }

data FilePayload = TreeFile Value | PackedFile Packed

-- | Start one project's source without retaining any input chunks.
emptyProjection :: PackageName -> PyPIProjection
emptyProjection name = PyPIProjection mempty [] (filenameMemo name) [] [] 0 0 False False True False False False False

-- | Whether a file read now would be retained: files in the first files array.
keepsFile :: PyPIProjection -> Bool
keepsFile = projectedFilesActive

-- | Whether the envelope holds an earlier occurrence of the key, so the walk drops a repeat as it reads it.
claimsEnvelope :: PyPIProjection -> Text -> Bool
claimsEnvelope acc key = KeyMap.member (Key.fromText key) (projectedEnvelope acc)

-- | The files and file drops, and the version drops and envelope array items, the projection holds.
retainedEntries :: PyPIProjection -> RetainedEntries
retainedEntries acc = RetainedEntries (projectedReleases acc) (projectedOthers acc)

{- | Take one field. No file count bounds the listing read: its bytes and the per-entry floor bound
the files it holds.
-}
collectField :: PyPIProjection -> PyPIField -> PyPIProjection
collectField acc = \case
    IgnoredField -> acc
    EnvelopeField key value
        | KeyMap.member (Key.fromText key) (projectedEnvelope acc) -> acc
        | otherwise -> acc{projectedEnvelope = KeyMap.insert (Key.fromText key) value (projectedEnvelope acc)}
    -- The walk reports items only for an envelope key no earlier occurrence has claimed.
    EnvelopeItem _ -> acc{projectedOthers = projectedOthers acc + 1}
    FilesShape valid -> acc{projectedFilesSeen = True, projectedFilesActive = not (projectedFilesSeen acc), projectedShape = projectedShape acc && (projectedFilesSeen acc || valid)}
    VersionsShape valid -> acc{projectedVersionsSeen = True, projectedVersionsActive = not (projectedVersionsSeen acc), projectedShape = projectedShape acc && (projectedVersionsSeen acc || valid)}
    InvalidVersionField position value
        | projectedVersionsActive acc ->
            acc{projectedVersionDrops = mkInvalidEntry InvalidVersionListing (show position) value "expected a version string" : projectedVersionDrops acc, projectedOthers = projectedOthers acc + 1}
        | otherwise -> acc
    FileField position raw
        | projectedFilesActive acc -> maybe otherRelease (\value -> retainFile position value acc) raw
        | otherwise -> acc
      where
        otherRelease = if projectedOtherRelease acc then acc else acc{projectedOtherRelease = True}
    UnreadableFile _
        | projectedFilesActive acc, not (projectedUnreadable acc) -> acc{projectedUnreadable = True}
        | otherwise -> acc

{- | Whether a selected read found files and no release stated by any of their names. A selected read keeps no such
file, so the projection alone cannot tell that index from one without the release.
-}
statesNoRelease :: PyPIProjection -> Bool
statesNoRelease acc = projectedUnreadable acc && not (projectedOtherRelease acc) && null (projectedFiles acc) && null (projectedFileDrops acc)

-- The served file, or its invalid-entry diagnostic, under its source position.
retainFile :: Int -> Value -> PyPIProjection -> PyPIProjection
retainFile position value current = foldl' (retainFileFact (TreeFile value)) withDrops files
  where
    (files, drops) = decodeIndexFiles [(position, value)]
    withDrops = current{projectedFileDrops = reverse drops <> projectedFileDrops current, projectedReleases = projectedReleases current + length drops}

retainFileFact :: FilePayload -> PyPIProjection -> IndexFile -> PyPIProjection
retainFileFact served current file =
    let (coordinate, memo) = readCoordinate (projectedMemo current) (ifFilename file)
        !projected = projectFile file coordinate
     in current{projectedFiles = (projected, served) : projectedFiles current, projectedMemo = memo, projectedReleases = projectedReleases current + 1}

-- | Pack a file the listing keeps. Decode a whole file only for its invalid-entry diagnostic.
packedFileStep :: Writer st -> PyPIProjection -> Int -> FileValue -> (PyPIProjection -> ST st r) -> ST st r
packedFileStep writer acc position value next
    | not (projectedFilesActive acc) = discard writer >> next acc
    | otherwise = do
        packed <- sealValue writer urlHole
        case value of
            FileValue (Just file) -> do
                let !indexed = file{ifEntryKey = ArrayEntry position}
                    !served = artifactUrlPacked (Just (ifUrl file)) packed
                next $! retainFileFact (PackedFile served) acc indexed
            _ -> do
                diagnostic <- decodeWhole writer packed
                next $! retainFile position diagnostic acc

-- | Check protocol, name and shape, then project the source's retained files.
finishProjection :: PackageName -> PyPIProjection -> Either MetadataError (PackageInfo, SimpleDocument)
finishProjection requested acc = do
    info <- finishPackage requested acc
    pure (info, simpleDocument (projectedEnvelope acc) (servedFiles (projectedFiles acc)))

-- | Bind the reported name after reading, and retain serving files against the sealed table.
finishPackedProjection :: PackageName -> DocTable -> PyPIProjection -> Either MetadataError (PackageInfo, PackedSimple)
finishPackedProjection requested table acc = do
    info <- finishPackage requested acc
    pure (info, packedSimple (projectedEnvelope acc) table (foldl' serve [] (projectedFiles acc)))
  where
    serve served (file, PackedFile payload) = let !key = projectedEntryKey file in (key, payload) : served
    serve served _ = served

finishPackage :: PackageName -> PyPIProjection -> Either MetadataError PackageInfo
finishPackage requested acc = do
    first (const MetadataUndecodable) (parseEither checkApiVersion (projectedEnvelope acc))
    reported <- validateNameAgreement projectName requested (KeyMap.lookup "name" (projectedEnvelope acc))
    unless (projectedShape acc) (Left MetadataUndecodable)
    let invalid = reverse (projectedFileDrops acc) <> reverse (projectedVersionDrops acc)
    pure (projectSimpleIndex reported invalid (map fst (projectedFiles acc)))

-- Restore source order with every key evaluated, so the served list holds no decoded file.
servedFiles :: [(ProjectedFile, FilePayload)] -> [(EntryKey, Value)]
servedFiles = foldl' serve []
  where
    serve served (file, TreeFile value) = let !key = projectedEntryKey file in (key, value) : served
    serve served _ = served
