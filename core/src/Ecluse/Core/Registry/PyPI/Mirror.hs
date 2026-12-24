-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | The simple-page entries of one PyPI version, bound to its admitted files.
module Ecluse.Core.Registry.PyPI.Mirror (
    pattern PyPIMirrorRead,
    pypiReadFormat,
) where

import Data.Aeson (FromJSON (parseJSON), Value (String))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseEither)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Ecluse.Core.Ecosystem (Ecosystem (PyPI))
import Ecluse.Core.Package (Artifact (..), PackageDetails (pkgArtifacts, pkgName, pkgVersion), PackageInfo (infoVersions))
import Ecluse.Core.Package.Entry (EntryKey)
import Ecluse.Core.Registry (PublishFault (PublishSourceUnavailable))
import Ecluse.Core.Registry.CachedDocument (pypiSimpleCached)
import Ecluse.Core.Registry.MirrorUpload (MirrorReadData, MirrorReadFormat (..), expectedIdentityMatches, mirrorReadAs, mirrorReadData)
import Ecluse.Core.Registry.MirrorUpload.Internal (expectedMirrorFile)
import Ecluse.Core.Registry.PyPI.Document (SimpleDocument, restrictSimpleFiles, simpleEnvelope, simpleFiles)
import Ecluse.Core.Registry.PyPI.Project (fileCoordinate, projectFile, projectName, projectSimpleIndex)
import Ecluse.Core.Registry.PyPI.Wire (IndexFile (ifEntryKey, ifFilename))
import Ecluse.Core.Registry.ServedDocument (uniqueEntries)
import Ecluse.Core.Version (renderVersion)

-- | A PyPI version's simple-page files and the project envelope they came with.
pattern PyPIMirrorRead :: SimpleDocument -> MirrorReadData
pattern PyPIMirrorRead document <- (mirrorReadAs pypiReadFormat -> Just document)
    where
        PyPIMirrorRead document = mirrorReadData pypiReadFormat document

{- | Files keep their array coordinates. Validation requires the complete admitted entry set, each file's projection
onto the admitted artifact, and an envelope that names the same project when it names one.
-}
pypiReadFormat :: MirrorReadFormat SimpleDocument
pypiReadFormat =
    MirrorReadFormat
        { mrfEcosystem = PyPI
        , mrfPaired = snd pypiSimpleCached
        , mrfRestrict = restrictSimpleFiles
        , mrfValidate = validateSimpleSource
        }

validateSimpleSource :: PackageDetails -> SimpleDocument -> Either PublishFault ()
validateSimpleSource details document = do
    let entries = uniqueEntries (simpleFiles document)
        expectedKeys = Set.fromList (map artEntryKey (toList (pkgArtifacts details)))
    unless (Map.keysSet entries == expectedKeys && Map.size entries == length (simpleFiles document) && Set.size expectedKeys == length (pkgArtifacts details)) $
        refused "the source coordinates do not match the complete admitted entry set"
    case KeyMap.lookup "name" (simpleEnvelope document) of
        Nothing -> Right ()
        Just (String name) | projectName name == Right (pkgName details) -> Right ()
        _ -> refused "the source envelope belongs to another package"
    traverse_ (validateSimpleEntry details entries) (pkgArtifacts details)

validateSimpleEntry :: PackageDetails -> Map EntryKey Value -> Artifact -> Either PublishFault ()
validateSimpleEntry details entries artifact = do
    raw <- maybeToRight (PublishSourceUnavailable "a source coordinate is missing or ambiguous") (Map.lookup (artEntryKey artifact) entries)
    decoded <- first (const (PublishSourceUnavailable "an admitted source file is malformed")) (parseEither parseJSON raw)
    let file = decoded{ifEntryKey = artEntryKey artifact}
        projected = projectSimpleIndex (pkgName details) [] [projectFile file (fileCoordinate (pkgName details) (ifFilename file))]
    version <- maybeToRight (PublishSourceUnavailable "a source filename belongs to another package or version") (Map.lookup (renderVersion (pkgVersion details)) (infoVersions projected))
    let actual :| _ = pkgArtifacts version
    expected <- expectedMirrorFile artifact
    actualExpected <- expectedMirrorFile actual
    unless (expectedIdentityMatches expected actualExpected && actual{artUrl = artUrl artifact, artHashes = artHashes artifact, artSize = artSize artifact} == artifact) $
        refused "the source file facts do not match the admitted artifact"

refused :: Text -> Either PublishFault a
refused = Left . PublishSourceUnavailable
