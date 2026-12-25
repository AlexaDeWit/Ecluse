-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}

-- | Paired PyPI inventories shared by the metadata and worker tests.
module Ecluse.Test.Mirror.Inventory (
    mirrorPackage,
    mirrorVersion,
    mirrorFilename,
    mirrorSample,
    mirrorSource,
) where

import Data.Aeson (Value (String), object, toJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Text qualified as T

import Ecluse.Core.Ecosystem (Ecosystem (PyPI))
import Ecluse.Core.Package
import Ecluse.Core.Package.Entry (EntryKey (ArrayEntry))
import Ecluse.Core.Registry.MirrorUpload (MirrorInventory, MirrorReadData)
import Ecluse.Core.Registry.MirrorUpload.Internal (validatedMirrorInventory)
import Ecluse.Core.Registry.PyPI.Document (simpleDocument)
import Ecluse.Core.Registry.PyPI.Mirror (pattern PyPIMirrorRead)
import Ecluse.Core.Version (Version, mkVersion)
import Ecluse.Test.Support (expectRight)

-- | The package identity encoded by the fixture filenames.
mirrorPackage :: PackageName
mirrorPackage = mkPackageName PyPI Nothing "demo"

-- | The canonical release spelling of fixture version 1.0.
mirrorVersion :: Version
mirrorVersion = mkVersion PyPI "1"

-- | Distinct build tags add physical wheels to the same release.
mirrorFilename :: Int -> Text
mirrorFilename build = "demo-1.0-" <> show build <> "-py3-none-any.whl"

-- | Each fixture pairs original source entries with their admitted artifact facts.
mirrorSample :: [Int] -> Text -> Text -> IO MirrorInventory
mirrorSample numbers location note = do
    digest <- expectRight (mkHash SHA256 (T.replicate 64 "a"))
    artifacts <-
        maybe (fail "empty test inventory") pure . nonEmpty $
            [Artifact (ArrayEntry position) (mirrorFilename number) (location <> mirrorFilename number) [digest] Nothing (Just 5) | (position, number) <- zip [0 ..] numbers]
    let details = PackageDetails mirrorPackage mirrorVersion Nothing NoCodeOnInstall DependencySourcesUnknown Available artifacts
    expectRight (validatedMirrorInventory details (mirrorSource artifacts note))

-- | Keep source coordinates and custom served fields when a test changes artifact facts.
mirrorSource :: NonEmpty Artifact -> Text -> MirrorReadData
mirrorSource artifacts note =
    PyPIMirrorRead
        ( simpleDocument
            (KeyMap.fromList [("name", String "demo"), ("meta", object ["api-version" .= ("1.0" :: Text)])])
            [ ( artEntryKey artifact
              , object
                    ( ["filename" .= artFilename artifact, "url" .= artUrl artifact, "hashes" .= object [Key.fromText (renderHashAlg (hashAlg digest)) .= hashValue digest | digest <- artHashes artifact], "size" .= artSize artifact, "requires-python" .= (">=3.8" :: Text), "yanked" .= False, "note" .= note]
                        <> ["core-metadata" .= companionValue declaration | declaration <- maybeToList (artCoreMetadata artifact)]
                    )
              )
            | artifact <- toList artifacts
            ]
        )

companionValue :: CoreMetadata -> Value
companionValue (MetadataAvailable available) = toJSON available
companionValue (MetadataDigests values) = toJSON values
