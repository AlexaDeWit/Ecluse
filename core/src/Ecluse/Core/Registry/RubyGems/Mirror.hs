-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | The `/info` rows of one gem version, bound to its checked artifacts.
module Ecluse.Core.Registry.RubyGems.Mirror (
    pattern RubyGemsMirrorRead,
    rubyGemsReadFormat,
    mirrorRow,
) where

import Ecluse.Core.Ecosystem (Ecosystem (RubyGems))
import Ecluse.Core.Package (Artifact (..))
import Ecluse.Core.Registry (PublishFault (PublishSourceUnavailable))
import Ecluse.Core.Registry.CachedDocument (rubyGemsCached)
import Ecluse.Core.Registry.MirrorUpload
import Ecluse.Core.Registry.RubyGems.Document (GemDocument (..), GemRow (..), restrictGemDocument)
import Ecluse.Core.Registry.RubyGems.Project (coordinateFilename)
import Ecluse.Core.Registry.RubyGems.SourceState (validateGemSource)
import Ecluse.Core.Server.Path (unFilename)

-- | A RubyGems version's original info rows, with each row's exact source bytes.
pattern RubyGemsMirrorRead :: GemDocument -> MirrorReadData
pattern RubyGemsMirrorRead document <- (mirrorReadAs rubyGemsReadFormat -> Just document)
    where
        RubyGemsMirrorRead document = mirrorReadData rubyGemsReadFormat document

-- | Rows keep their record coordinates, and validation reparses each row against its admitted artifact.
rubyGemsReadFormat :: MirrorReadFormat GemDocument
rubyGemsReadFormat =
    MirrorReadFormat
        { mrfEcosystem = RubyGems
        , mrfPaired = snd rubyGemsCached
        , mrfRestrict = restrictGemDocument
        , mrfValidate = \details -> first PublishSourceUnavailable . validateGemSource details
        }

-- | Require exactly one original source row for the expected physical member.
mirrorRow :: MirrorInventory -> ExpectedMirrorFile -> Either PublishFault GemRow
mirrorRow inventory file = case inventoryReadData inventory of
    RubyGemsMirrorRead source -> case filter ((== artEntryKey (expectedArtifact file)) . grEntryKey) (gemRows source) of
        [row] | unFilename (coordinateFilename (grCoordinate row)) == artFilename (expectedArtifact file) -> Right row
        _ -> Left (PublishSourceUnavailable "RubyGems upload has no unique paired source row")
    _ -> Left (PublishSourceUnavailable "RubyGems upload has no native source document")
