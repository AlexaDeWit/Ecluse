-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | The index row of one crate version, bound to its admitted archive.
module Ecluse.Core.Registry.Cargo.Mirror (
    pattern CargoMirrorRead,
    cargoReadFormat,
) where

import Ecluse.Core.Ecosystem (Ecosystem (Cargo))
import Ecluse.Core.Registry (PublishFault (PublishSourceUnavailable))
import Ecluse.Core.Registry.CachedDocument (cargoCached)
import Ecluse.Core.Registry.Cargo.Document (CargoDocument)
import Ecluse.Core.Registry.Cargo.SourceState (restrictCargoDocument, validateCargoSource)
import Ecluse.Core.Registry.MirrorUpload (MirrorReadData, MirrorReadFormat (..), mirrorReadAs, mirrorReadData)

-- | Original crates.io rows. Their source identity never grants target transport authority.
pattern CargoMirrorRead :: CargoDocument -> MirrorReadData
pattern CargoMirrorRead document <- (mirrorReadAs cargoReadFormat -> Just document)
    where
        CargoMirrorRead document = mirrorReadData cargoReadFormat document

-- | Rows keep their record coordinates, and validation checks each row against its admitted artifact.
cargoReadFormat :: MirrorReadFormat CargoDocument
cargoReadFormat =
    MirrorReadFormat
        { mrfEcosystem = Cargo
        , mrfPaired = snd cargoCached
        , mrfRestrict = restrictCargoDocument
        , mrfValidate = \details -> first PublishSourceUnavailable . validateCargoSource details
        }
