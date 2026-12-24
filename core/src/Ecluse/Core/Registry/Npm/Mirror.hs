-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | The source fields one npm mirror upload carries.
module Ecluse.Core.Registry.Npm.Mirror (
    pattern NpmMirrorRead,
    npmReadFormat,
) where

import Data.Aeson (Object, Value (Object))

import Ecluse.Core.Ecosystem (Ecosystem (Npm))

import Ecluse.Core.Registry.CachedDocument (npmCached)
import Ecluse.Core.Registry.MirrorUpload (MirrorReadData, MirrorReadFormat (..), mirrorReadAs, mirrorReadData)

-- | An npm version's source fields, kept as one object.
pattern NpmMirrorRead :: Object -> MirrorReadData
pattern NpmMirrorRead fields <- (mirrorReadAs npmReadFormat -> Just fields)
    where
        NpmMirrorRead fields = mirrorReadData npmReadFormat fields

{- | The fields carry no per-file coordinates, so a restriction keeps them whole and validation needs only the shared
ecosystem check. The native packument proves membership.
-}
npmReadFormat :: MirrorReadFormat Object
npmReadFormat =
    MirrorReadFormat
        { mrfEcosystem = Npm
        , mrfPaired = \raw -> case snd npmCached raw of
            Just (Object fields) -> Just fields
            _ -> Nothing
        , mrfRestrict = const id
        , mrfValidate = \_ _ -> Right ()
        }
