-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | How mirror state records an npm version's retained source fields.
module Ecluse.Core.Registry.Npm.Mirror (
    pattern NpmMirrorRead,
    npmReadFormat,
    npmStateFormat,
) where

import Data.Aeson (Object, Value (Object), object, (.:), (.=))

import Ecluse.Core.Ecosystem (Ecosystem (Npm))

import Ecluse.Core.Mirror.State.Codec (sourceEntriesCharge)
import Ecluse.Core.Mirror.State.Format (MirrorStateFormat (..), noProjectEnvelope)
import Ecluse.Core.Mirror.State.Weight (fragmentShellAllowance, valueBackingExcess)
import Ecluse.Core.Registry (CompanionRequirement (DeclaredCompanions))
import Ecluse.Core.Registry.CachedDocument (npmCached)
import Ecluse.Core.Registry.MirrorUpload (MirrorReadData, MirrorReadFormat (..), mirrorReadAs, mirrorReadData)
import Ecluse.Core.Server.Cache.VersionWeight.Fields (retainedRawWeight)

-- | An npm version's retained source fields, kept as one object.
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
        , mrfDocument = fst npmCached . Object
        , mrfPaired = \raw -> case snd npmCached raw of
            Just (Object fields) -> Just fields
            _ -> Nothing
        , mrfRestrict = const id
        , mrfValidate = \_ _ -> Right ()
        }

-- | A version keeps its retained fields as one object. Native inventory proves completion, so only the worker's in-memory record uses it.
npmStateFormat :: MirrorStateFormat
npmStateFormat =
    MirrorStateFormat
        { msfKind = "npm"
        , msfEncodeSource = \case
            NpmMirrorRead fields -> Just (object ["kind" .= ("npm" :: Text), "fields" .= fields])
            _ -> Nothing
        , msfDecodeSource = \value -> NpmMirrorRead <$> value .: "fields"
        , msfDecodeCharge = sourceEntriesCharge
        , msfForceSource = \case
            NpmMirrorRead fields -> force fields `seq` ()
            _ -> ()
        , msfEnvelope = noProjectEnvelope "npm"
        , msfFragmentShell = const fragmentShellAllowance
        , msfSourceWeight = \case
            NpmMirrorRead fields -> retainedRawWeight (fst npmCached (Object fields)) + valueBackingExcess (Object fields)
            _ -> 0
        , msfCompanions = DeclaredCompanions
        }
