-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Snapshot fixtures share one byte digest between projection and assembly, and build the
version pair a read carries when a case decides on the typed view alone.
-}
module Ecluse.Test.Snapshot (
    digestOf,
    jsonSnapshot,
    projectJsonSnapshot,
    syntheticSnapshot,
    versionDocOf,
    versionReadOf,
    untaggedRead,
    readDetails,
) where

import Crypto.Hash (hashInit, hashUpdate)
import Data.Aeson (Value, encode)

import Ecluse.Core.Package (PackageDetails)
import Ecluse.Core.Registry.Metadata (VersionDoc (VersionDoc, vdDetails, vdRaw), VersionRead (VersionRead, vrBodyBytes, vrUnusable, vrUpstreamLatest, vrVersion))
import Ecluse.Core.Snapshot (ContentDigest, Snapshot (..), digestFromContext)
import Ecluse.Core.Version (Version)
import Ecluse.Test.Support (expectRight)

-- | Hash caller-owned fixture bytes through the same digest type as incremental source reads.
digestOf :: ByteString -> ContentDigest
digestOf = digestFromContext . hashUpdate hashInit

-- | Treat a fixture's compact encoding as its upstream bytes.
jsonSnapshot :: Value -> Snapshot Value
jsonSnapshot value = Snapshot (digestOf (toStrict (encode value))) value

-- | Project and fingerprint the same fixture bytes.
projectJsonSnapshot :: (Show err) => (ByteString -> Either err a) -> Value -> IO (Snapshot a)
projectJsonSnapshot project value = do
    let body = toStrict (encode value)
    Snapshot (digestOf body) <$> expectRight (project body)

-- | Scope a synthetic domain fixture to its textual representation, without a wire adapter.
syntheticSnapshot :: (Show a) => a -> Snapshot a
syntheticSnapshot value = Snapshot (digestOf (encodeUtf8 (show value :: Text))) value

-- | A pair with no raw object, for a case that decides on the typed view alone.
versionDocOf :: PackageDetails -> VersionDoc
versionDocOf details = VersionDoc{vdDetails = details, vdRaw = Nothing}

-- | A version read carrying the given release and the document's own latest.
versionReadOf :: Maybe PackageDetails -> Maybe Version -> VersionRead
versionReadOf details upstreamLatest = VersionRead{vrVersion = versionDocOf <$> details, vrBodyBytes = 0, vrUpstreamLatest = upstreamLatest, vrUnusable = False}

-- | A version read with no upstream latest, for a case that decides nothing from the tag.
untaggedRead :: Maybe PackageDetails -> VersionRead
untaggedRead details = versionReadOf details Nothing

-- | The typed side of a read, for parity against the whole-document projection.
readDetails :: VersionRead -> Maybe PackageDetails
readDetails = fmap vdDetails . vrVersion
