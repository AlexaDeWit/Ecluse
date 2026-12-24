-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The per-request metadata handle and typed outcomes shared by registry adapters.
HTTP refusals retain their cause before projection. The serve pipeline owns fallback policy.
-}
module Ecluse.Core.Registry.Metadata (
    -- * The read handle
    MetadataClient (..),

    -- * The full-manifest result
    Manifest (..),
    ContentDigest,
    digestBytes,

    -- * One version's read
    VersionDoc (..),
    VersionRead (..),

    -- * Errors
    MetadataError (..),
    metadataResponse,

    -- * Single-version resolution
    VersionEvaluation (..),
    fetchVersionDetails,
    versionEvaluation,
    versionTransience,
) where

import Ecluse.Core.Fault (RetryAfter)
import Ecluse.Core.Package (PackageDetails, PackageInfo, PackageName)
import Ecluse.Core.Registry (BodyOutcome (SuccessBody, UnreadStatus), FetchFault (FetchBoundExceeded, FetchCooldown), isAuthorisationFailure)
import Ecluse.Core.Registry.CachedDocument (CachedDoc)
import Ecluse.Core.Registry.Metadata.EntryFloor (RetainedEntries)
import Ecluse.Core.Rules.Types (Transience (WillResolve, WontResolve))
import Ecluse.Core.Security (LimitError (..))
import Ecluse.Core.Snapshot (ContentDigest, digestBytes)
import Ecluse.Core.Version (Version)

-- | A package snapshot with ecosystem-owned serving data and the original source digest.
data Manifest = Manifest
    { manifestInfo :: PackageInfo
    -- ^ The typed packument view the rules and merge reason over.
    , manifestRaw :: CachedDoc
    -- ^ The supported source fields ('CachedDoc') used to assemble the served body.
    , manifestBodyBytes :: Int
    -- ^ Decompressed byte count from the source read, before projection.
    , manifestRetainedEntries :: RetainedEntries
    -- ^ The entries the finished document keeps, which the per-entry floors charge once the read completes. None where no floor applies.
    , manifestDigest :: ContentDigest
    -- ^ Digest of the wire bytes behind 'manifestInfo' and 'manifestRaw'.
    }

-- | Per-origin metadata operations with typed failures and caller-selected caching.
data MetadataClient = MetadataClient
    { fetchFullManifest :: PackageName -> IO (Either MetadataError Manifest)
    -- ^ Return the full manifest or a typed failure, including explicit access refusal.
    , fetchVersionMetadata :: PackageName -> Version -> IO (Either MetadataError VersionRead)
    -- ^ One version's projection with the document's own @latest@. Errors retain the upstream failure.
    }

-- | Pair the version facts and source object from the same read for mirror publication.
data VersionDoc = VersionDoc
    { vdDetails :: PackageDetails
    -- ^ The typed view the rules engine decides on.
    , vdRaw :: Maybe CachedDoc
    -- ^ Supported fields from the selected source version. 'Nothing' when the adapter retains none.
    }
    deriving stock (Eq, Show)

-- | Retain the selected version and latest tag from one bounded read.
data VersionRead = VersionRead
    { vrVersion :: Maybe VersionDoc
    -- ^ The pair. 'Nothing' means the package resolved without this version.
    , vrBodyBytes :: Int
    -- ^ Decompressed size of the whole source document, including unselected versions.
    , vrUpstreamLatest :: Maybe Version
    -- ^ 'Nothing' when the document declares none, or the ecosystem has no such tag.
    , vrUnusable :: Bool
    -- ^ Whether the document lists entries and none states a release, so a missing version says nothing about it.
    }
    deriving stock (Eq, Show)

-- | Why a metadata fetch could not yield a usable result.
data MetadataError
    = -- | The upstream explicitly refused access. Carries the original 401 or 403.
      MetadataAuthorisationFailure Int
    | -- | The upstream answered 404. Its body cannot establish a package's identity.
      MetadataAbsent
    | -- | Another non-success HTTP status and any delay it asked for, retained for the consumer's retry policy.
      MetadataHttpFailure Int (Maybe RetryAfter)
    | -- | A failed exchange, with request-formation, bound, and transport causes kept distinct.
      MetadataFetch FetchFault
    | -- | The decoded structure crossed a limit, distinct from an exchange body-size failure.
      MetadataBoundExceeded LimitError
    | -- | Malformed bytes or a missing package identity prevented manifest decoding.
      MetadataUndecodable
    | -- | An invalid package identity, carried for diagnostics and excluded from the requested package.
      MetadataNameMismatch Text
    deriving stock (Eq, Show)

-- | A version lookup result shared by public admission and mirror workers.
data VersionEvaluation
    = -- | The version resolved and projected. The second field is the same document's @latest@.
      VersionPresent VersionDoc (Maybe Version)
    | -- | The package exists but does not supply the requested version.
      VersionMissing
    | -- | Metadata was unavailable. Public admission and workers retain their retry policy.
      VersionMetadataUnavailable
    | -- | Public admission is unavailable until the authority cooldown expires.
      VersionCooling RetryAfter
    deriving stock (Eq, Show)

-- | Classify a version lookup for public admission and workers, treating metadata failures as transient.
fetchVersionDetails :: MetadataClient -> PackageName -> Version -> IO VersionEvaluation
fetchVersionDetails client name version =
    versionEvaluation <$> fetchVersionMetadata client name version

-- | Classify a resolved selected read without changing its acquisition lifetime.
versionEvaluation :: Either MetadataError VersionRead -> VersionEvaluation
versionEvaluation = \case
    Left (MetadataFetch (FetchCooldown retry)) -> VersionCooling retry
    Left _ -> VersionMetadataUnavailable
    Right versionRead -> case vrVersion versionRead of
        Nothing -> VersionMissing
        Just present -> VersionPresent present (vrUpstreamLatest versionRead)

-- | Classify unsuccessful lookups for retry. A resolved version has no transience.
versionTransience :: VersionEvaluation -> Maybe Transience
versionTransience = \case
    VersionCooling retry -> Just (WillResolve (Just retry))
    VersionMetadataUnavailable -> Just (WillResolve Nothing)
    -- A withdrawn version is gone for good, so no consumer waits for it to come back.
    VersionMissing -> Just WontResolve
    VersionPresent{} -> Nothing

-- | Classify a metadata exchange. A 404 cannot establish identity, and a refusal keeps its status.
metadataResponse :: Either FetchFault (BodyOutcome a) -> Either MetadataError a
metadataResponse = \case
    Left fault -> Left (metadataFetchError fault)
    Right (SuccessBody _ parsed) -> Right parsed
    Right (UnreadStatus 404 _) -> Left MetadataAbsent
    Right (UnreadStatus code retry)
        | isAuthorisationFailure code -> Left (MetadataAuthorisationFailure code)
        | otherwise -> Left (MetadataHttpFailure code retry)

-- Keep body and transport faults distinct from structural bounds enforced during incremental extraction.
metadataFetchError :: FetchFault -> MetadataError
metadataFetchError fault = case fault of
    FetchBoundExceeded limit -> case limit of
        BodyTooLarge _ -> MetadataFetch fault
        TooManyVersions _ _ -> MetadataBoundExceeded limit
        TooManyArtifacts _ _ -> MetadataBoundExceeded limit
        TooDeeplyNested _ -> MetadataBoundExceeded limit
    _ -> MetadataFetch fault
