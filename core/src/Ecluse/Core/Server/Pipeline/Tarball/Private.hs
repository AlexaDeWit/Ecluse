-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE TupleSections #-}

{- | Read private archives under the caller's credential.
Access refusals and failed reads stop fallback. A file the private origin does not hold falls
back to the gated public one, unless the files it holds of that version came from another release.
-}
module Ecluse.Core.Server.Pipeline.Tarball.Private (
    PrivateLeg (..),
    streamPrivateArtifact,
    privateMetadataMiss,
    privateReadFailure,
) where

import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (ResponseHeaders, status404, status503, statusCode)
import Network.Wai (ResponseReceived)

import Ecluse.Core.Credential (ClientCredential)
import Ecluse.Core.Package (
    Artifact (artFilename, artHashes, artUrl),
    PackageDetails (pkgArtifacts),
 )
import Ecluse.Core.Package.Integrity (partitionByFloor)
import Ecluse.Core.Registry.Adapter.Capability (AdapterArtifact (artifactByFile, artifactByUrl, artifactPrivateAddressing), PrivateArtifactAddressing (..))
import Ecluse.Core.Registry.Metadata (
    MetadataClient (fetchVersionMetadata),
    MetadataError (MetadataAuthorisationFailure),
    VersionDoc (vdDetails),
    VersionRead (vrVersion),
 )
import Ecluse.Core.Registry.Request (BaseRequest)
import Ecluse.Core.Security (
    HostPort,
    Limits (progressFloor),
    Origin (TrustedOrigin),
    artifactAuthorityHonoured,
    hostPortAddress,
    thgEcosystemHosts,
    thgPrivateHostPort,
 )
import Ecluse.Core.Server.Admission.Meter (MemoryTicket)
import Ecluse.Core.Server.Context (
    Handler,
    PackumentDeps (..),
    ServeRuntime (..),
    pdPrivateBase,
    pdTarballHostGate,
    tarballHostHonoured,
 )
import Ecluse.Core.Server.MirrorView (mirrorVersionView, mirrorViewDocuments, validateMirrorProject)
import Ecluse.Core.Server.Path (unFilename)
import Ecluse.Core.Server.Pipeline.Origin (
    OriginMiss (MissAbsent, MissUnresolved),
    ReadFailure (ReadUnavailable),
    metadataReadFailure,
    mountOrigin,
    statusReadFailure,
    withPrivateMetadataClient,
 )
import Ecluse.Core.Server.Pipeline.Shared
import Ecluse.Core.Server.Pipeline.Tarball.Relay (
    acceptPrivateArtifact,
    privateArtifactResponder,
    relayUnjudged,
    relayUpstreamResult,
    withMethod,
    withValidators,
 )
import Ecluse.Core.Server.Pipeline.Tarball.Types (ArtifactRequest (..), TarballReplies (..), relayResponder)
import Ecluse.Core.Server.Response (mkRefusal)
import Ecluse.Core.Server.Stream (UpstreamResult (..))
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import UnliftIO (tryAny)

-- | The private leg's answer: the response it committed, or why it did not answer.
data PrivateLeg received
    = PrivateAnswered Metric.Decision received
    | -- | With the private release of that version, when the registry holds one that did not yield the file.
      PrivateMissed OriginMiss (Maybe PackageDetails)
    | PrivateHandled received

-- | Read the private origin, committing a response or reporting the miss that ends the leg.
streamPrivateArtifact ::
    ArtifactRequest response ->
    Maybe ClientCredential ->
    Handler (PrivateLeg ResponseReceived)
streamPrivateArtifact ctx token = do
    selected <-
        if privateMetadataAdmissionRequired ctx
            then withMetadataAdmission (arRuntime ctx) (pure . PrivateShed) (\ticket -> privateArtifactRequest (Just ticket) ctx token) pure
            else privateArtifactRequest Nothing ctx token
    answer selected
  where
    answer prepared = case prepared of
        -- The admission shed already counted its decision.
        PrivateShed headers -> PrivateHandled <$> liftIO (respond (tarballError replies shedStatus headers (mkRefusal Nothing shedMessage)))
        PrivateUnavailable -> PrivateAnswered Metric.Unavailable <$> liftIO unavailable
        PrivateRefused code -> PrivateAnswered Metric.Deny <$> liftIO (refuse code)
        PrivateMissing miss held -> pure (PrivateMissed miss held)
        PrivateRequest req listed ->
            liftIO (relayUpstreamResult (arMode ctx) (srPrivateClient (arRuntime ctx)) (progressFloor (pdLimits (arDeps ctx))) (shaped req) acceptPrivateArtifact relayUnjudged privateResponder) >>= \case
                UpstreamRelayed (_, (decision, received)) -> pure (PrivateAnswered decision received)
                UpstreamRejected status retry
                    | status == status404 -> pure (PrivateMissed MissAbsent listed)
                    | otherwise -> pure (failed (statusReadFailure (statusCode status) retry))
                UpstreamTransportFailure -> pure (failed (ReadUnavailable Nothing))
                UpstreamCooling retry -> pure (failed (ReadUnavailable (Just retry)))
    replies = arReplies ctx
    respond = arRespond ctx

    failed failure = PrivateMissed (MissUnresolved failure) Nothing
    shaped request = withValidators (arValidators ctx) (withMethod (arMode ctx) request)
    unavailable = respond (tarballError replies status503 [] (mkRefusal (pdHelp (arDeps ctx)) "managed mirror view is unavailable"))
    refuse code = respond (tarballPrivateRefused replies code [] (privateAuthorisationRefusal (pdHelp (arDeps ctx))))
    privateResponder =
        privateArtifactResponder (\status -> (Metric.Deny,) <$> refuse (statusCode status)) (Metric.Admit,) $
            relayResponder replies respond

privateMetadataAdmissionRequired :: ArtifactRequest response -> Bool
privateMetadataAdmissionRequired ctx =
    artifactPrivateAddressing (pdArtifact deps) == AdmittedIndexedArtifactLocation
        || (isJust (pdMirrorState deps) && not (pdFirstParty deps (arPackage ctx)))
  where
    deps = arDeps ctx

data PrivateArtifact
    = PrivateRequest HTTP.Request (Maybe PackageDetails)
    | PrivateRefused Int
    | PrivateMissing OriginMiss (Maybe PackageDetails)
    | PrivateUnavailable
    | PrivateShed ResponseHeaders

privateArtifactRequest :: Maybe MemoryTicket -> ArtifactRequest response -> Maybe ClientCredential -> Handler PrivateArtifact
privateArtifactRequest ticket ctx token
    | privateMetadataAdmissionRequired ctx && isNothing ticket = pure PrivateUnavailable
    | otherwise = case pdPrivateBase deps of
        Nothing -> pure (PrivateMissing MissAbsent Nothing)
        Just privateBase
            | not (tarballHostHonoured TrustedOrigin deps privateHostPort privateHostPort) -> pure (PrivateMissing MissAbsent Nothing)
            | otherwise -> case artifactPrivateAddressing (pdArtifact deps) of
                ConventionalArtifactPath -> pure (byConventionalPath privateBase)
                IndexedArtifactLocation -> indexed privateBase
                AdmittedIndexedArtifactLocation -> indexed privateBase
  where
    deps = arDeps ctx

    privateHostPort = thgPrivateHostPort (pdTarballHostGate deps)
    indexed privateBase = byIndexedLocation ticket ctx token privateBase privateHostPort

    byConventionalPath privateBase =
        either (const (PrivateMissing MissAbsent Nothing)) (`PrivateRequest` Nothing) $
            artifactByFile (pdArtifact deps) (mountOrigin deps (srPrivateClient (arRuntime ctx)) privateBase token) (arPackage ctx) (unFilename (arFile ctx))

byIndexedLocation :: Maybe MemoryTicket -> ArtifactRequest response -> Maybe ClientCredential -> BaseRequest -> Maybe HostPort -> Handler PrivateArtifact
byIndexedLocation ticket ctx token privateBase privateHostPort = do
    resolved <- tryAny (withPrivateMetadataClient (arRuntime ctx) deps ticket privateBase token (\client -> fetchVersionMetadata client (arPackage ctx) (arVersion ctx)))
    case resolved of
        Right (Left (MetadataAuthorisationFailure code)) -> pure (PrivateRefused code)
        _ | Just failure <- privateReadFailure resolved -> pure (PrivateMissing (MissUnresolved failure) Nothing)
        _ -> case (pdMirrorState deps, ticket) of
            (Just mirror, Just admitted)
                | not (pdFirstParty deps (arPackage ctx)) ->
                    liftIO (validateMirrorProject mirror admitted (arPackage ctx)) >>= \case
                        Left _ -> pure PrivateUnavailable
                        Right Nothing -> pure (ordinary resolved)
                        Right (Just (_, record)) -> pure $ case mirrorVersionView (mirrorViewDocuments mirror) (arVersion ctx) record (either (const Nothing) (either (const Nothing) vrVersion) resolved) of
                            Left _ -> PrivateUnavailable
                            Right (Just doc) -> requestForVersion doc
                            Right Nothing -> PrivateMissing MissAbsent Nothing
            _ -> pure (ordinary resolved)
  where
    deps = arDeps ctx

    ordinary = \case
        Left _ -> PrivateMissing (MissUnresolved (ReadUnavailable Nothing)) Nothing
        Right (Left err) -> privateMetadataFailure err
        Right (Right versionRead) -> maybe (PrivateMissing MissAbsent Nothing) requestForVersion (vrVersion versionRead)

    requestForVersion doc = maybe (PrivateMissing MissAbsent held) (`PrivateRequest` held) (requestForDetails (vdDetails doc))
      where
        -- A release with no file above the floor is not listed as private, so the public one answers for it.
        held = vdDetails doc <$ guard (isRight (partitionByFloor (pdMinTrustedIntegrity deps) artHashes (pkgArtifacts (vdDetails doc))))

    requestForDetails details = do
        artifact <- find ((== unFilename (arFile ctx)) . artFilename) (pkgArtifacts details)
        let target = hostPortAddress (artUrl artifact)
        guard (artifactAuthorityHonoured (thgEcosystemHosts (pdTarballHostGate deps)) privateHostPort target)
        let carried = if target == privateHostPort then token else Nothing
        rightToMaybe (artifactByUrl (pdArtifact deps) carried (artUrl artifact))

privateMetadataFailure :: MetadataError -> PrivateArtifact
privateMetadataFailure = \case
    MetadataAuthorisationFailure code -> PrivateRefused code
    err -> PrivateMissing (maybe MissAbsent MissUnresolved (metadataReadFailure err)) Nothing

-- | Classify a private metadata failure: 'Nothing' for an access refusal, else absence or a failure by cause.
privateMetadataMiss :: MetadataError -> Maybe OriginMiss
privateMetadataMiss = \case
    MetadataAuthorisationFailure{} -> Nothing
    err -> Just (maybe MissAbsent MissUnresolved (metadataReadFailure err))

-- | Why a private version read failed, or 'Nothing' when it resolved, settled absence or refused access.
privateReadFailure :: Either SomeException (Either MetadataError VersionRead) -> Maybe ReadFailure
privateReadFailure = \case
    Left _ -> Just (ReadUnavailable Nothing)
    Right (Left err) -> metadataReadFailure err
    Right (Right _) -> Nothing
