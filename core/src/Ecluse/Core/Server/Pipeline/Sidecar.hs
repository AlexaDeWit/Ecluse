-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Relay declared distribution companions under their parent's origin and integrity authority.
module Ecluse.Core.Server.Pipeline.Sidecar (
    sidecarAction,
    sidecarUrl,
    selectSidecar,
) where

import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (Method, Status, status401, status403, status404, status500, statusCode, statusIsSuccessful)
import Network.Wai (Request, ResponseReceived, requestHeaders)
import UnliftIO (tryAny)

import Ecluse.Core.Credential (ClientCredential)
import Ecluse.Core.Fault (RetryAfter)
import Ecluse.Core.Package (Artifact (..), CoreMetadata (..), PackageDetails (pkgArtifacts), PackageName)
import Ecluse.Core.Package.Integrity (IntegrityFloor, partitionByFloor)
import Ecluse.Core.Package.Merge (isOriginalOf)
import Ecluse.Core.Registry (FetchFault (FetchCooldown))
import Ecluse.Core.Registry.Adapter.Capability (AdapterArtifact (artifactByUrl))
import Ecluse.Core.Registry.Metadata (MetadataClient (fetchVersionMetadata), MetadataError (MetadataFetch), VersionDoc (vdDetails), VersionRead (vrVersion))
import Ecluse.Core.Registry.Request (sidecarUrl)
import Ecluse.Core.Security (HostPort, Limits (progressFloor), Origin (..), hostPortAddress, thgPrivateHostPort, thgPublicHostPort)
import Ecluse.Core.Server.Admission.Meter (MemoryTicket)
import Ecluse.Core.Server.Conditional (forwardValidators, isNotModified)
import Ecluse.Core.Server.Context (Handler, MountBinding (bindingPackumentDeps), PackumentDeps (..), ResponseAction (RunPipeline), ServeRuntime (..), ctxMount, ctxRuntime, pdPrivateBase, pdTarballHostGate, tarballHostHonoured)
import Ecluse.Core.Server.Path (Filename, unFilename)
import Ecluse.Core.Server.Pipeline.Internal (recordDenials, serveDecisionClass)
import Ecluse.Core.Server.Pipeline.Origin (OriginMiss (..), ReadFailure (ReadUnavailable), publicMetadataFailure, statusReadFailure, withPrivateMetadataClient, withPublicMetadata)
import Ecluse.Core.Server.Pipeline.Shared
import Ecluse.Core.Server.Pipeline.Tarball.Private (privateMetadataMiss, privateReadFailure)
import Ecluse.Core.Server.Pipeline.Tarball.Refusal (artifactError, privateMissRefusal, privateReadRefusal, publicReadRefusal, upstreamUnavailable, versionAbsent)
import Ecluse.Core.Server.Pipeline.Tarball.Relay (ArtifactServe (..), observeRelayFailure, privateArtifactResponder, relayPrivateResult, relayPublicResult, relayUnjudged, withMethod, withValidators)
import Ecluse.Core.Server.Pipeline.Tarball.Types (ArtifactRequest (..), TarballReplies (..), relayResponder)
import Ecluse.Core.Server.Response (ServeDecision, mkRefusal)
import Ecluse.Core.Server.Route (isHead)
import Ecluse.Core.Server.Stream (UpstreamResult (..))
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpServeDecision))
import Ecluse.Core.Telemetry.Upstream qualified as PublicRead
import Ecluse.Core.Version (Version)

-- | Bind GET and HEAD to the same metadata selection and bounded relay.
sidecarAction :: TarballReplies response -> Method -> PackageName -> Version -> Filename -> ResponseAction response
sidecarAction replies method name version file =
    RunPipeline (tarballError replies status500 [] (mkRefusal Nothing "internal server error")) (serveSidecar mode replies name version file)
  where
    mode = if isHead method then ServeHead else ServeFull

serveSidecar :: ArtifactServe -> TarballReplies response -> PackageName -> Version -> Filename -> Request -> (response -> IO ResponseReceived) -> Handler ResponseReceived
serveSidecar mode replies name version file request respond = do
    mount <- asks ctxMount
    runtime <- asks ctxRuntime
    let deps = bindingPackumentDeps mount
        token = forwardedCredential mount request
        ctx = ArtifactRequest mode replies runtime deps (forwardValidators (requestHeaders request)) name version file respond
    if edgeTokenMatches (pdInboundToken deps) token
        then admittedRead ctx (privateSelection ctx token) (servePrivate ctx)
        else liftIO (respond (tarballError replies status401 [] (mkRefusal Nothing unauthorisedMessage)))

-- The private registry can hold a release and not a companion of it, because a copy uploads each file alone.
data Selection = Selected HTTP.Request | Held HTTP.Request PackageDetails | HeldAlone PackageDetails | Cooling RetryAfter | Refused | Missing OriginMiss | CompanionAbsent

admittedRead :: ArtifactRequest response -> (MemoryTicket -> Handler Selection) -> (Selection -> Handler ResponseReceived) -> Handler ResponseReceived
admittedRead ctx = withMetadataAdmission (arRuntime ctx) shed
  where
    shed headers = liftIO (arRespond ctx (tarballError (arReplies ctx) shedStatus headers (mkRefusal Nothing shedMessage)))

privateSelection :: ArtifactRequest response -> Maybe ClientCredential -> MemoryTicket -> Handler Selection
privateSelection ctx token ticket = case pdPrivateBase deps of
    Nothing -> pure (Missing MissAbsent)
    Just base -> do
        result <- tryAny (withPrivateMetadataClient (arRuntime ctx) deps (Just ticket) base token (\client -> fetchVersionMetadata client (arPackage ctx) (arVersion ctx)))
        case result of
            Right (Left err) | isNothing (privateMetadataMiss err) -> pure Refused
            _ | Just failure <- privateReadFailure result -> pure (Missing (MissUnresolved failure))
            _ -> pure (ordinary result)
  where
    deps = arDeps ctx
    privateHost = thgPrivateHostPort (pdTarballHostGate deps)

    ordinary = \case
        Left _ -> Missing (MissUnresolved (ReadUnavailable Nothing))
        Right (Left err) -> maybe Refused Missing (privateMetadataMiss err)
        Right (Right readVersion) -> case vrVersion readVersion of
            Nothing -> Missing MissAbsent
            Just doc -> selected (vdDetails doc) readVersion

    -- A release with no file above the floor is not listed as private, so the public one answers for it.
    selected copy readVersion
        | isLeft (partitionByFloor (pdMinTrustedIntegrity deps) artHashes (pkgArtifacts copy)) = Missing MissAbsent
        | otherwise = case selectRequest ctx TrustedOrigin (pdMinTrustedIntegrity deps) privateHost token readVersion of
            Selected request -> Held request copy
            _ -> HeldAlone copy

publicSelection :: ArtifactRequest response -> (PackageDetails -> Bool) -> MemoryTicket -> Handler Selection
publicSelection ctx answersFor ticket = do
    result <- tryAny (withPublicMetadata (arRuntime ctx) deps ticket (arPackage ctx) (arVersion ctx) liftIO)
    pure $ case result of
        Left _ -> Missing (MissUnresolved (ReadUnavailable Nothing))
        Right (Left (MetadataFetch (FetchCooldown retry))) -> Cooling retry
        Right (Left err) -> Missing (publicMetadataMiss err)
        Right (Right readVersion)
            | Just doc <- vrVersion readVersion, not (answersFor (vdDetails doc)) -> CompanionAbsent
            | otherwise -> selectRequest ctx UntrustedOrigin (pdMinIntegrity deps) publicHost Nothing readVersion
  where
    deps = arDeps ctx
    publicHost = thgPublicHostPort (pdTarballHostGate deps)

-- A failed public read settles nothing. An index for another project is an unusable reply, as on the listing.
publicMetadataMiss :: MetadataError -> OriginMiss
publicMetadataMiss = maybe MissAbsent MissUnresolved . publicMetadataFailure

selectRequest :: (IntegrityFloor floor) => ArtifactRequest response -> Origin -> floor -> Maybe HostPort -> Maybe ClientCredential -> VersionRead -> Selection
selectRequest ctx origin floorSpec authority token readVersion =
    fromMaybe (Missing MissAbsent) $ do
        details <- vdDetails <$> vrVersion readVersion
        artifact <- selectSidecar floorSpec (tarballHostHonoured origin deps authority . hostPortAddress . artUrl) (unFilename (arFile ctx)) details
        let url = sidecarUrl (artUrl artifact)
            target = hostPortAddress url
            credential = if origin == TrustedOrigin && target == authority then token else Nothing
        guard (tarballHostHonoured origin deps authority target)
        Selected <$> rightToMaybe (artifactByUrl (pdArtifact deps) credential url)
  where
    deps = arDeps ctx

-- | Select the first eligible source entry before checking its companion declaration.
selectSidecar :: (IntegrityFloor floor) => floor -> (Artifact -> Bool) -> Text -> PackageDetails -> Maybe Artifact
selectSidecar floorSpec allowed filename details = do
    survivors <- rightToMaybe (partitionByFloor floorSpec artHashes (pkgArtifacts details))
    artifact <- find (\candidate -> artFilename candidate == filename && allowed candidate) survivors
    guard $ case artCoreMetadata artifact of
        Just (MetadataAvailable available) -> available
        Just (MetadataDigests digests) -> not (null digests)
        Nothing -> False
    pure artifact

servePrivate :: ArtifactRequest response -> Selection -> Handler ResponseReceived
servePrivate ctx = \case
    Cooling retry -> answerError ctx (upstreamCooling retry)
    HeldAlone copy -> fromCopiedRelease copy
    CompanionAbsent -> answerError ctx versionAbsent
    Refused -> refusePrivate ctx
    Missing miss -> fallback ctx miss
    Selected _ -> answerError ctx upstreamUnavailable
    Held request copy -> do
        result <- relayPrivate ctx request
        case result of
            UpstreamRelayed (_, answered) -> recordRelayed ctx answered
            UpstreamRejected status retry
                | status == status404 -> fromCopiedRelease copy
                | otherwise -> readFailed (statusReadFailure (statusCode status) retry)
            UpstreamStoreRejected status retry -> readFailed (statusReadFailure (statusCode status) retry)
            UpstreamStoreUnreachable _ -> readFailed (ReadUnavailable Nothing)
            UpstreamTransportFailure _ -> readFailed (ReadUnavailable Nothing)
            UpstreamCooling retry -> answerError ctx (upstreamCooling retry)
  where
    -- Only the release these files were copied from may answer for a private one.
    fromCopiedRelease copy
        | pdFirstParty (arDeps ctx) (arPackage ctx) = answerError ctx versionAbsent
        | otherwise = admittedRead ctx (publicSelection ctx (`isOriginalOf` copy)) (servePublic ctx)
    readFailed = answerError ctx . privateReadRefusal (arDeps ctx) (arPackage ctx)

fallback :: ArtifactRequest response -> OriginMiss -> Handler ResponseReceived
fallback ctx miss =
    maybe (admittedRead ctx (publicSelection ctx (const True)) (servePublic ctx)) (answerError ctx) (privateMissRefusal (arDeps ctx) (arPackage ctx) miss)

servePublic :: ArtifactRequest response -> Selection -> Handler ResponseReceived
servePublic ctx = \case
    Cooling retry -> answerError ctx (upstreamCooling retry)
    Held _ _ -> answerError ctx upstreamUnavailable
    HeldAlone _ -> answerError ctx upstreamUnavailable
    CompanionAbsent -> answerError ctx versionAbsent
    Refused -> answerError ctx upstreamUnavailable
    Missing MissAbsent -> answerError ctx versionAbsent
    Missing (MissUnresolved failure) -> answerError ctx (publicReadRefusal failure)
    Selected request ->
        relayPublic ctx request >>= \case
            UpstreamRelayed (_, answered) -> recordRelayed ctx answered
            UpstreamCooling retry -> answerError ctx (upstreamCooling retry)
            _ -> answerError ctx upstreamUnavailable

-- A private authorisation failure is a denial. Any other relayed answer admits the companion.
relayPrivate :: ArtifactRequest response -> HTTP.Request -> Handler (UpstreamResult ((), (Metric.Decision, ResponseReceived)))
relayPrivate ctx request = do
    result <-
        relayPrivateResult (arDeps ctx) (arValidators ctx) (arMode ctx) (srPrivateClient (arRuntime ctx)) request $
            privateArtifactResponder (const ((Metric.Deny,) <$> arRespond ctx (privateRefusal ctx))) (Metric.Admit,) (relayResponder (arReplies ctx) (arRespond ctx))
    result <$ observeFailure ctx Metric.Private request result

-- Every public answer reaches the client as it came, so its status is carried beside it to be reported.
relayPublic :: ArtifactRequest response -> HTTP.Request -> Handler (UpstreamResult (Status, (Metric.Decision, ResponseReceived)))
relayPublic ctx request = do
    result <-
        liftIO $
            relayPublicResult (srPublicControl (arRuntime ctx)) PublicRead.Companion (arMode ctx) (srPublicClient (arRuntime ctx)) (progressFloor (pdLimits (arDeps ctx))) shaped (const True) carryingStatus $
                relayResponder (arReplies ctx) (fmap (Metric.Admit,) . arRespond ctx)
    result <$ case result of
        UpstreamRelayed (status, _) | not (statusIsSuccessful status || isNotModified status) -> observeFailure ctx Metric.Public request (UpstreamRejected status Nothing)
        _ -> observeFailure ctx Metric.Public request result
  where
    shaped = withValidators (arValidators ctx) (withMethod (arMode ctx) request)
    carryingStatus status headers = relayUnjudged status headers <&> \(relayed, kept, ()) -> (relayed, kept, status)

observeFailure :: ArtifactRequest response -> Metric.Upstream -> HTTP.Request -> UpstreamResult a -> Handler ()
observeFailure ctx upstream = observeRelayFailure (srMetrics (arRuntime ctx)) upstream (arPackage ctx) (arVersion ctx)

recordRelayed :: ArtifactRequest response -> (Metric.Decision, ResponseReceived) -> Handler ResponseReceived
recordRelayed ctx (decision, received) = do
    liftIO (mpServeDecision (srMetrics (arRuntime ctx)) decision)
    pure received

privateRefusal :: ArtifactRequest response -> response
privateRefusal ctx = tarballError (arReplies ctx) status403 [] (privateAuthorisationRefusal (pdHelp (arDeps ctx)))

refusePrivate :: ArtifactRequest response -> Handler ResponseReceived
refusePrivate ctx = liftIO $ do
    mpServeDecision (srMetrics (arRuntime ctx)) Metric.Deny
    arRespond ctx (privateRefusal ctx)

-- A refusal records its decision and denial before answering, as an artifact refusal does.
answerError :: ArtifactRequest response -> ServeDecision -> Handler ResponseReceived
answerError ctx decision = liftIO $ do
    mpServeDecision metrics (serveDecisionClass decision)
    recordDenials metrics [decision]
    arRespond ctx (artifactError (arReplies ctx) (arDeps ctx) decision)
  where
    metrics = srMetrics (arRuntime ctx)
