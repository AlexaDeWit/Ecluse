-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Relay declared distribution companions under their parent's origin and integrity authority.
module Ecluse.Core.Server.Pipeline.Sidecar (
    sidecarAction,
    sidecarUrl,
    selectSidecar,
) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.ByteString qualified as BS
import Data.ByteString.Builder (byteString)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (Method, Status, hContentLength, status200, status304, status401, status403, status404, status500, statusCode)
import Network.Wai (Request, ResponseReceived, requestHeaders)
import UnliftIO (tryAny)

import Ecluse.Core.Credential (ClientCredential)
import Ecluse.Core.Fault (RetryAfter)
import Ecluse.Core.Mirror.State (recordVersion)
import Ecluse.Core.Package (Artifact (..), CoreMetadata (..), PackageDetails (pkgArtifacts), PackageName)
import Ecluse.Core.Package.Integrity (IntegrityFloor, partitionByFloor)
import Ecluse.Core.Package.Merge (isOriginalOf)
import Ecluse.Core.Registry (FetchFault (FetchCooldown))
import Ecluse.Core.Registry.Adapter.Capability (AdapterArtifact (artifactByUrl))
import Ecluse.Core.Registry.Exchange.Types (ExchangeClient)
import Ecluse.Core.Registry.Metadata (MetadataClient (fetchVersionMetadata), MetadataError (MetadataFetch), VersionDoc (vdDetails), VersionRead (vrVersion))
import Ecluse.Core.Registry.Request (sidecarUrl)
import Ecluse.Core.Security (HostPort, Limits (progressFloor), Origin (..), hostPortAddress, thgPrivateHostPort, thgPublicHostPort)
import Ecluse.Core.Server.Admission.Meter (MemoryTicket)
import Ecluse.Core.Server.Conditional (Conditional (..), etagHeader, evaluateETag, forwardValidators, mkStrongETag)
import Ecluse.Core.Server.Context (Handler, MountBinding (bindingPackumentDeps), PackumentDeps (..), ResponseAction (RunPipeline), ServeRuntime (..), ctxMount, ctxRuntime, pdPrivateBase, pdTarballHostGate, tarballHostHonoured)
import Ecluse.Core.Server.MirrorView (mirrorVersionView, mirrorViewDocuments, readMirrorCompanion, validateMirrorProject)
import Ecluse.Core.Server.Path (Filename, unFilename)
import Ecluse.Core.Server.Pipeline.Internal (recordDenials, serveDecisionClass)
import Ecluse.Core.Server.Pipeline.Origin (OriginMiss (..), ReadFailure (ReadUnavailable), publicMetadataFailure, statusReadFailure, withPrivateMetadataClient, withPublicMetadata)
import Ecluse.Core.Server.Pipeline.Shared
import Ecluse.Core.Server.Pipeline.Tarball.Private (privateMetadataMiss, privateReadFailure)
import Ecluse.Core.Server.Pipeline.Tarball.Refusal (artifactError, privateMissRefusal, privateReadRefusal, publicReadRefusal, upstreamUnavailable, versionAbsent)
import Ecluse.Core.Server.Pipeline.Tarball.Relay (ArtifactServe (..), acceptPrivateArtifact, privateArtifactResponder, relayPublicResult, relayUnjudged, relayUpstreamResult, withMethod, withValidators)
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
data Selection = Selected HTTP.Request | Retained ByteString | Held HTTP.Request HeldCopy | HeldAlone HeldCopy | Unavailable | Cooling RetryAfter | Refused | Missing OriginMiss | CompanionAbsent

-- A private release that lacks the companion, or may, and the answer when no registry has it.
data HeldCopy = HeldCopy
    { hcDetails :: PackageDetails
    , hcAbsent :: ServeDecision
    }

admittedRead :: ArtifactRequest response -> (MemoryTicket -> Handler Selection) -> (Selection -> Handler ResponseReceived) -> Handler ResponseReceived
admittedRead ctx readSelection answer =
    withMetadataAdmission (arRuntime ctx) shed retainedSelection (either pure answer)
  where
    retainedSelection ticket =
        readSelection ticket >>= \case
            Retained bytes -> Left <$> serveRetained ctx bytes
            selected -> pure (Right selected)
    shed headers = liftIO (arRespond ctx (tarballError (arReplies ctx) shedStatus headers (mkRefusal Nothing shedMessage)))

privateSelection :: ArtifactRequest response -> Maybe ClientCredential -> MemoryTicket -> Handler Selection
privateSelection ctx token ticket = case pdPrivateBase deps of
    Nothing -> pure (Missing MissAbsent)
    Just base -> do
        result <- tryAny (withPrivateMetadataClient (arRuntime ctx) deps (Just ticket) base token (\client -> fetchVersionMetadata client (arPackage ctx) (arVersion ctx)))
        case result of
            Right (Left err) | isNothing (privateMetadataMiss err) -> pure Refused
            _ | Just failure <- privateReadFailure result -> pure (Missing (MissUnresolved failure))
            _ -> case pdMirrorState deps of
                Just mirror
                    | not (pdFirstParty deps (arPackage ctx)) ->
                        liftIO (validateMirrorProject mirror ticket (arPackage ctx)) >>= \case
                            Left _ -> pure Unavailable
                            Right Nothing -> pure (ordinary result)
                            Right (Just (_, record)) -> case mirrorVersionView (mirrorViewDocuments mirror) (arVersion ctx) record (either (const Nothing) (either (const Nothing) vrVersion) result) of
                                Left _ -> pure Unavailable
                                Right Nothing -> pure (Missing MissAbsent)
                                Right (Just doc) -> retained mirror record (vdDetails doc) <&> either (held doc result) Retained
                _ -> pure (ordinary result)
  where
    deps = arDeps ctx
    privateHost = thgPrivateHostPort (pdTarballHostGate deps)

    -- A record holds only the companions its complete copy declared. One it holds and cannot return is not absent.
    retained mirror record details = case selectSidecar (pdMinTrustedIntegrity deps) (tarballHostHonoured TrustedOrigin deps privateHost . hostPortAddress . artUrl) (unFilename (arFile ctx)) details of
        Just artifact
            | isJust (recordVersion (arVersion ctx) record) ->
                maybe (Left versionAbsent) (first (const upstreamUnavailable)) <$> liftIO (readMirrorCompanion mirror ticket record (arVersion ctx) (unFilename (arFile ctx)) (artHashes artifact))
        _ -> pure (Left versionAbsent)

    held doc result absent = case result of
        Right (Right readVersion) -> selected (HeldCopy (vdDetails doc) absent) readVersion{vrVersion = Just doc}
        _ -> Missing MissAbsent

    ordinary = \case
        Left _ -> Missing (MissUnresolved (ReadUnavailable Nothing))
        Right (Left err) -> maybe Refused Missing (privateMetadataMiss err)
        Right (Right readVersion) -> case vrVersion readVersion of
            Nothing -> Missing MissAbsent
            Just doc -> selected (HeldCopy (vdDetails doc) versionAbsent) readVersion

    -- A release with no file above the floor is not listed as private, so the public one answers for it.
    selected copy readVersion
        | isLeft (partitionByFloor (pdMinTrustedIntegrity deps) artHashes (pkgArtifacts (hcDetails copy))) = Missing MissAbsent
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
    Retained bytes -> serveRetained ctx bytes
    Unavailable -> answerError ctx upstreamUnavailable
    Cooling retry -> answerError ctx (upstreamCooling retry)
    HeldAlone copy -> fromCopiedRelease copy
    CompanionAbsent -> answerError ctx versionAbsent
    Refused -> refusePrivate ctx
    Missing miss -> fallback ctx miss
    Selected _ -> answerError ctx upstreamUnavailable
    Held request copy -> do
        result <- relay ctx True (srPrivateClient (arRuntime ctx)) acceptPrivateArtifact request
        case result of
            UpstreamRelayed (_, answered) -> recordRelayed ctx answered
            UpstreamRejected status retry
                | status == status404 -> fromCopiedRelease copy
                | otherwise -> readFailed (statusReadFailure (statusCode status) retry)
            UpstreamTransportFailure -> readFailed (ReadUnavailable Nothing)
            UpstreamCooling retry -> answerError ctx (upstreamCooling retry)
  where
    -- Only the release these files were copied from may answer for a private one.
    fromCopiedRelease copy
        | pdFirstParty (arDeps ctx) (arPackage ctx) = answerError ctx (hcAbsent copy)
        | otherwise = admittedRead ctx (publicSelection ctx (`isOriginalOf` hcDetails copy)) (servePublic ctx (hcAbsent copy))
    readFailed = answerError ctx . privateReadRefusal (arDeps ctx) (arPackage ctx)

fallback :: ArtifactRequest response -> OriginMiss -> Handler ResponseReceived
fallback ctx miss =
    maybe (admittedRead ctx (publicSelection ctx (const True)) (servePublic ctx versionAbsent)) (answerError ctx) (privateMissRefusal (arDeps ctx) (arPackage ctx) miss)

servePublic :: ArtifactRequest response -> ServeDecision -> Selection -> Handler ResponseReceived
servePublic ctx absent = \case
    Retained _ -> answerError ctx upstreamUnavailable
    Unavailable -> answerError ctx upstreamUnavailable
    Cooling retry -> answerError ctx (upstreamCooling retry)
    Held _ _ -> answerError ctx upstreamUnavailable
    HeldAlone _ -> answerError ctx upstreamUnavailable
    CompanionAbsent -> answerError ctx absent
    Refused -> answerError ctx upstreamUnavailable
    Missing MissAbsent -> answerError ctx absent
    Missing (MissUnresolved failure) -> answerError ctx (publicReadRefusal failure)
    Selected request ->
        relay ctx False (srPublicClient (arRuntime ctx)) (const True) request >>= \case
            UpstreamRelayed (_, answered) -> recordRelayed ctx answered
            UpstreamCooling retry -> answerError ctx (upstreamCooling retry)
            _ -> answerError ctx upstreamUnavailable

relay :: ArtifactRequest response -> Bool -> ExchangeClient -> (Status -> Bool) -> HTTP.Request -> Handler (UpstreamResult ((), (Metric.Decision, ResponseReceived)))
relay ctx private client accepts request =
    liftIO $
        relayRead (arMode ctx) client (progressFloor (pdLimits (arDeps ctx))) shaped accepts relayUnjudged responder
  where
    relayRead = if private then relayUpstreamResult else relayPublicResult (srPublicControl (arRuntime ctx)) PublicRead.Companion
    shaped = withValidators (arValidators ctx) (withMethod (arMode ctx) request)
    replies = arReplies ctx
    respond = arRespond ctx
    -- A private authorisation failure is a denial. Any other relayed answer admits the companion.
    responder =
        if private
            then privateArtifactResponder (const ((Metric.Deny,) <$> respond (privateRefusal ctx))) (Metric.Admit,) (relayResponder replies respond)
            else relayResponder replies (fmap (Metric.Admit,) . respond)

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

serveRetained :: ArtifactRequest response -> ByteString -> Handler ResponseReceived
serveRetained ctx bytes = liftIO $ do
    mpServeDecision (srMetrics (arRuntime ctx)) Metric.Admit
    arRespond ctx retainedResponse
  where
    retainedResponse = case evaluateETag (arValidators ctx) etag of
        NotModified matched -> tarballEmpty replies status304 [etagHeader matched]
        Modified fresh -> case arMode ctx of
            ServeHead -> tarballEmpty replies status200 (headers fresh)
            ServeFull -> tarballStream replies status200 (headers fresh) (\send flush -> send (byteString bytes) >> flush)
    replies = arReplies ctx
    etag = mkStrongETag (hash bytes :: Digest SHA256)
    headers fresh = [etagHeader fresh, (hContentLength, show (BS.length bytes))]
