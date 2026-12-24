-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Bind worker capabilities to each mount's source, policy, and mirror target.
The composition root owns adapter lookup and credential binding.
-}
module Ecluse.Composition.Worker (
    workerPolicies,
    mirrorTransportFor,
) where

import Data.Map.Strict qualified as Map

import Ecluse.Composition (PublishTarget (ptCredentials, ptEcosystem, ptMirrorUrl, ptPresentation, ptUploadUrl, ptUsername))
import Ecluse.Core.Credential (ClientCredential (ClientCredential), mintSecret)
import Ecluse.Core.Ecosystem (Ecosystem, parseEcosystem)
import Ecluse.Core.Registry.Adapter (adapterFor, adapterPublish)
import Ecluse.Core.Registry.Adapter.Capability (AdapterMetadata (metadataChargeFactors, metadataRead), AdapterPublish (publishCodec, publishWorkerRead), WorkerMetadataRead (..))
import Ecluse.Core.Registry.Metadata (fetchVersionDetails)
import Ecluse.Core.Registry.Metadata.Fetch (chargingSelectedReads)
import Ecluse.Core.Registry.Metadata.Fetch.Preparation (PrepareRead (..), prepareRead)
import Ecluse.Core.Registry.Origin (anonymousOrigin, chargingNativeReads, controlPublicOrigin)
import Ecluse.Core.Registry.Publish (
    MirrorPublish,
    MirrorTransport (MirrorTransport, ptClient, ptLimits, ptMintCredential, ptTracing),
    newMirrorPublish,
 )
import Ecluse.Core.Security (Limits (maxMirrorArtifactBytes), Origin (UntrustedOrigin), thgPublicHostPort)
import Ecluse.Core.Security.Egress (registryUrlText)
import Ecluse.Core.Server.Admission.Meter (charge, newChargeRegion, withMemoryEntry)
import Ecluse.Core.Server.Cache (Source (Source))
import Ecluse.Core.Server.Context (
    PackumentDeps,
    pdArtifact,
    pdEgressUrl,
    pdFirstParty,
    pdLimits,
    pdMetadata,
    pdMinIntegrity,
    pdNow,
    pdPublicBase,
    pdPublicBaseUrl,
    pdRules,
    pdTarballHostGate,
    tarballHostHonoured,
 )
import Ecluse.Core.Server.MemoryModel (decodedDocumentCharge)
import Ecluse.Core.Server.Metadata (ecosystemMetadataReads, publicMetadataClient, uncachedPublicMetadataClient)
import Ecluse.Core.Telemetry.Upstream (PublicReadKind (WorkerMetadata))
import Ecluse.Core.Worker (WorkerPolicies, WorkerPolicy (..))
import Ecluse.Core.Worker.Types (WorkerAdmission (..), WorkerBudget (..))
import Ecluse.Runtime.Env (Env, envMemoryMeter, envMetadataCache, envMetrics, envPrivateClient, envPublicClient, envPublicControl, envTelemetry)
import Ecluse.Runtime.Server (MountBinding (bindingPackumentDeps, bindingPrefix))
import Ecluse.Runtime.Telemetry.Instruments (metricsPortOf)
import Ecluse.Runtime.Telemetry.Tracing (tracingPortOf)

-- | One policy per activated mount. A job holds one memory ticket, with a charge region for each part that overlaps another.
workerPolicies :: Env -> [MountBinding] -> [PublishTarget] -> Int -> WorkerPolicies
workerPolicies env bindings targets artifactMaxBytes =
    Map.fromList
        [ (eco, workerPolicyFor env workerRead deps publish artifactMaxBytes)
        | binding <- bindings
        , let prefixHead :| _ = bindingPrefix binding
        , let deps = bindingPackumentDeps binding
        , Just eco <- [parseEcosystem prefixHead]
        , Just (publish, workerRead) <- [mirrorPublishFor env deps targetsByEcosystem artifactMaxBytes eco]
        ]
  where
    targetsByEcosystem = Map.fromList [(ptEcosystem target, target) | target <- targets]

-- A cached read pays for its own entry, so only a job that reads for itself reserves memory.
workerAdmission :: Env -> WorkerMetadataRead -> Maybe WorkerAdmission
workerAdmission env = \case
    CachedWorkerRead -> Nothing
    ChargedWorkerRead _ -> Just metered
    NativeChargedWorkerRead _ -> Just metered
  where
    metered = WorkerAdmission $ \action ->
        fmap rightToMaybe . withMemoryEntry (metricsPortOf (envMetrics env)) (envMemoryMeter env) $ \ticket ->
            action =<< WorkerBudget <$> newChargeRegion (charge ticket) <*> newChargeRegion (charge ticket) <*> newChargeRegion (charge ticket) <*> newChargeRegion (charge ticket)

-- Resolve the publication bundle once, with the worker's metadata read.
mirrorPublishFor :: Env -> PackumentDeps -> Map.Map Ecosystem PublishTarget -> Int -> Ecosystem -> Maybe (MirrorPublish, WorkerMetadataRead)
mirrorPublishFor env deps targets artifactMaxBytes eco = do
    target <- Map.lookup eco targets
    adapter <- adapterFor eco
    publish <- adapterPublish adapter
    let transport = mirrorTransportFor env deps target
        bounded = transport{ptLimits = (ptLimits transport){maxMirrorArtifactBytes = artifactMaxBytes}}
    pure (newMirrorPublish bounded (ptMirrorUrl target) (ptUploadUrl target) (publishCodec publish (ptPresentation target)), publishWorkerRead publish)

-- | Use the mount's metadata limits for mirror presence probes and publication.
mirrorTransportFor :: Env -> PackumentDeps -> PublishTarget -> MirrorTransport
mirrorTransportFor env deps target =
    MirrorTransport
        { ptClient = envPrivateClient env
        , ptMintCredential = Just . ClientCredential (ptUsername target) <$> mintSecret (ptCredentials target)
        , ptLimits = pdLimits deps
        , ptTracing = tracingPortOf (envTelemetry env)
        }

-- The public client is anonymous. Worker jobs own their logs and share the mount's artifact host gate.
workerPolicyFor :: Env -> WorkerMetadataRead -> PackumentDeps -> MirrorPublish -> Int -> WorkerPolicy
workerPolicyFor env workerRead deps publish artifactMaxBytes =
    WorkerPolicy
        { wpFirstParty = pdFirstParty deps
        , wpResolveVersion = \pay name version -> client pay >>= \metadata -> fetchVersionDetails metadata name version
        , wpRules = pdRules deps
        , wpMinIntegrity = pdMinIntegrity deps
        , wpArtifactHostHonoured =
            tarballHostHonoured UntrustedOrigin deps (thgPublicHostPort (pdTarballHostGate deps))
        , wpArtifact = pdArtifact deps
        , wpEgressUrl = pdEgressUrl deps
        , wpPublish = publish
        , wpArtifactLimits = (pdLimits deps){maxMirrorArtifactBytes = artifactMaxBytes}
        , wpAdmission = workerAdmission env workerRead
        , wpNow = pdNow deps
        }
  where
    client pay = case workerRead of
        ChargedWorkerRead nativeRead ->
            pure . uncachedPublicMetadataClient . readCapability publicOrigin $
                PrepareRead (fmap (fmap (chargingSelectedReads decodedDocumentCharge pay)) . prepareRead nativeRead)
        NativeChargedWorkerRead nativeRead ->
            (\origin -> uncachedPublicMetadataClient (readCapability origin nativeRead))
                <$> chargingNativeReads (metadataChargeFactors (pdMetadata deps)) pay publicOrigin
        CachedWorkerRead -> pure (publicMetadataClient (envMetadataCache env) (Source (registryUrlText publicBaseUrl)) (readCapability publicOrigin (metadataRead (pdMetadata deps))))
    readCapability origin ecosystemRead =
        ecosystemMetadataReads
            ecosystemRead
            (tracingPortOf (envTelemetry env))
            (metricsPortOf (envMetrics env))
            (\_ _ -> pure ())
            (\_ _ -> pure ())
            (\_ -> pure ())
            origin

    publicBaseUrl = pdPublicBaseUrl deps

    publicOrigin = controlPublicOrigin (envPublicControl env) (Just WorkerMetadata) (anonymousOrigin (pdLimits deps) (envPublicClient env) (pdPublicBase deps))
