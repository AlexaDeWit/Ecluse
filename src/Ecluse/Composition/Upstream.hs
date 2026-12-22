-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The Dredger's reads of the public registry, built only for a mount whose availability denies
opted into revocation. They are anonymous and sequential, under the same public cooldown the
serving roles honour, on a small pool of their own.
-}
module Ecluse.Composition.Upstream (
    UpstreamReads,
    newUpstreamReads,
    upstreamEvidenceFor,
) where

import Data.Time (NominalDiffTime, getCurrentTime)
import Katip (LogEnv)

import Ecluse.Composition.Sizing (newPooledManager)
import Ecluse.Composition.Validate (VettedMount (vmAdapter, vmMount))
import Ecluse.Config (Mount (mountPolicy, mountRegistries), MountRegistries (regPublicUpstream))
import Ecluse.Core.BuildIdentity (identityManagerSettings)
import Ecluse.Core.Deadline (Deadlines)
import Ecluse.Core.Fault.Http (typedTlsManagerSettings)
import Ecluse.Core.Registry.Adapter.Capability (AdapterMaintenance (maintenanceYanks), AdapterMetadata (metadataRead), YankSource (YankFlags, YankListing))
import Ecluse.Core.Registry.Adapter.Types (RegistryAdapter (adapterMaintenance, adapterMetadata))
import Ecluse.Core.Registry.Exchange.Types (ExchangeClient (ExchangeClient), untracedExchange)
import Ecluse.Core.Registry.Metadata (MetadataClient (fetchFullManifest))
import Ecluse.Core.Registry.Origin (anonymousOrigin, controlPublicOrigin, originClientOf)
import Ecluse.Core.Registry.Public (PublicControl, newPublicControl)
import Ecluse.Core.Registry.Request (mkBaseRequest)
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamEvidence, documentEvidence, readsUpstreamAvailability, recheckedEvery, yankListEvidence)
import Ecluse.Core.Rules.Types (PrecededRule (prRule), revocationRules)
import Ecluse.Core.Security.Limits (Limits)
import Ecluse.Core.Server.Metadata (ecosystemMetadataReads, uncachedPublicMetadataClient)
import Ecluse.Core.Telemetry.Record (MetricsPort (mpUpstreamRequest))
import Ecluse.Core.Telemetry.Span (TracingPort)
import Ecluse.Core.Telemetry.Upstream (PublicReadKind (DredgerEvidence))
import Ecluse.Runtime.Env (reportCooldown)
import Ecluse.Runtime.Telemetry.Reporters (DeferredMetrics, deferredUpstreamMetrics)

-- | What every opted-in mount's public reads share: one connection pool and one cooldown.
data UpstreamReads = UpstreamReads
    { urClient :: ExchangeClient
    , urControl :: PublicControl
    , urMetrics :: MetricsPort
    , urTracing :: TracingPort
    , urLimits :: Limits
    , urWait :: NominalDiffTime -> IO ()
    -- ^ How a read waits out a refusal, injected so a spec waits for nothing.
    , urRecheck :: NominalDiffTime
    -- ^ How long a full recheck of the registry's documents lasts before the next one is due.
    }

{- | The shared half of the Dredger's public reads. The request counters reach the instruments the
role installs once it starts, and a cooldown the public registry asks for is logged as a serving
role logs one.
-}
newUpstreamReads :: LogEnv -> TracingPort -> Deadlines -> (NominalDiffTime -> IO ()) -> NominalDiffTime -> ByteString -> DeferredMetrics -> Limits -> IO UpstreamReads
newUpstreamReads logEnv tracing deadlines wait recheck userAgent deferred limits = do
    manager <- newPooledManager upstreamConnections (identityManagerSettings userAgent typedTlsManagerSettings)
    control <- newPublicControl (mpUpstreamRequest metrics) (reportCooldown logEnv)
    pure
        UpstreamReads
            { urClient = ExchangeClient manager deadlines untracedExchange
            , urControl = control
            , urMetrics = metrics
            , urTracing = tracing
            , urLimits = limits
            , urWait = wait
            , urRecheck = recheck
            }
  where
    metrics = deferredUpstreamMetrics deferred

-- The sweep reads one package at a time, so the pool holds what one in-flight read needs.
upstreamConnections :: Int
upstreamConnections = 2

{- | The mount's public evidence, or 'Nothing' when no availability deny reaches revocation there. A
mount that did not opt in never asks the public registry anything. One list costs one read, so only
the per-package documents wait out the recheck interval.
-}
upstreamEvidenceFor :: UpstreamReads -> VettedMount -> IO (Maybe UpstreamEvidence)
upstreamEvidenceFor shared vetted
    | not (readsUpstreamAvailability (map prRule (revocationRules (mountPolicy mount)))) = pure Nothing
    | otherwise =
        Just <$> case maintenanceYanks (adapterMaintenance (vmAdapter vetted)) of
            YankFlags -> recheckedEvery (urRecheck shared) getCurrentTime (documentEvidence (urWait shared) (fetchFullManifest client))
            YankListing readList -> pure (yankListEvidence (urWait shared) (readList (urTracing shared) (originClientOf origin)) (fetchFullManifest client))
  where
    mount = vmMount vetted
    origin =
        controlPublicOrigin (urControl shared) (Just DredgerEvidence) $
            anonymousOrigin (urLimits shared) (urClient shared) (mkBaseRequest (regPublicUpstream (mountRegistries mount)))
    client =
        uncachedPublicMetadataClient $
            ecosystemMetadataReads
                (metadataRead (adapterMetadata (vmAdapter vetted)))
                (urTracing shared)
                (urMetrics shared)
                (\_ _ -> pass)
                (\_ _ -> pass)
                (const pass)
                origin
