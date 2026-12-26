-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Backend-neutral recording ports for the serve path, mirror worker, Dredger and advisory tasks.
Ports accept bounded labels and public request hosts from formed HTTP requests.
The application supplies telemetry implementations. Polled gauges remain outside these ports.
-}
module Ecluse.Core.Telemetry.Record (
    -- * The serve-path recording port
    MetricsPort (..),
    inertMetricsPort,

    -- * The worker recording port
    WorkerMetricsPort (..),

    -- * The mirror sweep recording port
    DredgerMetricsPort (..),

    -- * The advisory sync recording port
    AdvisorySyncMetricsPort (..),

    -- * The advisory compile recording port
    AdvisoryCompileMetricsPort (..),

    -- * Timing
    timedSeconds,
) where

import GHC.Clock (getMonotonicTime)

import Ecluse.Core.Ecosystem (Ecosystem)
import Ecluse.Core.Telemetry.Metrics (
    AdvisoryCompileResult,
    AdvisoryDropCause,
    AdvisorySyncResult,
    CacheResult,
    CacheStore,
    Cause,
    Decision,
    MirrorResult,
    ReasonClass,
    RelayAnomaly,
    RequestFaultCause,
    StatusClass,
    SweepResult,
    SweepTarget,
    Tier,
    Upstream,
 )
import Ecluse.Core.Telemetry.Upstream (ExchangeOutcome, PublicReadKind)

{- | The metric-recording port over a telemetry backend, one field per @ecluse.*@ signal.
Host labels name permitted public destinations. Other dimensions use bounded label types.
-}
data MetricsPort = MetricsPort
    { mpServeDecision :: Decision -> IO ()
    -- ^ Record one serve decision (@ecluse.serve.decision@): admit, deny, not found, or unavailable.
    , mpServeAdmissionInFlight :: Int -> IO ()
    -- ^ Record a change (+1 or -1) to in-flight metadata parses (@ecluse.serve.admission.in_flight@).
    , mpServeAdmissionQueued :: IO ()
    -- ^ Record one admission that waited for a slot (@ecluse.serve.admission.queued@).
    , mpServeAdmissionShed :: IO ()
    -- ^ Record one request refused for lack of a serve slot (@ecluse.serve.admission.shed@).
    , mpMemoryAdmissionQueued :: IO ()
    -- ^ Record one request that waited for its memory entry step (@ecluse.serve.admission.memory.queued@).
    , mpMemoryAdmissionShed :: IO ()
    -- ^ Record one request shed at the memory door (@ecluse.serve.admission.memory.shed@).
    , mpMemoryAdmissionPause :: IO ()
    -- ^ Record one started request pausing for memory (@ecluse.serve.admission.memory.pauses@).
    , mpMemoryAdmissionOverdraw :: IO ()
    -- ^ Record one step taken past the memory budget (@ecluse.serve.admission.memory.overdraws@).
    , mpOverflowAdmitted :: IO ()
    -- ^ Record one queued request that got a place (@ecluse.serve.admission.overflow.admitted@).
    , mpOverflowShed :: IO ()
    -- ^ Record one queued request refused after the wait (@ecluse.serve.admission.overflow.shed@).
    , mpOverflowFull :: IO ()
    -- ^ Record one request refused at once at a full queue (@ecluse.serve.admission.overflow.full@).
    , mpPublishBodyInFlightBytes :: Int -> IO ()
    {- ^ Record a change in the bytes held for buffered publish bodies, the reserved weight
    signed (@ecluse.publish.body.in_flight_bytes@).
    -}
    , mpPublishBodyShed :: IO ()
    -- ^ Record one publish shed at the body-byte budget (@ecluse.publish.body.shed@).
    , mpMergeDivergence :: IO ()
    {- ^ Record one cross-upstream integrity divergence in the packument merge, once per
    contradicting version (@ecluse.registry.merge.divergence@).
    -}
    , mpRuleDenial :: Maybe Text -> ReasonClass -> IO ()
    {- ^ Record one rule denial (@ecluse.rule.denials@) by reason class and, for a policy
    denial, the deciding rule. A non-policy refusal carries no rule.
    -}
    , mpRuleEvalDuration :: Tier -> Double -> IO ()
    -- ^ Record a rule-evaluation latency sample (@ecluse.rule.eval.duration@) by tier.
    , mpRuleEffectfulFailure :: Cause -> IO ()
    -- ^ Record one effectful-rule failure (@ecluse.rule.effectful.failures@) by cause.
    , mpUpstreamRequest :: Text -> PublicReadKind -> ExchangeOutcome -> IO ()
    -- ^ Record one public HTTP attempt by formed host, request kind, and raw outcome.
    , mpUpstreamFetch :: Upstream -> StatusClass -> Double -> IO ()
    -- ^ Record an upstream metadata-fetch latency sample (@ecluse.upstream.fetch.duration@).
    , mpUpstreamFetchError :: Upstream -> Cause -> IO ()
    -- ^ Record one failed upstream metadata or file read (@ecluse.upstream.fetch.errors@).
    , mpCacheRequest :: CacheResult -> IO ()
    -- ^ Full-store requests (@ecluse.metadata_cache.requests@).
    , mpVersionCacheRequest :: CacheResult -> IO ()
    -- ^ Selected-version requests (@ecluse.metadata_cache.version.requests@).
    , mpAssembledCacheRequest :: CacheResult -> IO ()
    -- ^ Assembled-response requests (@ecluse.metadata_cache.assembled.requests@).
    , mpDirectoryCacheRequest :: CacheResult -> IO ()
    -- ^ Public RubyGems directory requests (@ecluse.metadata_cache.requests@ with @store=directory@).
    , mpCacheRefused :: CacheStore -> IO ()
    -- ^ Capacity refusals and backend failures (@ecluse.metadata_cache.refused@).
    , mpCacheEntries :: Int -> IO ()
    -- ^ Record the metadata cache's current occupancy (@ecluse.metadata_cache.entries@).
    , mpCacheResidentBytes :: Int -> IO ()
    -- ^ The full-packument cache's resident bytes (@ecluse.metadata_cache.resident_bytes@).
    , mpVersionCacheResidentBytes :: Int -> IO ()
    -- ^ The single-version cache's bytes (@ecluse.metadata_cache.version.resident_bytes@).
    , mpAssembledCacheResidentBytes :: Int -> IO ()
    -- ^ The assembled store's bytes (@ecluse.metadata_cache.assembled.resident_bytes@).
    , mpDirectoryCacheResidentBytes :: Int -> IO ()
    -- ^ The directory store's bytes (@ecluse.metadata_cache.resident_bytes@ with @store=directory@).
    , mpPublicRelayAnomaly :: RelayAnomaly -> IO ()
    {- ^ Record one public artifact relay that did not carry the admitted artifact
    (@ecluse.serve.relay.anomalies@). Steady state is zero.
    -}
    , mpRequestPerimeterFault :: RequestFaultCause -> IO ()
    -- ^ Record one pre-commit handler escape the perimeter answered (@ecluse.serve.perimeter.faults@).
    , mpMirrorEnqueued :: IO ()
    {- ^ Record one mirror job accepted for enqueue (@ecluse.mirror.enqueued@): the serve
    path's hand-off to the buffer, not the backend write.
    -}
    , mpMirrorEnqueueFailure :: IO ()
    {- ^ Record one mirror enqueue failure (@ecluse.mirror.enqueue.failures@): a refused
    hand-off or a failed backend delivery.
    -}
    }

-- | A port that records nothing, for a role that reads upstream but serves no request.
inertMetricsPort :: MetricsPort
inertMetricsPort =
    MetricsPort
        { mpServeDecision = const pass
        , mpServeAdmissionInFlight = const pass
        , mpServeAdmissionQueued = pass
        , mpPublishBodyInFlightBytes = const pass
        , mpPublishBodyShed = pass
        , mpServeAdmissionShed = pass
        , mpMemoryAdmissionQueued = pass
        , mpMemoryAdmissionShed = pass
        , mpMemoryAdmissionPause = pass
        , mpMemoryAdmissionOverdraw = pass
        , mpOverflowAdmitted = pass
        , mpOverflowShed = pass
        , mpOverflowFull = pass
        , mpMergeDivergence = pass
        , mpRuleDenial = \_ _ -> pass
        , mpRuleEvalDuration = \_ _ -> pass
        , mpRuleEffectfulFailure = const pass
        , mpUpstreamFetch = \_ _ _ -> pass
        , mpUpstreamRequest = \_ _ _ -> pass
        , mpUpstreamFetchError = \_ _ -> pass
        , mpCacheRequest = const pass
        , mpVersionCacheRequest = const pass
        , mpAssembledCacheRequest = const pass
        , mpDirectoryCacheRequest = const pass
        , mpCacheRefused = const pass
        , mpCacheEntries = const pass
        , mpCacheResidentBytes = const pass
        , mpVersionCacheResidentBytes = const pass
        , mpAssembledCacheResidentBytes = const pass
        , mpDirectoryCacheResidentBytes = const pass
        , mpMirrorEnqueued = pass
        , mpPublicRelayAnomaly = const pass
        , mpRequestPerimeterFault = const pass
        , mpMirrorEnqueueFailure = pass
        }

{- | The mirror worker's metric-recording port: the worker analogue of 'MetricsPort'. The two
consumers share no field. @Ecluse.Runtime.Telemetry.Instruments@ supplies the OTel implementation.
-}
data WorkerMetricsPort = WorkerMetricsPort
    { wmpMirrorJobProcessed :: MirrorResult -> IO ()
    -- ^ Record one processed mirror job by its terminal result (@ecluse.mirror.jobs.processed@).
    , wmpMirrorPublishDuration :: Double -> IO ()
    -- ^ Record one mirror publish-latency sample (@ecluse.mirror.publish.duration@).
    }

{- | The mirror sweep's metric-recording port, recorded by "Ecluse.Core.Registry.Sweep". The
package and version a disposition concerns ride the sweep's own audit line, never a label.
-}
newtype DredgerMetricsPort = DredgerMetricsPort
    { dmpSweptVersion :: SweepTarget -> SweepResult -> IO ()
    {- ^ Record one disposition of one examined version (@ecluse.dredger.versions@). A version
    counts once as examined and once under what the sweep did with it.
    -}
    }

{- | The advisory sync task's metric-recording port, recorded by the sync loop in
@Ecluse.Runtime.Cve.Sync@. Ecosystem and result are the only labels, so the series stays bounded.
-}
data AdvisorySyncMetricsPort = AdvisorySyncMetricsPort
    { asmpSyncAttempt :: Ecosystem -> AdvisorySyncResult -> IO ()
    -- ^ Record one advisory sync attempt (@ecluse.advisory.sync.attempts@) by ecosystem and result.
    , asmpSyncDuration :: Ecosystem -> AdvisorySyncResult -> Double -> IO ()
    -- ^ Record one sync attempt's latency in seconds (@ecluse.advisory.sync.duration@).
    }

{- | The Pilot compile's metric-recording port. One port is bound to one ecosystem, so no
field carries the ecosystem the compile holds as free text.
-}
data AdvisoryCompileMetricsPort = AdvisoryCompileMetricsPort
    { acmpCompileAccepted :: Int -> IO ()
    -- ^ The entries one compile pass accepted (@ecluse.advisory.compile.accepted@).
    , acmpCompileDropped :: AdvisoryDropCause -> Int -> IO ()
    {- ^ The entries one pass dropped for a cause (@ecluse.advisory.compile.dropped@). A pass
    with no drops records zero, so the series exists before the first drop.
    -}
    , acmpCompileRun :: AdvisoryCompileResult -> IO ()
    -- ^ Record how one compile pass concluded (@ecluse.advisory.compile.runs@).
    }

{- | Run an action and return its result with the elapsed seconds. It measures on the monotonic
clock, so a system-clock step never yields a negative or absurd duration.
-}
timedSeconds :: (MonadIO m) => m a -> m (a, Double)
timedSeconds action = do
    start <- liftIO getMonotonicTime
    result <- action
    end <- liftIO getMonotonicTime
    pure (result, end - start)
