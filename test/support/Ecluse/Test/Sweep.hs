-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Driving the mirror sweep from a spec: recording ports, a mount over a fake store, and the
pacing a case varies one field of. Nothing here decides anything, so a case reads as the store
it seeded and the lines and counts that came back.
-}
module Ecluse.Test.Sweep (
    -- * Recording ports
    RecordedSweep (..),
    recordingPorts,
    recordingPortsUnder,
    deletingReport,
    previewingReport,

    -- * What a cycle runs over
    testPacing,
    testMount,
    previewMount,
    withPrivateCache,
    walkAnswering,
) where

import Data.Time (NominalDiffTime, UTCTime (UTCTime), fromGregorian)

import Ecluse.Core.Cve.Types (DbEtag)
import Ecluse.Core.Ecosystem (Ecosystem (Npm))
import Ecluse.Core.Package (PackageName)
import Ecluse.Core.Registry.Adapter (adapterProjectName)
import Ecluse.Core.Registry.Maintenance (
    StoreFacts (factBackend),
    StoreMaintenance,
    StoreObservation (obEnumerateVersions, obFacts, obListPackagesIn),
 )
import Ecluse.Core.Registry.Maintenance.Budget (
    BudgetPort (budgetClose),
    CycleCost (ccRequests),
    QuotaScope,
    RequestGate,
    RequestTally,
    newBudgetMeter,
 )
import Ecluse.Core.Registry.Npm.Adapter (npmAdapter)
import Ecluse.Core.Registry.Sweep.Types (
    SweepAudit (SweepAudit, auditError, auditInfo, auditWarn),
    SweepCache (scObserve),
    SweepMount (..),
    SweepPacing (SweepPacing, swpBudgetFraction, swpChunkPause, swpChunkSize, swpCyclePause, swpCycleWindow, swpDeletionCap, swpShape),
    SweepPorts (SweepPorts, sweepAdvisoryEtag, sweepAudit, sweepBudget, sweepDelay, sweepMetrics, sweepNow, sweepReport, sweepTarget),
    SweepReport (SweepReport, reportCapHalts, reportOpening, reportRemoval),
    SweepShape (SweepCandidates),
    SweepStore (ssPrivate),
    deletingCache,
    pairedStore,
    previewCache,
 )
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamFacts, UpstreamWalk (UpstreamWalk, uwCompleted, uwOutpaces, uwRead, uwSettled, uwUnread, uwVisits))
import Ecluse.Core.Rules (PreparedRule)
import Ecluse.Core.Rules.Types (Rule)
import Ecluse.Core.Security (Limits (maxVersionCount), defaultLimits)
import Ecluse.Core.Telemetry.Metrics (SweepResult (SweepDeleted, SweepWouldDelete), SweepTarget (..))
import Ecluse.Core.Telemetry.Record (DredgerMetricsPort (DredgerMetricsPort, dmpSweptVersion))
import Ecluse.Test.Rules (inertRuleDeps)

-- | The ports a case drives the sweep through, beside the readers for what they recorded.
data RecordedSweep = RecordedSweep
    { recPorts :: SweepPorts
    , recInfo :: IO [Text]
    -- ^ The routine lines, oldest first.
    , recErrors :: IO [Text]
    -- ^ The lines an operator must act on, oldest first.
    , recResults :: IO [SweepResult]
    -- ^ Every disposition the sweep counted, in the order it counted them.
    , recTargetResults :: IO [(SweepTarget, SweepResult)]
    , recWarnings :: IO [Text]
    -- ^ The lines that may clear on their own, oldest first.
    , recDelays :: IO Int
    -- ^ How many times the sweep paused. The pause itself returns at once.
    , recGateFor :: QuotaScope -> RequestGate
    -- ^ The gate a case wraps a fake store's handle in, so its requests are counted.
    , recRequests :: IO (Map QuotaScope RequestTally)
    -- ^ What each capacity pool was asked for, read after the cycle closed its measurement.
    , recBudgetWaits :: IO [NominalDiffTime]
    -- ^ Every wait the request budget imposed, oldest first. The wait itself returns at once.
    }

{- | Ports that record instead of waiting: the delay returns immediately, the clock stands still,
and the advisory generation is whatever the case names.
-}
recordingPorts :: Maybe DbEtag -> IO RecordedSweep
recordingPorts = recordingPortsUnder deletingReport

-- | 'recordingPorts' over a chosen report, for a case about a preview's own counters.
recordingPortsUnder :: SweepReport -> Maybe DbEtag -> IO RecordedSweep
recordingPortsUnder report etag = do
    budgetWaits <- newIORef []
    (budget, gateFor) <- newBudgetMeter (\seconds -> modifyIORef' budgetWaits (seconds :))
    info <- newIORef []
    warnings <- newIORef []
    errors <- newIORef []
    results <- newIORef []
    targetResults <- newIORef []
    delays <- newIORef (0 :: Int)
    let push ref line = modifyIORef' ref (line :)
    pure
        RecordedSweep
            { recPorts =
                SweepPorts
                    { sweepNow = pure epoch
                    , sweepAdvisoryEtag = const (pure etag)
                    , sweepDelay = const (modifyIORef' delays (+ 1))
                    , sweepTarget = SweepMirror
                    , sweepMetrics = DredgerMetricsPort{dmpSweptVersion = \target result -> push results result >> push targetResults (target, result)}
                    , sweepAudit =
                        SweepAudit{auditInfo = push info, auditWarn = push warnings, auditError = push errors}
                    , sweepReport = report
                    , sweepBudget = budget
                    }
            , recInfo = reverse <$> readIORef info
            , recTargetResults = reverse <$> readIORef targetResults
            , recWarnings = reverse <$> readIORef warnings
            , recErrors = reverse <$> readIORef errors
            , recResults = reverse <$> readIORef results
            , recDelays = readIORef delays
            , recGateFor = gateFor
            , recRequests = ccRequests <$> budgetClose budget
            , recBudgetWaits = reverse <$> readIORef budgetWaits
            }
  where
    -- A fixed instant: no rule a sweep case runs reads the clock for its verdict.
    epoch = UTCTime (fromGregorian 2026 1 1) 0

{- | Pacing wide enough that no case hits a limit it did not set: one chunk, no cap in practice,
and the candidate shape. A case overrides the one field it is about.
-}
testPacing :: SweepPacing
testPacing =
    SweepPacing
        { swpChunkSize = 100
        , swpChunkPause = 1
        , swpCyclePause = 60
        , swpCycleWindow = 180
        , swpBudgetFraction = Nothing
        , swpDeletionCap = 1000
        , swpShape = SweepCandidates
        }

{- | An npm mount over a fake store, as a run that deletes holds it: the rules a case prepared and
a belt that shields nothing. Override 'smFirstParty' for a case about the belt.
-}
testMount :: StoreMaintenance -> [PreparedRule] -> [Rule] -> SweepMount
testMount = mountOver . groupedStore . deletingCache

{- | The same mount as a preview holds it: the store's observing calls, and an execution that
counts. Nothing it carries can delete or record a walk marker.
-}
previewMount :: StoreObservation -> [PreparedRule] -> [Rule] -> SweepMount
previewMount = mountOver . groupedStore . previewCache

-- | The mount's own private cache, for a case about the two stores together.
withPrivateCache :: SweepCache -> SweepMount -> SweepMount
withPrivateCache cache mount = mount{smStore = (smStore mount){ssPrivate = cache}}

-- | A walk's public evidence that visits every stored name and answers each from a function.
walkAnswering :: (PackageName -> IO UpstreamFacts) -> UpstreamWalk
walkAnswering answer = UpstreamWalk{uwVisits = const True, uwRead = answer, uwUnread = Nothing, uwOutpaces = False, uwCompleted = pass, uwSettled = const pass}

{- A mount's store paired with a cache that holds nothing, so a case about the mirror alone reads
the counts and lines that store produced. It answers every other call as the mirror does. -}
groupedStore :: SweepCache -> SweepStore
groupedStore mirror = pairedStore (maxVersionCount defaultLimits) mirror (previewCache (holdingNothing (scObserve mirror)))

holdingNothing :: StoreObservation -> StoreObservation
holdingNothing mirror =
    mirror
        { obFacts = (obFacts mirror){factBackend = "empty private cache"}
        , obListPackagesIn = \_ -> pure Nothing
        , obEnumerateVersions = \_ -> pure (Right [])
        }

mountOver :: SweepStore -> [PreparedRule] -> [Rule] -> SweepMount
mountOver store rules configured =
    SweepMount
        { smEcosystem = Npm
        , smStore = store
        , smRules = rules
        , smConfigured = configured
        , smRuleDeps = inertRuleDeps
        , smProjectName = adapterProjectName npmAdapter
        , smFirstParty = const False
        , smUpstream = Nothing
        }

{- | The report a real run carries: a removal counts as a deletion, and reaching the cap stops the
cycle. A case about a preview builds its own through 'Ecluse.Dredger.Plan.sweepReportFor'.
-}
deletingReport :: SweepReport
deletingReport = SweepReport{reportRemoval = SweepDeleted, reportOpening = "deleting ", reportCapHalts = True}

{- | The report a preview carries: a removal counts under its own arm, and the cap only logs, so
the run reports the full reach a real one would have.
-}
previewingReport :: SweepReport
previewingReport =
    SweepReport{reportRemoval = SweepWouldDelete, reportOpening = "dry run, would delete ", reportCapHalts = False}
