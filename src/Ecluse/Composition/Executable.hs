-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Resolve environment-dependent boot refusals and construct an 'ExecutablePlan' for each role.
Configuration checks stop at 'BootPlan'. Listener failures remain runtime faults for supervision.
-}
module Ecluse.Composition.Executable (
    ExecutablePlan (epBootPlan, epRoleWiring),
    RoleWiring (..),
    MirrorWiring (mwRole, mwBootWiring, mwCveSync, mwQueue, mwDeferredMetrics),
    PrunerWiring (pwBudget, pwCveSync, pwDeferredMetrics, pwMounts),
    BuildMirrorQueue,
    BuildCredentials,
    planExecutable,
) where

import Data.Time (getCurrentTime)
import Katip (LogEnv, Severity (WarningS), sl)
import Validation (Validation (Failure), eitherToValidation, validationToEither)

import Data.Map.Strict qualified as Map

import Ecluse.Composition (
    BootWiring,
    PublishBudget (PublishBudget, pbBodyBudget, pbMaxRequestBytes),
    ResolveAdapter,
    WiringPorts (WiringPorts, wpBuildCredentials, wpClock, wpReporters, wpResolveAdapter, wpRuleDeps),
    resolveBootWiring,
 )
import Ecluse.Composition.BootError (
    Advisory,
    BootError (AdvisorySyncUnavailable, MirrorQueueUnavailable, PilotWithoutEcosystem, StoreMaintenanceUnavailable),
    StoreMaintenanceReason (PrivateCacheUnavailable),
    refuseOnThrow,
 )
import Ecluse.Composition.Credential (BuildCredentials, CredentialTarget (..), mirrorBackends, noCredentialProviders, providerLabel)
import Ecluse.Composition.Maintenance (BudgetPorts (BudgetPorts, bpGateFor, bpNominalPace, bpOverrides), BuildUpstreamProbe, StoreBuilds (sbDeleting, sbObserving, sbProbing), StorePorts, planStoreMaintenance, planStoreMaintenanceFor, readUpstreamSafety)
import Ecluse.Composition.Maintenance.Plan (ClearedBackend (cbUrl))
import Ecluse.Composition.MemoryPlan (
    MemoryPlan (mpMaxRequestBytes, mpPublishTenant, mpQueueMemoryMaxDepth),
    PublishTenant (ptAggregateBytes),
 )
import Ecluse.Composition.MirrorQueue (
    MirrorQueuePlan,
    MirrorRuntimePlan (MirrorWith, NoMirroring),
 )
import Ecluse.Composition.MirrorRole (mirrorMintPlan)
import Ecluse.Composition.Plan (
    BootPlan (bpLimits, bpMemoryPlan, bpMirrorRuntime, bpRole, bpS3Endpoint, bpValidated),
 )
import Ecluse.Composition.Types (
    BootRole (BootMirrorPipeline, BootStorePreview, BootStorePruner, BootWithoutPipeline),
    MirrorRole (MirrorOnly, ServeAndMirror, ServeOnly),
 )
import Ecluse.Composition.Upstream (UpstreamReads, newUpstreamReads, upstreamEvidenceFor)
import Ecluse.Composition.Validate (
    ValidatedPlan (vpMirrorStores, vpMounts, vpPrivateCaches, vpSettings),
    VettedMount (vmAdapter, vmConfig, vmEcosystem, vmMount),
 )
import Ecluse.Config (AppConfig (cfgAdvisories, cfgDredger, cfgEgress), DredgerSettings (drgChunkPause, drgChunkSize, drgQuotaOverrides, drgWithdrawalCheckInterval), EgressSettings (egrOperatorContact), Mount (mountPolicy), MountConfig (mntFirstParty, mntPrivateUpstream), PrivateEndpoint, StoreTag, mountAdvisoryAge, mountDatabaseRequirement, mountEpssRequirement, storeTagName)
import Ecluse.Core.BuildIdentity (renderUserAgent)
import Ecluse.Core.Clock (waitSeconds)
import Ecluse.Core.Credential.Refresh (CredentialReporters (CredentialReporters, crBreakerReporter, crMintFailed, crRefreshReporter))
import Ecluse.Core.Deadline (Deadlines)
import Ecluse.Core.Ecosystem (Ecosystem)
import Ecluse.Core.Fault (boundedDetail)
import Ecluse.Core.Fault.Http (displayFaultT)
import Ecluse.Core.Package (PackageName)
import Ecluse.Core.Queue (MirrorQueue, noMirrorQueue)
import Ecluse.Core.Registry.Adapter (adapterProjectName)
import Ecluse.Core.Registry.Adapter.Capability (ProjectName)
import Ecluse.Core.Registry.FirstParty (firstPartyName)
import Ecluse.Core.Registry.Maintenance (StoreFacts (factBackend), StoreObservation (obFacts, obProbeUpstream))
import Ecluse.Core.Registry.Maintenance.Budget (BudgetPort, QuotaScope, RequestGate, newBudgetMeter)
import Ecluse.Core.Registry.Sweep.Pacing (nominalPackagePace)
import Ecluse.Core.Registry.Sweep.Types (SweepCache (..), SweepMount (..), SweepStore, deletingCache, pairedStore, previewCache)
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamEvidence)
import Ecluse.Core.Rules (PreparedRule, RuleDeps, prepare)
import Ecluse.Core.Rules.Types (PrecededRule (prRule), Rule, revocationRules)
import Ecluse.Core.Security (Limits (maxVersionCount))
import Ecluse.Core.Security.Egress (registryUrlText)
import Ecluse.Core.Server.Admission.Bytes (newByteAdmission)
import Ecluse.Core.Telemetry.Metrics (BreakerSource (CredentialMint, EffectfulRule))
import Ecluse.Core.Telemetry.Span (TracingPort)
import Ecluse.Cve.Sync (AdvisoryNeed (AdvisoryNeed, anDatabase, anEcosystem, anEpss, anMaxAge), CveSyncHandle, cveRuleDepsFor, katipOutageReporter, planCveSync)
import Ecluse.Pilot.Plan (ExportLoopPlan, ExportTarget (ExportTarget, etEcosystem, etEpss), exportLoopPlan)
import Ecluse.Runtime.Aws.Identity (logRefreshFaults)
import Ecluse.Runtime.Log (logLine, moduleField)
import Ecluse.Runtime.Telemetry.Reporters (
    DeferredMetrics,
    deferredBreakerReporter,
    deferredRefreshReporter,
    newDeferredMetrics,
 )

{- | The boot's post-gating artefact: the cleared plan, and the wiring only a live environment
could settle. 'planExecutable' is its one producer, so a role cannot assemble an unvetted one.
-}
data ExecutablePlan = ExecutablePlan
    { epBootPlan :: BootPlan
    -- ^ The config-decidable plan every decision below was planned against.
    , epRoleWiring :: RoleWiring
    -- ^ What the booting role's own arm of this phase settled.
    }

{- | What each role's arm settled. A role starts from its own arm, so wiring one role's boot
planned cannot reach another role's runtime.
-}
data RoleWiring
    = -- | @ecluse proxy@, @ecluse proxy --no-worker@ and @ecluse mirror@.
      MirrorPipelineWiring MirrorWiring
    | -- | @ecluse dredger@: the stores it sweeps, and what decides for each of them.
      StorePrunerWiring PrunerWiring
    | -- | @ecluse pilot@: the export loop the advisory settings and the vetted mounts name.
      PilotWiring ExportLoopPlan

-- | What a mirror-pipeline role's arm settled, and all "Ecluse.Service" assembles its runtime from.
data MirrorWiring = MirrorWiring
    { mwRole :: MirrorRole
    -- ^ The pipeline half the plan vetted, so the severities it cleared and the runtime agree.
    , mwBootWiring :: BootWiring
    -- ^ The mounts the front door serves, and the publish targets the worker writes through.
    , mwCveSync :: Map Ecosystem CveSyncHandle
    -- ^ One advisory-sync handle per mount ecosystem, empty where no advisory store is configured.
    , mwQueue :: MirrorQueue
    -- ^ The mirror-queue backend the plan selected, inert where no mount mirrors.
    , mwDeferredMetrics :: DeferredMetrics
    {- ^ The metric handle the credential providers and the rule breakers already record through.
    The assembly makes those recordings live once the instruments exist.
    -}
    }

{- | What the store pruner's arm settled: one sweepable mount per cleared store, and the advisory
sync the sweep's rules read. "Ecluse.Dredger" assembles the whole role from it.
-}
data PrunerWiring = PrunerWiring
    { pwMounts :: [SweepMount]
    {- ^ One entry per store the pass cleared, carrying its maintenance handle, its own prepared
    rule set, and the shared first-party predicate its belt reads.
    -}
    , pwCveSync :: Map Ecosystem CveSyncHandle
    -- ^ One advisory-sync handle per mount ecosystem, empty where no advisory store is configured.
    , pwDeferredMetrics :: DeferredMetrics
    {- ^ The metric handle the credential providers and the sweep's rule breakers already record
    through. The role makes those recordings live once the instruments exist.
    -}
    , pwBudget :: BudgetPort
    {- ^ The cycle's end of the request budget every store handle above was built against, so the
    sweep reads what a cycle cost and installs the next one's rate.
    -}
    }

{- | How a boot builds the selected mirror-queue backend. Injected, as the adapter resolver is,
so a spec can drive this phase's refusals without reaching a cloud.
-}
type BuildMirrorQueue = LogEnv -> Int -> MirrorQueuePlan -> IO MirrorQueue

{- How the booting role builds one store's halves as the sweep holds them. Both Dredger roles plan
through the one arm below and differ only in which of 'StoreBuilds' they ran. -}
type BuildSweepCache = StorePorts -> Limits -> ClearedBackend -> IO SweepCache

{- | Plan the runtime the cleared plan's role starts, or report every refusal only a live
environment can settle. Each role has one arm here, and a refusal is spent once for all of them.
-}
planExecutable ::
    LogEnv ->
    TracingPort ->
    Deadlines ->
    ResolveAdapter ->
    BuildMirrorQueue ->
    BuildCredentials ->
    StoreBuilds ->
    BootPlan ->
    IO ([Advisory], Either [BootError] ExecutablePlan)
planExecutable logEnv tracing deadlines resolveAdapter buildQueue buildCredentials builds bootPlan = case bpRole bootPlan of
    BootMirrorPipeline role -> do
        (advisories, probed) <- probeServedUpstreams (sbProbing builds) role bootPlan
        wiring <- planMirrorWiring logEnv deadlines resolveAdapter buildQueue buildCredentials role bootPlan
        pure (advisories, accumulate probed (executablePlan . MirrorPipelineWiring <$> wiring))
    BootStorePruner -> prunerArm (deleting (sbDeleting builds))
    BootStorePreview -> prunerArm (previewing (sbObserving builds))
    BootWithoutPipeline -> pure ([], executablePlan . PilotWiring <$> pilotExportPlan (bpValidated bootPlan))
  where
    executablePlan wiring = ExecutablePlan{epBootPlan = bootPlan, epRoleWiring = wiring}

    prunerArm build =
        second (fmap (executablePlan . StorePrunerWiring))
            <$> planPrunerWiring logEnv tracing deadlines buildCredentials build bootPlan

    deleting build ports limits cleared = deletingCache <$> build ports limits cleared
    previewing build ports limits cleared = previewCache <$> build ports limits cleared

-- The probe's refusals join the arm's own, so one launch reports every one of them.
accumulate :: Either [BootError] () -> Either [BootError] a -> Either [BootError] a
accumulate probed outcome = validationToEither (eitherToValidation outcome <* eitherToValidation probed)

{- The proxy serves private content from every mount's private upstream, so it asks each backend
whether public content can reach a client through it. The worker reads no private upstream. -}
probeServedUpstreams :: BuildUpstreamProbe -> MirrorRole -> BootPlan -> IO ([Advisory], Either [BootError] ())
probeServedUpstreams buildProbe role bootPlan
    | servesClients role = readUpstreamSafety [(eco, buildProbe eco endpoint) | (eco, endpoint) <- privateUpstreams bootPlan]
    | otherwise = pure ([], Right ())

-- Which halves of the mirror pipeline answer a client from the private upstream.
servesClients :: MirrorRole -> Bool
servesClients = \case
    ServeAndMirror -> True
    ServeOnly -> True
    MirrorOnly -> False

-- Each vetted mount's private upstream, in ascending ecosystem order, absent where none is declared.
privateUpstreams :: BootPlan -> [(Ecosystem, PrivateEndpoint)]
privateUpstreams bootPlan =
    [ (vmEcosystem vetted, endpoint)
    | vetted <- vpMounts (bpValidated bootPlan)
    , Just endpoint <- [mntPrivateUpstream (vmConfig vetted)]
    ]

{- Both store roles ask the private handles they hold, rather than building a second client for
each, and both read the answer the way a serving role does. -}
probeHeldCaches :: Map Ecosystem SweepCache -> IO ([Advisory], Either [BootError] ())
probeHeldCaches caches =
    readUpstreamSafety [(eco, obProbeUpstream (scObserve cache)) | (eco, cache) <- Map.toAscList caches]

{- The store roles' shared arm: the advisory sync their rules read, the credential their stores
answer to, and one store per cleared target. All three refusable steps accumulate. -}
planPrunerWiring :: LogEnv -> TracingPort -> Deadlines -> BuildCredentials -> BuildSweepCache -> BootPlan -> IO ([Advisory], Either [BootError] PrunerWiring)
planPrunerWiring logEnv tracing deadlines buildCredentials buildStore bootPlan = do
    deferredMetrics <- newDeferredMetrics getCurrentTime
    cveSync <- planAdvisorySync logEnv bootPlan
    credentials <- buildCredentials (credentialReportersOver logEnv deferredMetrics) credentialBackends
    (budgetPort, gateFor) <- newBudgetMeter waitSeconds
    let budget = budgetPortsFor dredger gateFor
    stores <-
        planStoreMaintenance
            buildStore
            (logRefreshFaults logEnv)
            tracing
            deadlines
            renderedAgent
            budget
            (fromRight noCredentialProviders credentials)
            (bpLimits bootPlan)
            (vpMirrorStores validated)
    caches <-
        planStoreMaintenanceFor
            PrivateCacheCredential
            buildStore
            (logRefreshFaults logEnv)
            tracing
            deadlines
            renderedAgent
            budget
            (fromRight noCredentialProviders credentials)
            (bpLimits bootPlan)
            (Map.map snd (vpPrivateCaches validated))
    -- A refused sync leaves the rules abstaining, so the policies below still prepare and still
    -- report. The accumulation then discards them along with the sync.
    let ruleDepsFor =
            cveRuleDepsFor
                (fromRight mempty cveSync)
                (deferredBreakerReporter deferredMetrics EffectfulRule)
                (katipOutageReporter logEnv)
        heldCaches = fromRight mempty caches
    upstream <- newUpstreamReads logEnv tracing deadlines waitSeconds (drgWithdrawalCheckInterval dredger) renderedAgent deferredMetrics (bpLimits bootPlan)
    policies <- Map.fromList <$> traverse (sweepPolicyFor ruleDepsFor upstream) (vpMounts validated)
    (advisories, probed) <- probeHeldCaches heldCaches
    pure . (advisories,) . validationToEither $
        prunerWiringFrom deferredMetrics budgetPort policies
            <$> eitherToValidation cveSync
            <* eitherToValidation credentials
            <*> eitherToValidation (stores >>= pairStoresWithCaches validated (bpLimits bootPlan) heldCaches)
            <* eitherToValidation caches
            <* eitherToValidation probed
  where
    validated = bpValidated bootPlan
    renderedAgent = renderUserAgent (egrOperatorContact (cfgEgress (vpSettings validated)))
    dredger = cfgDredger (vpSettings validated)
    prunerMounts = map vmMount (vpMounts validated)
    credentialBackends =
        [((eco, MirrorCredential), backend) | (eco, backend) <- mirrorBackends prunerMounts]
            <> [((eco, PrivateCacheCredential), backend) | (eco, (Just backend, _)) <- Map.toAscList (vpPrivateCaches validated)]

-- What a sweep's requests are counted and paced through, over the pace its chunk size and pause imply.
budgetPortsFor :: DredgerSettings -> (QuotaScope -> RequestGate) -> BudgetPorts
budgetPortsFor dredger gateFor =
    BudgetPorts
        { bpGateFor = gateFor
        , bpOverrides = drgQuotaOverrides dredger
        , bpNominalPace = nominalPackagePace (drgChunkSize dredger) (drgChunkPause dredger)
        }

{- Every mirror store beside the cache it is swept with, under the bound they share. A mirrored
mount is vetted with its private cache, so a store with none here is a refusal, not a lone sweep. -}
pairStoresWithCaches ::
    ValidatedPlan ->
    Limits ->
    Map Ecosystem SweepCache ->
    Map Ecosystem SweepCache ->
    Either [BootError] (Map Ecosystem SweepStore)
pairStoresWithCaches validated limits caches =
    validationToEither . Map.traverseWithKey pairOne
  where
    pairOne eco mirror =
        maybe (Failure [unpaired eco]) pure $ do
            cache <- Map.lookup eco caches
            clearedCache <- snd <$> Map.lookup eco (vpPrivateCaches validated)
            clearedMirror <- Map.lookup eco (vpMirrorStores validated)
            pure $
                pairedStore
                    (maxVersionCount limits)
                    (labelCache "mirrorTarget" clearedMirror mirror)
                    (labelCache "privateUpstream" clearedCache cache)

    unpaired eco = StoreMaintenanceUnavailable eco (PrivateCacheUnavailable "no private cache was cleared to sweep beside this mirror target")

labelCache :: Text -> ClearedBackend -> SweepCache -> SweepCache
labelCache role backend cache = cache{scObserve = labelObservation role backend (scObserve cache)}

labelObservation :: Text -> ClearedBackend -> StoreObservation -> StoreObservation
labelObservation role backend observation =
    observation
        { obFacts = (obFacts observation){factBackend = role <> " " <> registryUrlText (cbUrl backend)}
        }

{- What decides for one mount's store: the mount's rules that apply at revocation, prepared as the
serve path prepares its, and the shared first-party predicate. A mount declaring no namespaces owns none. -}
sweepPolicyFor :: (Ecosystem -> RuleDeps) -> UpstreamReads -> VettedMount -> IO (Ecosystem, SweepPolicy)
sweepPolicyFor ruleDepsFor upstream vetted = do
    prepared <- prepare deps configured
    public <- upstreamEvidenceFor upstream vetted
    pure
        ( eco
        , SweepPolicy
            { spRules = prepared
            , spConfigured = map prRule configured
            , spDeps = deps
            , spProject = project
            , spFirstParty = firstParty
            , spUpstream = public
            }
        )
  where
    eco = vmEcosystem vetted
    deps = ruleDepsFor eco
    configured = revocationRules (mountPolicy (vmMount vetted))
    project = adapterProjectName (vmAdapter vetted)
    firstParty = maybe (const False) firstPartyName (mntFirstParty (vmConfig vetted))

{- One mount's half of a sweepable store. The configured rules ride beside the prepared ones,
because a prepared rule no longer carries the identity a deny names. -}
data SweepPolicy = SweepPolicy
    { spRules :: [PreparedRule]
    , spConfigured :: [Rule]
    , spDeps :: RuleDeps
    , spProject :: ProjectName
    , spFirstParty :: PackageName -> Bool
    , spUpstream :: Maybe UpstreamEvidence
    }

{- The artefact the arm yields. The join is on the ecosystem, and only a mount declaring a mirror
target reaches the store map, so a store with no policy cannot arise. -}
prunerWiringFrom ::
    DeferredMetrics ->
    BudgetPort ->
    Map Ecosystem SweepPolicy ->
    Map Ecosystem CveSyncHandle ->
    Map Ecosystem SweepStore ->
    PrunerWiring
prunerWiringFrom deferredMetrics budgetPort policies cveSync stores =
    PrunerWiring
        { pwMounts =
            [ SweepMount
                { smEcosystem = eco
                , smStore = store
                , smRules = spRules policy
                , smConfigured = spConfigured policy
                , smRuleDeps = spDeps policy
                , smProjectName = spProject policy
                , smFirstParty = spFirstParty policy
                , smUpstream = spUpstream policy
                }
            | (eco, store) <- Map.toAscList stores
            , Just policy <- [Map.lookup eco policies]
            ]
        , pwCveSync = cveSync
        , pwDeferredMetrics = deferredMetrics
        , pwBudget = budgetPort
        }

{- One artifact per vetted mount, under the EPSS requirement 'planAdvisorySync' gives its consumers.
A store with no mount leaves nothing to compile, and a role with no work refuses rather than idles. -}
pilotExportPlan :: ValidatedPlan -> Either [BootError] ExportLoopPlan
pilotExportPlan validated = maybeToRight [PilotWithoutEcosystem] (exportLoopPlan advisories targets)
  where
    advisories = cfgAdvisories (vpSettings validated)
    targets =
        [ ExportTarget{etEcosystem = vmEcosystem vetted, etEpss = mountEpssRequirement (vmMount vetted)}
        | vetted <- vpMounts validated
        ]

{- The mirror pipeline's arm: the advisory sync, the queue backend, and the mount wiring. The three
refusable steps accumulate, so one launch reports every one rather than the earliest alone. -}
planMirrorWiring :: LogEnv -> Deadlines -> ResolveAdapter -> BuildMirrorQueue -> BuildCredentials -> MirrorRole -> BootPlan -> IO (Either [BootError] MirrorWiring)
planMirrorWiring logEnv deadlines resolveAdapter buildQueue buildCredentials role bootPlan = do
    -- The metric instruments do not exist until the assembly builds the telemetry substrate. The
    -- credential providers minted below record through reporters 'installMetrics' makes live.
    deferredMetrics <- newDeferredMetrics getCurrentTime
    cveSync <- planAdvisorySync logEnv bootPlan
    publishBudget <- planPublishBudget deadlines memoryPlan
    queue <- planMirrorQueue buildQueue logEnv (mpQueueMemoryMaxDepth memoryPlan) (bpMirrorRuntime bootPlan)
    -- A refused sync leaves the rules abstaining, so the wiring below still builds and still
    -- reports what it refuses. The accumulation then discards it along with the sync.
    let ruleDeps =
            cveRuleDepsFor
                (fromRight mempty cveSync)
                (deferredBreakerReporter deferredMetrics EffectfulRule)
                (katipOutageReporter logEnv)
        ports =
            WiringPorts
                { wpReporters = credentialReportersOver logEnv deferredMetrics
                , wpBuildCredentials = buildCredentials
                , wpResolveAdapter = resolveAdapter
                , wpClock = getCurrentTime
                , wpRuleDeps = ruleDeps
                }
    -- The wiring reads the rule deps and the publish budget above, so it follows them rather than
    -- accumulating with them.
    wiring <- resolveBootWiring ports (mirrorMintPlan role) (bpLimits bootPlan) publishBudget validated
    pure . validationToEither $
        mirrorWiringFrom role deferredMetrics
            <$> eitherToValidation cveSync
            <*> eitherToValidation queue
            <*> eitherToValidation wiring
  where
    validated = bpValidated bootPlan
    memoryPlan = bpMemoryPlan bootPlan

-- The artefact the arm yields once its refusable steps cleared.
mirrorWiringFrom :: MirrorRole -> DeferredMetrics -> Map Ecosystem CveSyncHandle -> MirrorQueue -> BootWiring -> MirrorWiring
mirrorWiringFrom role deferredMetrics cveSync queue wiring =
    MirrorWiring
        { mwRole = role
        , mwBootWiring = wiring
        , mwCveSync = cveSync
        , mwQueue = queue
        , mwDeferredMetrics = deferredMetrics
        }

{- It creates the local data directory and discovers the advisory store's credentials, so an
environment that can do neither refuses here rather than at first sync. -}
planAdvisorySync :: LogEnv -> BootPlan -> IO (Either [BootError] (Map Ecosystem CveSyncHandle))
planAdvisorySync logEnv bootPlan =
    refuseOnThrow AdvisorySyncUnavailable $
        planCveSync logEnv (bpS3Endpoint bootPlan) settings requirements
  where
    validated = bpValidated bootPlan
    settings = vpSettings validated
    requirements =
        [ AdvisoryNeed
            { anEcosystem = vmEcosystem vetted
            , anMaxAge = mountAdvisoryAge (cfgAdvisories settings) mount
            , anEpss = mountEpssRequirement mount
            , anDatabase = mountDatabaseRequirement mount
            }
        | vetted <- vpMounts validated
        , let mount = vmMount vetted
        ]

{- Build the selected queue backend. It dials the provider to read the queue's redrive policy, so
an environment that cannot reach it refuses here rather than failing the running worker. -}
planMirrorQueue :: BuildMirrorQueue -> LogEnv -> Int -> MirrorRuntimePlan -> IO (Either [BootError] MirrorQueue)
planMirrorQueue buildQueue logEnv memoryDepth = \case
    -- Under NoMirroring nothing enqueues, so the inert queue is unreachable.
    NoMirroring -> pure (Right noMirrorQueue)
    MirrorWith queuePlan -> refuseOnThrow MirrorQueueUnavailable (buildQueue logEnv memoryDepth queuePlan)

{- One process-wide byte aggregate serves every publishing mount. It exists exactly when a
publication target is configured, the same predicate the plan's tenant derives from. -}
planPublishBudget :: Deadlines -> MemoryPlan -> IO (Maybe PublishBudget)
planPublishBudget deadlines memoryPlan =
    forM (mpPublishTenant memoryPlan) $ \tenant -> do
        bodyBudget <- newByteAdmission deadlines (ptAggregateBytes tenant)
        pure PublishBudget{pbBodyBudget = bodyBudget, pbMaxRequestBytes = mpMaxRequestBytes memoryPlan}

-- Where a store's credential provider records its mint breaker and refresh outcomes, and logs a failed refresh.
credentialReportersOver :: LogEnv -> DeferredMetrics -> Ecosystem -> StoreTag -> CredentialReporters
credentialReportersOver logEnv deferredMetrics credentialIdentity tag =
    CredentialReporters
        { crBreakerReporter = deferredBreakerReporter deferredMetrics CredentialMint
        , crRefreshReporter = deferredRefreshReporter deferredMetrics credentialIdentity (providerLabel tag)
        , crMintFailed = logMintFailure logEnv tag
        }

-- | Warn that a store's credential could not be renewed. The held token can still be valid, so this can come well before the first failed call.
logMintFailure :: LogEnv -> StoreTag -> SomeException -> IO ()
logMintFailure logEnv tag fault =
    logLine
        logEnv
        (moduleField "Ecluse.Core.Credential.Refresh" <> sl "provider" (storeTagName tag) <> sl "cause" (boundedDetail (displayFaultT fault)))
        WarningS
        "could not renew a registry credential; calls that need it fail once the current token expires"
