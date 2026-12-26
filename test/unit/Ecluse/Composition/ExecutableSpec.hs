-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Composition.ExecutableSpec (spec) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import UnliftIO.Exception (throwIO)

import Ecluse.Composition (
    BootWiring (bwBindings, bwPublishTargets),
    PublishTarget (ptEcosystem),
    ResolveAdapter,
 )
import Ecluse.Composition.BootError (
    Advisory (PrivateUpstreamUndecided),
    BootError (
        AdvisorySyncUnavailable,
        CodeArtifactMintFailed,
        MirrorQueueUnavailable,
        MissingAdapter,
        PilotWithoutEcosystem,
        PrivateUpstreamUnsafe,
        StoreMaintenanceUnavailable
    ),
    StoreMaintenanceReason (ClientBuildFailed, PrivateCacheUnavailable),
 )
import Ecluse.Composition.Credential (CredentialTarget (MirrorCredential, PrivateCacheCredential), initTargetCredentialProviders, noCredentialProviders)
import Ecluse.Composition.Executable (
    BuildCredentials,
    BuildMirrorQueue,
    ExecutablePlan (epBootPlan, epRoleWiring),
    MirrorWiring (mwBootWiring, mwCveSync, mwRole),
    PrunerWiring (pwCveSync, pwMounts),
    RoleWiring (MirrorPipelineWiring, PilotWiring, StorePrunerWiring),
    planExecutable,
 )
import Ecluse.Composition.Maintenance (StoreBuilds (StoreBuilds, sbDeleting, sbObserving, sbProbing), StorePorts (spCredential))
import Ecluse.Composition.Maintenance.Plan (ClearedBackend (cbUrl))
import Ecluse.Composition.Plan (BootPlan (bpRole))
import Ecluse.Composition.Support (NoCredentials (NoCredentials), clearedUrl, codeArtifactEnvVars, codeArtifactMirrorUrl, codeArtifactPypiCacheUrl, codeArtifactPypiMirrorUrl, expectConfig, expectPlanFor, noCeiling, overrideEnv, privateUpstreamUrl, pypiMirrorEnv, slotCredentials, staticEnvVars, twoStoreEnv, withObservablePrivate)
import Ecluse.Composition.Types (
    BootRole (BootMirrorPipeline, BootStorePreview, BootStorePruner, BootWithoutPipeline),
    MirrorRole (MirrorOnly, ServeAndMirror, ServeOnly),
 )
import Ecluse.Config (DeletionConsent (DeletionPermitted), StoreBackend (BackendCodeArtifact, BackendRegistry, BackendVerdaccio), StoreTag (TagCodeArtifact))
import Ecluse.Core.Credential (mintSecret, mkSecret, unSecret)
import Ecluse.Core.Credential.Refresh (CredentialReporters (crMintFailed))
import Ecluse.Core.Deadline (newDeadlines)
import Ecluse.Core.Ecosystem (Ecosystem (Npm, PyPI))
import Ecluse.Core.Osv.Schema (EpssRequirement (EpssOptional, EpssRequired))
import Ecluse.Core.Package (Availability (Deprecated), PackageDetails (pkgAvailability), PackageInfo (infoVersions))
import Ecluse.Core.Queue (noMirrorQueue)
import Ecluse.Core.Registry.Maintenance.Upstream (
    ExternalConnection (ExternalConnection),
    RepositoryName (RepositoryName),
    UndecidabilityReason (NoMechanism),
    UnsafeReason (ConfigurationEvidence),
    UpstreamSafety (Safe, Undecidable, Unsafe),
    noUpstreamMechanism,
 )
import Ecluse.Core.Registry.Metadata (Manifest (manifestInfo))
import Ecluse.Core.Registry.Sweep (sweepCycle)
import Ecluse.Core.Registry.Sweep.Outcome (CycleOutcome (outcomePrerequisites, outcomeTally), SweepTally (tallyDeleted))
import Ecluse.Core.Registry.Sweep.Types (SweepMount (smConfigured, smEcosystem, smRules, smUpstream))
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamEvidence (UpstreamEvidence), UpstreamFacts (UpstreamCurrent))
import Ecluse.Core.Rules (PreparedRule (prepName))
import Ecluse.Core.Rules.Types (ruleName)
import Ecluse.Core.Security.Egress (registryUrlText)
import Ecluse.Core.Server.Context (MountBinding (bindingPrefix))
import Ecluse.Core.Version (mkVersion)
import Ecluse.Cve.Sync (CveSyncHandle (csEnv))
import Ecluse.Pilot.Plan (ExportLoopPlan (ExportIdle, ExportTo), ExportTarget (etEcosystem, etEpss))
import Ecluse.Runtime.Credential.CodeArtifact (CodeArtifactConfig (CodeArtifactConfig, caDomain, caDomainOwner, caDurationSeconds, caRegion))
import Ecluse.Runtime.Cve.Sync (SyncEnv (syncEpssRequirement))
import Ecluse.Runtime.Maintenance.CodeArtifact.Decide (CodeArtifactStore (CodeArtifactStore, casDomain, casDomainOwner, casFormat, casRegion, casRepository), codeArtifactFormat)
import Ecluse.Service (mountBindingFor)
import Ecluse.Test.Env (withAmbientAws)
import Ecluse.Test.Log (captureJsonLog, newTestLogEnv)
import Ecluse.Test.Maintenance (FakeStore (fakeMaintenance, fakeObservation, readFakeContents), FakeStoreConfig (fakeUpstream), defaultFakeStoreConfig, newFakeStore, seededStoreConfig)
import Ecluse.Test.Package (npmVersion, sampleManifest, unscopedNpm)
import Ecluse.Test.Port (passthroughTracingPort)
import Ecluse.Test.Support (expectRight, expectRightIO)
import Ecluse.Test.Sweep (RecordedSweep (recPorts), previewingReport, recordingPortsUnder, testPacing, walkAnswering)

-- | The boot's effectful planning phase, where every role spends each refusal a live environment can settle.
spec :: Spec
spec = describe "planExecutable" $ do
    it "yields the mounts and the publish targets a mirror-pipeline role assembles from" $ do
        plan <- expectExecutable (BootMirrorPipeline ServeAndMirror) mountBindingFor inertQueue inertStore
        mirror <- expectMirrorWiring plan
        mwRole mirror `shouldBe` ServeAndMirror
        map bindingPrefix (bwBindings (mwBootWiring mirror)) `shouldBe` [pure "npm"]
        map ptEcosystem (bwPublishTargets (mwBootWiring mirror)) `shouldBe` [Npm]
        -- No advisory store is configured, so the map is empty and readiness is ungated.
        null (mwCveSync mirror) `shouldBe` True

    it "qualifies advisory consumers in both the mirror and Dredger plans" $
        withSystemTempDirectory "epss-role-plan" $ \dir -> withAmbientAws $
            for_ [(BootMirrorPipeline ServeAndMirror, staticEnvVars), (BootStorePruner, codeArtifactEnvVars)] $ \(role, mountEnv) -> do
                let envVars =
                        overrideEnv "ECLUSE_ADVISORIES__DATA_DIR" dir $
                            overrideEnv "ECLUSE_ADVISORIES__URL" advisoryStoreUrl $
                                overrideEnv "ECLUSE_RULES" "{\"risk\":{\"type\":\"DenyIfEpss\",\"minEpss\":0.5}}" mountEnv
                plan <- expectExecutableWith envVars role mountBindingFor inertQueue inertStore
                handles <- case epRoleWiring plan of
                    MirrorPipelineWiring mirror -> pure (mwCveSync mirror)
                    StorePrunerWiring pruner -> pure (pwCveSync pruner)
                    other -> fail ("expected an advisory consumer, got " <> toString (plannedArm other))
                Map.map (syncEpssRequirement . csEnv) handles `shouldBe` Map.singleton Npm EpssRequired

    it "refuses, and yields no plan, where a cleared mount resolves to no binding" $ do
        -- The refusal this phase raises without a cloud. The injected resolver stands in for a
        -- build shipping no adapter, which is what makes the wiring, not the pure pass, refuse.
        outcome <- planFor (BootMirrorPipeline ServeAndMirror) (\_ _ _ -> Nothing) inertQueue inertStore
        case outcome of
            Right _ -> expectationFailure "expected the planning phase to refuse"
            Left errs -> errs `shouldBe` [MissingAdapter Npm]

    it "refuses a mirror-queue backend the live environment cannot build" $ do
        -- The backend dials its provider at boot, so a throw there is a refusal at the gate and
        -- never a fault inside an assembly that claims nothing can refuse.
        outcome <- planFor (BootMirrorPipeline ServeAndMirror) mountBindingFor refusingQueue inertStore
        case outcome of
            Right _ -> expectationFailure "expected the planning phase to refuse"
            Left [MirrorQueueUnavailable detail] -> detail `shouldSatisfy` T.isInfixOf "NoCredentials"
            Left errs -> expectationFailure ("expected one queue refusal, got: " <> show errs)

    it "reports the queue refusal and the wiring refusal from one run" $ do
        -- The two refusable steps accumulate, so an operator fixes both before the next boot
        -- rather than meeting the second one only once the first is gone.
        outcome <- planFor (BootMirrorPipeline ServeAndMirror) (\_ _ _ -> Nothing) refusingQueue inertStore
        case outcome of
            Right _ -> expectationFailure "expected the planning phase to refuse"
            Left [MirrorQueueUnavailable _, MissingAdapter Npm] -> pass
            Left errs -> expectationFailure ("expected both refusals in one list, got: " <> show errs)

    it "refuses an advisory sync the live environment cannot prepare" $ do
        -- The sync creates its data directory and discovers the advisory store's credentials, and
        -- it runs a step ahead of the queue build, so a throw here would exit 1 past this gate.
        outcome <- planWith unwritableAdvisoryEnv (BootMirrorPipeline ServeAndMirror) mountBindingFor inertQueue inertStore
        case outcome of
            Right _ -> expectationFailure "expected the planning phase to refuse"
            Left [AdvisorySyncUnavailable detail] -> detail `shouldSatisfy` T.isInfixOf advisoryDataDir
            Left errs -> expectationFailure ("expected one advisory-sync refusal, got: " <> show errs)

    it "reports the advisory refusal beside the queue and wiring refusals from one run" $ do
        -- The advisory sync accumulates with the other two rather than short-circuiting them,
        -- which is what keeps one launch reporting every problem an operator must fix.
        outcome <- planWith unwritableAdvisoryEnv (BootMirrorPipeline ServeAndMirror) (\_ _ _ -> Nothing) refusingQueue inertStore
        case outcome of
            Right _ -> expectationFailure "expected the planning phase to refuse"
            Left [AdvisorySyncUnavailable _, MirrorQueueUnavailable _, MissingAdapter Npm] -> pass
            Left errs -> expectationFailure ("expected all three refusals in one list, got: " <> show errs)

    for_ [ServeAndMirror, MirrorOnly] $ \role -> do
        it ("refuses a mirror-write mint the live environment refuses, under " <> show role) $ do
            -- Both roles write to the mirror store, so a bad identity refuses here rather than
            -- on the first publish an admitted version asks for.
            outcome <- planUnder staticEnvVars (BootMirrorPipeline role) mountBindingFor inertQueue refusingCredentials inertStore
            case outcome of
                Right _ -> expectationFailure "expected the planning phase to refuse"
                Left errs -> errs `shouldBe` [refusedMint]

        it ("reports the refused mint beside a queue it cannot build, under " <> show role) $ do
            outcome <- planUnder npmAndPypiMirrorEnv (BootMirrorPipeline role) mountBindingFor refusingQueue refusingCredentials inertStore
            case outcome of
                Right _ -> expectationFailure "expected the planning phase to refuse"
                Left [MirrorQueueUnavailable detail, mint] -> do
                    detail `shouldSatisfy` T.isInfixOf "NoCredentials"
                    mint `shouldBe` refusedMint
                Left errs -> expectationFailure ("expected the queue and the mint refusal in one list, got: " <> show errs)

        it ("hands the supplied credential build every mirrored mount in one call, under " <> show role) $ do
            (buildCredentials, calls) <- recordingCredentials (initTargetCredentialProviders (const pass))
            mirror <-
                expectRightIO (planUnder npmAndPypiMirrorEnv (BootMirrorPipeline role) mountBindingFor inertQueue buildCredentials inertStore)
                    >>= expectMirrorWiring
            calls `shouldReturn` [npmAndPypiMirrorTargets]
            map ptEcosystem (bwPublishTargets (mwBootWiring mirror)) `shouldBe` [Npm, PyPI]

    for_ [(BootMirrorPipeline MirrorOnly, npmAndPypiMirrorEnv, inertStore), (BootStorePruner, codeArtifactEnvVars, inertStore)] $ \(role, env, builds) ->
        it ("warns with the provider and the cause when a credential cannot be renewed, under " <> show role) $ do
            reporters <- newIORef Nothing
            let keepingReporters reportersFor _ = writeIORef reporters (Just reportersFor) $> Right noCredentialProviders
            config <- expectConfig env Nothing
            bootPlan <- expectPlanFor role env Nothing config noCeiling
            deadlines <- newDeadlines
            (_, logged) <- captureJsonLog $ \logEnv -> do
                void (planExecutable logEnv passthroughTracingPort deadlines (\_ _ _ -> Nothing) refusingQueue keepingReporters builds bootPlan)
                reportersFor <- maybe (fail "the credential build was not called") pure =<< readIORef reporters
                crMintFailed (reportersFor Npm TagCodeArtifact) (toException NoCredentials)
            logged `shouldSatisfy` T.isInfixOf "\"sev\":\"Warning\""
            logged `shouldSatisfy` T.isInfixOf "could not renew a registry credential"
            logged `shouldSatisfy` T.isInfixOf "\"provider\":\"codeArtifact\""
            logged `shouldSatisfy` T.isInfixOf "\"cause\":\"NoCredentials\""

    it "mints nothing on a serve-only boot, and plans it no publish target" $ do
        -- A build that refuses every mint still yields the plan, because the serve-only role
        -- calls none: its identity needs no rights over the mirror store.
        outcome <- planUnder staticEnvVars (BootMirrorPipeline ServeOnly) mountBindingFor inertQueue refusingCredentials inertStore
        mirror <- expectRight outcome >>= expectMirrorWiring
        map bindingPrefix (bwBindings (mwBootWiring mirror)) `shouldBe` [pure "npm"]
        map ptEcosystem (bwPublishTargets (mwBootWiring mirror)) `shouldBe` []

    it "plans the store pruner a sweepable mount per cleared store" $ do
        -- The build carries a sweep, so the arm yields the plan rather than refusing: one mount
        -- per store the pass cleared, carrying what decides for it.
        pruner <- expectExecutableWith codeArtifactEnvVars BootStorePruner (\_ _ _ -> Nothing) refusingQueue inertStore >>= expectPrunerWiring
        map smEcosystem (pwMounts pruner) `shouldBe` [Npm]

    it "plans the preview role through the observing build alone" $ do
        -- The role picks its own build, so a preview's boot never runs the one holding a delete.
        preview <-
            expectExecutableWith (withObservablePrivate codeArtifactEnvVars) BootStorePreview (\_ _ _ -> Nothing) refusingQueue observingOnly
                >>= expectPrunerWiring
        map smEcosystem (pwMounts preview) `shouldBe` [Npm]

    for_ [(BootStorePruner, inertStore), (BootStorePreview, observingOnly)] $ \(role, builds) ->
        for_ [(codeArtifactEnvVars, [Npm]), (twoStoreEnv, [Npm, PyPI])] $ \(env, ecosystems) ->
            it ("builds each swept store over its own slot of the supplied credential build, for " <> show ecosystems <> " under " <> show role) $ do
                swept <- expectRight (maybeToRight ("no CodeArtifact format" :: Text) sweptStores)
                let expected = [store | store@((eco, _), _, _) <- swept, eco `elem` ecosystems]
                (buildCredentials, calls) <- recordingCredentials slotCredentials
                (recordingBuilds, tokens) <- recordingStoreTokens builds
                pruner <- expectRightIO (planUnder env role (\_ _ _ -> Nothing) refusingQueue buildCredentials recordingBuilds) >>= expectPrunerWiring
                calls `shouldReturn` [[(slot, backend) | (slot, backend, _) <- expected]]
                sort <$> tokens `shouldReturn` sort [(url, Just (show slot)) | (slot, _, url) <- expected]
                map smEcosystem (pwMounts pruner) `shouldBe` ecosystems

    it "builds both observing targets and drives their real grouped preview without a deleting builder" $ do
        mirror <- previewFixture ["1.0.0", "3.0.0"]
        cache <- previewFixture ["2.0.0", "3.0.0"]
        builds <- newIORef []
        let env = overrideEnv "ECLUSE_RULES" "{\"revoke-preview\":{\"type\":\"DenyByIdentity\",\"identity\":\"left-pad\"}}" (withObservablePrivate codeArtifactEnvVars)
            onlyReads =
                observingOnly
                    { sbObserving = \_ _ backend -> do
                        let url = registryUrlText (cbUrl backend)
                        modifyIORef' builds (url :)
                        pure (fakeObservation (if url == privateUpstreamUrl then cache else mirror))
                    }
        wiring <- expectExecutableWith env BootStorePreview (\_ _ _ -> Nothing) refusingQueue onlyReads >>= expectPrunerWiring
        beforeMirror <- readFakeContents mirror
        beforeCache <- readFakeContents cache
        recorded <- recordingPortsUnder previewingReport Nothing
        outcome <- sweepCycle testPacing (recPorts recorded) (pwMounts wiring)
        tallyDeleted (outcomeTally outcome) `shouldBe` 3
        length (outcomePrerequisites outcome) `shouldBe` 2
        built <- readIORef builds
        length built `shouldBe` 2
        length (ordNub built) `shouldBe` 2
        readFakeContents mirror `shouldReturn` beforeMirror
        readFakeContents cache `shouldReturn` beforeCache

    for_
        [ ("[\"admission\",\"revocation\"]", ["AllowIfOlderThan", "DenyByIdentity"], 3)
        , ("[\"admission\"]", ["AllowIfOlderThan"], 0)
        ]
        $ \(appliesTo, evaluated, selected) ->
            it ("hands the store pruner only the rules that apply at revocation, under appliesTo " <> appliesTo) $ do
                -- The same deny selects every stored version at both phases, and none once it is
                -- limited to admission: no reader of the mount's rules sees it.
                mirror <- previewFixture ["1.0.0", "3.0.0"]
                cache <- previewFixture ["2.0.0", "3.0.0"]
                let revoke = "{\"revoke-preview\":{\"type\":\"DenyByIdentity\",\"identity\":\"left-pad\",\"appliesTo\":" <> appliesTo <> "}}"
                    onlyReads =
                        observingOnly
                            { sbObserving = \_ _ backend ->
                                pure (fakeObservation (if registryUrlText (cbUrl backend) == privateUpstreamUrl then cache else mirror))
                            }
                wiring <-
                    expectExecutableWith (overrideEnv "ECLUSE_RULES" revoke (withObservablePrivate codeArtifactEnvVars)) BootStorePreview (\_ _ _ -> Nothing) refusingQueue onlyReads
                        >>= expectPrunerWiring
                recorded <- recordingPortsUnder previewingReport Nothing
                map (sort . map ruleName . smConfigured) (pwMounts wiring) `shouldBe` [evaluated]
                -- The prepared list is the one the evaluator runs, on a full walk too.
                map (sort . map prepName . smRules) (pwMounts wiring) `shouldBe` [evaluated]
                outcome <- sweepCycle testPacing (recPorts recorded) (pwMounts wiring)
                tallyDeleted (outcomeTally outcome) `shouldBe` selected

    -- #1932: an availability deny limited to admission leaves a mirrored copy the public registry
    -- has since withdrawn, and the same deny opted into revocation removes it.
    for_
        [ ("[\"admission\"]", False, 0)
        , ("[\"admission\",\"revocation\"]", True, 3)
        ]
        $ \(appliesTo, opened, selected) ->
            it ("leaves a publicly deprecated stored copy to DenyIfDeprecated only under its revocation reach, appliesTo " <> appliesTo) $ do
                mirror <- previewFixture ["1.0.0", "3.0.0"]
                cache <- previewFixture ["2.0.0", "3.0.0"]
                let deny = "{\"deny-deprecated\":{\"type\":\"DenyIfDeprecated\",\"appliesTo\":" <> appliesTo <> "}}"
                    onlyReads =
                        observingOnly
                            { sbObserving = \_ _ backend ->
                                pure (fakeObservation (if registryUrlText (cbUrl backend) == privateUpstreamUrl then cache else mirror))
                            }
                wiring <-
                    expectExecutableWith (overrideEnv "ECLUSE_MOUNTS__NPM__RULES" deny (withObservablePrivate codeArtifactEnvVars)) BootStorePreview (\_ _ _ -> Nothing) refusingQueue onlyReads
                        >>= expectPrunerWiring
                -- The planner opens the public read only for a mount that opted in.
                map (isJust . smUpstream) (pwMounts wiring) `shouldBe` [opened]
                -- Every mount then gets the same public answer, so only the rules the planner
                -- kept can tell the two reaches apart.
                recorded <- recordingPortsUnder previewingReport Nothing
                outcome <- sweepCycle testPacing (recPorts recorded) [mount{smUpstream = Just publiclyDeprecated} | mount <- pwMounts wiring]
                tallyDeleted (outcomeTally outcome) `shouldBe` selected

    it "reports a store maintenance client the live environment cannot build" $ do
        -- The client discovers an AWS identity when it is built, so an environment with none
        -- refuses here rather than failing the Dredger's first call against the store.
        outcome <- planWith codeArtifactEnvVars BootStorePruner (\_ _ _ -> Nothing) refusingQueue refusingStore
        case outcome of
            Right _ -> expectationFailure "expected the planning phase to refuse"
            Left [StoreMaintenanceUnavailable Npm (ClientBuildFailed detail), StoreMaintenanceUnavailable Npm (PrivateCacheUnavailable _)] ->
                detail `shouldSatisfy` T.isInfixOf "NoCredentials"
            Left errs -> expectationFailure ("expected the handle refusal, got: " <> show errs)

    for_ [False, True] $ \mirrorFails ->
        it ("classifies private observation construction failure and accumulates mirror failure: " <> show mirrorFails) $ do
            let builds =
                    observingOnly
                        { sbObserving = \ports limits backend ->
                            if mirrorFails || registryUrlText (cbUrl backend) == privateUpstreamUrl
                                then sbObserving refusingStore ports limits backend
                                else sbObserving observingOnly ports limits backend
                        }
            outcome <- planWith (withObservablePrivate codeArtifactEnvVars) BootStorePreview (\_ _ _ -> Nothing) refusingQueue builds
            case (mirrorFails, outcome) of
                {- The mirror store was built and its cache was not, so the boot names the cache
                it could not build and the mirror target it will not sweep without one. -}
                (False, Left [StoreMaintenanceUnavailable Npm (PrivateCacheUnavailable unpaired), StoreMaintenanceUnavailable Npm (PrivateCacheUnavailable detail)]) -> do
                    unpaired `shouldBe` "no private cache was cleared to sweep beside this mirror target"
                    detail `shouldSatisfy` T.isPrefixOf "client build failed: NoCredentials"
                (True, Left [StoreMaintenanceUnavailable Npm (ClientBuildFailed mirrorDetail), StoreMaintenanceUnavailable Npm (PrivateCacheUnavailable privateDetail)]) -> do
                    mirrorDetail `shouldSatisfy` T.isPrefixOf "NoCredentials"
                    privateDetail `shouldSatisfy` T.isPrefixOf "client build failed: NoCredentials"
                (_, Right _) -> expectationFailure "expected observation construction to refuse"
                (_, Left errors) -> expectationFailure ("expected the exact target refusals in order, got: " <> show errors)

    it "reports a mirror-write mint the live environment refuses" $ do
        -- The Dredger reads the mirror store's manifests with the mirror write's credential,
        -- so it mints at boot as the proxy does, and an identity that cannot answer refuses here.
        outcome <- planUnder codeArtifactEnvVars BootStorePruner (\_ _ _ -> Nothing) refusingQueue refusingCredentials inertStore
        case outcome of
            Right _ -> expectationFailure "expected the planning phase to refuse"
            Left errs -> errs `shouldBe` [refusedMint]

    it "reports a refused mint and a store client it cannot build together" $ do
        -- All three refusable steps accumulate, so one launch names every problem.
        outcome <- planUnder codeArtifactEnvVars BootStorePruner (\_ _ _ -> Nothing) refusingQueue refusingCredentials refusingStore
        case outcome of
            Right _ -> expectationFailure "expected the planning phase to refuse"
            Left [CodeArtifactMintFailed _ _, StoreMaintenanceUnavailable Npm (ClientBuildFailed _), StoreMaintenanceUnavailable Npm (PrivateCacheUnavailable _)] -> pass
            Left errs -> expectationFailure ("expected the mint and the handle refusal, got: " <> show errs)

    it "plans the pilot through the same phase, on its own arm" $ do
        -- Nothing here needs a live environment, so ports that refuse outright leave the role
        -- clearing as working ones do. The gate ahead of it is where the Pilot's refusal is spent.
        pilot <- expectExecutable BootWithoutPipeline (\_ _ _ -> Nothing) refusingQueue refusingStore
        plannedArm (epRoleWiring pilot) `shouldBe` "pilot"
        bpRole (epBootPlan pilot) `shouldBe` BootWithoutPipeline
        -- No advisory store is configured here, so the export loop idles.
        expectPilotPlan pilot >>= (`shouldBe` ExportIdle)

    it "carries the vetted mounts the pilot compiles an artifact for" $ do
        -- The same list the advisory sync reads, so the Pilot publishes to the key each
        -- ecosystem's sync polls rather than to npm's alone.
        pilot <- expectExecutableWith advisoryStoreEnv BootWithoutPipeline mountBindingFor inertQueue inertStore
        plan <- expectPilotPlan pilot
        case plan of
            ExportTo _ targets -> fmap etEcosystem targets `shouldBe` Npm :| []
            ExportIdle -> expectationFailure "expected a configured store to turn the export loop on"

    it "gives each export target the EPSS requirement its mount's advisory consumers enforce" $
        withSystemTempDirectory "epss-export-plan" $ \dir -> withAmbientAws $ do
            let envVars =
                    overrideEnv "ECLUSE_ADVISORIES__DATA_DIR" dir $
                        overrideEnv "ECLUSE_ADVISORIES__URL" advisoryStoreUrl $
                            overrideEnv "ECLUSE_MOUNTS__PYPI__ENABLED" "true" $
                                overrideEnv "ECLUSE_MOUNTS__PYPI__RULES" "{\"risk\":{\"enabled\":false},\"remediation-fast-track\":{\"remainingAdvisories\":\"abstain\"}}" $
                                    overrideEnv "ECLUSE_RULES" "{\"risk\":{\"type\":\"DenyIfEpss\",\"minEpss\":0.5}}" staticEnvVars
            mirror <- expectExecutableWith envVars (BootMirrorPipeline ServeAndMirror) mountBindingFor inertQueue inertStore >>= expectMirrorWiring
            targets <-
                expectExecutableWith envVars BootWithoutPipeline mountBindingFor inertQueue inertStore >>= expectPilotPlan >>= \case
                    ExportTo _ planned -> pure (toList planned)
                    ExportIdle -> fail "expected a configured store to turn the export loop on"
            let consumers = Map.map (syncEpssRequirement . csEnv) (mwCveSync mirror)
            consumers `shouldBe` Map.fromList [(Npm, EpssRequired), (PyPI, EpssOptional)]
            Map.fromList [(etEcosystem target, etEpss target) | target <- targets] `shouldBe` consumers

    it "refuses a pilot with an advisory store and no mount to compile for" $ do
        -- A role with no coherent runtime behaviour gets no runtime: the store is configured,
        -- so every cycle would publish nothing at all.
        outcome <- planWith unmountedAdvisoryEnv BootWithoutPipeline mountBindingFor inertQueue inertStore
        case outcome of
            Right _ -> expectationFailure "expected the pilot arm to refuse"
            Left errs -> errs `shouldBe` [PilotWithoutEcosystem]

    for_ [ServeAndMirror, ServeOnly] $ \role -> do
        it ("refuses " <> show role <> ", whose private upstream admits public content") $ do
            -- A repository that aggregates a public registry serves public packages as trusted
            -- private content, which is the one topology the request path cannot tell apart.
            (advisories, outcome) <- probedPlan role (Unsafe publicConnection)
            advisories `shouldBe` []
            case outcome of
                Right _ -> expectationFailure "expected the private upstream to refuse the role"
                Left errs -> errs `shouldBe` [PrivateUpstreamUnsafe Npm publicConnection]

        it ("advises " <> show role <> ", and boots it, where the backend settled nothing") $ do
            (advisories, outcome) <- probedPlan role (Undecidable NoMechanism)
            advisories `shouldBe` [PrivateUpstreamUndecided Npm NoMechanism]
            armOf outcome `shouldReturn` "mirror pipeline"

        it ("says nothing to " <> show role <> " about a private upstream that aggregates nothing") $ do
            (advisories, outcome) <- probedPlan role Safe
            advisories `shouldBe` []
            armOf outcome `shouldReturn` "mirror pipeline"

    for_ [(BootMirrorPipeline MirrorOnly, "mirror pipeline"), (BootWithoutPipeline, "pilot")] $ \(role, arm) ->
        it ("reads no private upstream on the " <> toString arm <> ", which serves no client from one") $ do
            (advisories, outcome) <- reportWith staticEnvVars role mountBindingFor inertQueue (neverProbing inertStore)
            advisories `shouldBe` []
            armOf outcome `shouldReturn` arm

    for_ [(BootStorePruner, privateDeleting), (BootStorePreview, privateObserving)] $ \(role, buildsAnswering) -> do
        it ("refuses " <> show role <> " through the private handle it already holds") $ do
            -- Each store role already built a handle for the private cache, so it asks that one
            -- rather than building a second client for the same repository.
            (_, outcome) <- storePlan role (buildsAnswering (Unsafe publicConnection))
            case outcome of
                Right _ -> expectationFailure "expected the private upstream to refuse the store role"
                Left errs -> errs `shouldBe` [PrivateUpstreamUnsafe Npm publicConnection]

        it ("advises " <> show role <> ", and boots it, where the backend settled nothing") $ do
            (advisories, outcome) <- storePlan role (buildsAnswering (Undecidable NoMechanism))
            advisories `shouldBe` [PrivateUpstreamUndecided Npm NoMechanism]
            armOf outcome `shouldReturn` "store pruner"

        it ("says nothing to " <> show role <> " about a private upstream that aggregates nothing") $ do
            (advisories, outcome) <- storePlan role (buildsAnswering Safe)
            advisories `shouldBe` []
            armOf outcome `shouldReturn` "store pruner"

-- | Plan a store role over the CodeArtifact fixture, whose private cache the case's builds answer for.
storePlan :: BootRole -> StoreBuilds -> IO ([Advisory], Either [BootError] ExecutablePlan)
storePlan role = reportWith codeArtifactEnvVars role (\_ _ _ -> Nothing) refusingQueue

-- | Plan a mirror-pipeline role over a probe that answers the same way for every mount.
probedPlan :: MirrorRole -> UpstreamSafety -> IO ([Advisory], Either [BootError] ExecutablePlan)
probedPlan role answer =
    reportWith staticEnvVars (BootMirrorPipeline role) mountBindingFor inertQueue (probing answer inertStore)

-- | The arm a settled plan came back through, failing the case on a refusal.
armOf :: Either [BootError] ExecutablePlan -> IO Text
armOf = fmap (plannedArm . epRoleWiring) . expectRight

-- | Which arm of the phase a plan came back through, so an assertion names it rather than a shape.
plannedArm :: RoleWiring -> Text
plannedArm = \case
    MirrorPipelineWiring _ -> "mirror pipeline"
    StorePrunerWiring _ -> "store pruner"
    PilotWiring _ -> "pilot"

-- | A queue builder that allocates nothing, for the arms whose refusals are elsewhere.
inertQueue :: BuildMirrorQueue
inertQueue _ _ _ = pure noMirrorQueue

-- Throws as amazonka does when it discovers no credentials.
refusingQueue :: BuildMirrorQueue
refusingQueue _ _ _ = throwIO NoCredentials

-- | Store builds that hand out the in-memory fake, so the pruner's arms reach no cloud.
inertStore :: StoreBuilds
inertStore =
    StoreBuilds
        { sbDeleting = \_ _ _ -> fakeMaintenance <$> newFakeStore defaultFakeStoreConfig
        , sbObserving = \_ _ _ -> fakeObservation <$> newFakeStore defaultFakeStoreConfig
        , sbProbing = \_ _ -> noUpstreamMechanism
        }

-- | Store builds that throw as @amazonka@ does when it discovers no credentials.
refusingStore :: StoreBuilds
refusingStore =
    StoreBuilds
        { sbDeleting = \_ _ _ -> throwIO NoCredentials
        , sbObserving = \_ _ _ -> throwIO NoCredentials
        , sbProbing = \_ _ -> noUpstreamMechanism
        }

-- | Store builds whose deleting arm fails the case, so only a preview's own build can answer.
observingOnly :: StoreBuilds
observingOnly =
    inertStore{sbDeleting = \_ _ _ -> fail "a preview must not build the deleting handle"}

-- | Store builds whose probe answers the same way for every mount that has a private upstream.
probing :: UpstreamSafety -> StoreBuilds -> StoreBuilds
probing answer builds = builds{sbProbing = \_ _ -> pure answer}

-- | Store builds whose probe fails the case, for the roles that must never read a private upstream.
neverProbing :: StoreBuilds -> StoreBuilds
neverProbing builds = builds{sbProbing = \_ _ -> fail "this role must not read the private upstream"}

-- | Observing builds whose private cache answers the given verdict about what it aggregates.
privateObserving :: UpstreamSafety -> StoreBuilds
privateObserving answer =
    observingOnly{sbObserving = \_ _ backend -> fakeObservation <$> newFakeStore (answering answer backend)}

-- | Deleting builds whose private cache answers the given verdict, as the deleting role holds it.
privateDeleting :: UpstreamSafety -> StoreBuilds
privateDeleting answer =
    inertStore{sbDeleting = \_ _ backend -> fakeMaintenance <$> newFakeStore (answering answer backend)}

-- The private cache answers the case's verdict, and every other store answers for itself.
answering :: UpstreamSafety -> ClearedBackend -> FakeStoreConfig
answering answer backend =
    defaultFakeStoreConfig
        { fakeUpstream = if registryUrlText (cbUrl backend) == privateUpstreamUrl then answer else Safe
        }

-- | The evidence a backend reports when a repository in the chain connects to a public registry.
publicConnection :: UnsafeReason
publicConnection = ConfigurationEvidence (RepositoryName "shared") (ExternalConnection "public:npmjs")

-- | A credential build that mints nothing, so a case reaches no cloud.
inertCredentials :: BuildCredentials
inertCredentials _ _ = pure (Right noCredentialProviders)

-- | A credential build that refuses, as a mint against an identity that cannot answer does.
refusingCredentials :: BuildCredentials
refusingCredentials _ _ = pure (Left [refusedMint])

refusedMint :: BootError
refusedMint = CodeArtifactMintFailed ("ECLUSE_MOUNTS__NPM__MIRROR_TARGET" :| []) "no identity answered"

recordingCredentials :: BuildCredentials -> IO (BuildCredentials, IO [[((Ecosystem, CredentialTarget), StoreBackend)]])
recordingCredentials build = do
    calls <- newTVarIO []
    let record reportersFor targets = atomically (modifyTVar' calls (<> [targets])) *> build reportersFor targets
    pure (record, readTVarIO calls)

-- Both mounts mirror under static write tokens, so a minting role's credential build reaches no cloud.
npmAndPypiMirrorEnv :: [(String, String)]
npmAndPypiMirrorEnv = staticEnvVars <> pypiMirrorEnv

-- The targets a minting role's credential build receives for 'npmAndPypiMirrorEnv'.
npmAndPypiMirrorTargets :: [((Ecosystem, CredentialTarget), StoreBackend)]
npmAndPypiMirrorTargets =
    [ ((Npm, MirrorCredential), BackendRegistry (mkSecret "mirror-write-token"))
    , ((PyPI, MirrorCredential), BackendRegistry (mkSecret "fixture-token"))
    ]

-- Store builds that record each store's URL beside the token its ports carry, then build as the given ones do.
recordingStoreTokens :: StoreBuilds -> IO (StoreBuilds, IO [(Text, Maybe Text)])
recordingStoreTokens builds = do
    seen <- newTVarIO []
    let record ports backend = do
            token <- traverse (fmap unSecret . mintSecret) (spCredential ports)
            atomically (modifyTVar' seen (<> [(clearedUrl backend, token)]))
    pure
        ( builds
            { sbDeleting = \ports limits backend -> record ports backend *> sbDeleting builds ports limits backend
            , sbObserving = \ports limits backend -> record ports backend *> sbObserving builds ports limits backend
            }
        , readTVarIO seen
        )

-- Each store 'twoStoreEnv' declares: its credential slot, backend and URL, in the order a store role's credential build receives them.
sweptStores :: Maybe [((Ecosystem, CredentialTarget), StoreBackend, Text)]
sweptStores = do
    npmMirror <- codeArtifactBackend Npm "mirror"
    pypiMirror <- codeArtifactBackend PyPI "mirror"
    pypiCache <- codeArtifactBackend PyPI "internal"
    pure
        [ ((Npm, MirrorCredential), npmMirror, codeArtifactMirrorUrl)
        , ((PyPI, MirrorCredential), pypiMirror, codeArtifactPypiMirrorUrl)
        , ((Npm, PrivateCacheCredential), BackendVerdaccio (mkSecret "private-maintenance-token") DeletionPermitted, privateUpstreamUrl)
        , ((PyPI, PrivateCacheCredential), pypiCache, codeArtifactPypiCacheUrl)
        ]

-- A repository under the fixtures' CodeArtifact domain, as a mount's declaration resolves it.
codeArtifactBackend :: Ecosystem -> Text -> Maybe StoreBackend
codeArtifactBackend eco repository = BackendCodeArtifact mintIdentity . store <$> codeArtifactFormat eco
  where
    mintIdentity = CodeArtifactConfig{caRegion = "eu-west-1", caDomain = "acme", caDomainOwner = Just "111122223333", caDurationSeconds = Nothing}
    store format = CodeArtifactStore{casDomain = "acme", casDomainOwner = "111122223333", casRegion = "eu-west-1", casRepository = repository, casFormat = format}

-- An advisory data directory beneath a non-directory, so the sync throws on every host before any credential lookup.
unwritableAdvisoryEnv :: [(String, String)]
unwritableAdvisoryEnv =
    overrideEnv "ECLUSE_ADVISORIES__DATA_DIR" advisoryDataDir $
        overrideEnv "ECLUSE_ADVISORIES__URL" "s3://advisories.example.test/ecluse" staticEnvVars

-- | The unwritable data directory 'unwritableAdvisoryEnv' points at, which its refusal names.
advisoryDataDir :: (IsString s) => s
advisoryDataDir = "/dev/null/ecluse-advisories"

-- | The shipped mount over a configured advisory store, so the pilot's arm has work to plan.
advisoryStoreEnv :: [(String, String)]
advisoryStoreEnv = overrideEnv "ECLUSE_ADVISORIES__URL" advisoryStoreUrl staticEnvVars

-- An advisory store with no mount declared, so the Pilot would compile nothing: the pilot arm's own refusal.
unmountedAdvisoryEnv :: [(String, String)]
unmountedAdvisoryEnv = [("ECLUSE_ADVISORIES__URL", advisoryStoreUrl)]

advisoryStoreUrl :: String
advisoryStoreUrl = "s3://advisories.example.test/ecluse"

-- | Plan a boot over 'staticEnvVars' for one role, through the given ports.
planFor :: BootRole -> ResolveAdapter -> BuildMirrorQueue -> StoreBuilds -> IO (Either [BootError] ExecutablePlan)
planFor = planWith staticEnvVars

-- | 'planFor' over a named environment layer, for a refusal 'staticEnvVars' cannot reach.
planWith :: [(String, String)] -> BootRole -> ResolveAdapter -> BuildMirrorQueue -> StoreBuilds -> IO (Either [BootError] ExecutablePlan)
planWith envVars role resolveAdapter buildQueue = planUnder envVars role resolveAdapter buildQueue (defaultCredentialsFor role)

-- | 'planWith', keeping the advisories the phase logged beside the outcome it settled.
reportWith :: [(String, String)] -> BootRole -> ResolveAdapter -> BuildMirrorQueue -> StoreBuilds -> IO ([Advisory], Either [BootError] ExecutablePlan)
reportWith envVars role resolveAdapter buildQueue = reportUnder envVars role resolveAdapter buildQueue (defaultCredentialsFor role)

-- The production credential build for the mirror pipeline, whose static fixture mints offline,
-- and an inert one for the store roles, whose CodeArtifact fixture would reach a cloud.
defaultCredentialsFor :: BootRole -> BuildCredentials
defaultCredentialsFor = \case
    BootMirrorPipeline _ -> initTargetCredentialProviders (const pass)
    _ -> inertCredentials

-- | 'planWith' over a chosen credential build, for the deleting role's own mint.
planUnder ::
    [(String, String)] ->
    BootRole ->
    ResolveAdapter ->
    BuildMirrorQueue ->
    BuildCredentials ->
    StoreBuilds ->
    IO (Either [BootError] ExecutablePlan)
planUnder envVars role resolveAdapter buildQueue buildCredentials buildStore =
    snd <$> reportUnder envVars role resolveAdapter buildQueue buildCredentials buildStore

-- | 'planUnder', keeping the advisories the phase logged beside the outcome it settled.
reportUnder ::
    [(String, String)] ->
    BootRole ->
    ResolveAdapter ->
    BuildMirrorQueue ->
    BuildCredentials ->
    StoreBuilds ->
    IO ([Advisory], Either [BootError] ExecutablePlan)
reportUnder envVars role resolveAdapter buildQueue buildCredentials buildStore = do
    config <- expectConfig envVars Nothing
    bootPlan <- expectPlanFor role envVars Nothing config noCeiling
    logEnv <- newTestLogEnv
    deadlines <- newDeadlines
    planExecutable logEnv passthroughTracingPort deadlines resolveAdapter buildQueue buildCredentials buildStore bootPlan

-- | 'planFor', failing the test on a refusal.
expectExecutable :: BootRole -> ResolveAdapter -> BuildMirrorQueue -> StoreBuilds -> IO ExecutablePlan
expectExecutable = expectExecutableWith staticEnvVars

-- | 'planWith', failing the test on a refusal.
expectExecutableWith :: [(String, String)] -> BootRole -> ResolveAdapter -> BuildMirrorQueue -> StoreBuilds -> IO ExecutablePlan
expectExecutableWith envVars role resolveAdapter buildQueue buildStore =
    expectRightIO (planWith envVars role resolveAdapter buildQueue buildStore)

-- | The pilot arm's export loop, failing the test on any other arm.
expectPilotPlan :: ExecutablePlan -> IO ExportLoopPlan
expectPilotPlan plan = case epRoleWiring plan of
    PilotWiring exportPlan -> pure exportPlan
    other -> fail ("expected the pilot arm, got the " <> toString (plannedArm other) <> " arm")

-- | The store roles' arm of a plan, failing the test on any other arm.
expectPrunerWiring :: ExecutablePlan -> IO PrunerWiring
expectPrunerWiring plan = case epRoleWiring plan of
    StorePrunerWiring pruner -> pure pruner
    other -> fail ("expected the store pruner arm, got the " <> toString (plannedArm other) <> " arm")

-- | The mirror-pipeline arm of a plan, failing the test on any other arm.
expectMirrorWiring :: ExecutablePlan -> IO MirrorWiring
expectMirrorWiring plan = case epRoleWiring plan of
    MirrorPipelineWiring mirror -> pure mirror
    other -> fail ("expected the mirror-pipeline arm, got the " <> toString (plannedArm other) <> " arm")

-- The public registry's answer for left-pad: every stored version now carries the deprecation flag.
publiclyDeprecated :: UpstreamEvidence
publiclyDeprecated = UpstreamEvidence . pure . walkAnswering $ \name ->
    let info = manifestInfo (sampleManifest name (map npmVersion ["1.0.0", "2.0.0", "3.0.0"]))
     in pure (UpstreamCurrent info{infoVersions = fmap (\details -> details{pkgAvailability = Deprecated}) (infoVersions info)})

previewFixture :: [Text] -> IO FakeStore
previewFixture rawVersions =
    newFakeStore (seededStoreConfig [(unscopedNpm "left-pad", map (mkVersion Npm) rawVersions)])
