-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Boot-plan reporting, refusal, and dependency wiring.
module Ecluse.Composition.PlanSpec (spec) where

import Data.Text qualified as T
import Test.Hspec

import Ecluse.Composition.BootError (
    Advisory (MirrorTargetOnPrivateUpstream),
    BootError (
        AwsEndpointMalformed,
        MemoryPlanOverrideUnsafe,
        MirrorRoleWithoutMirroring,
        PilotWithoutEcosystem,
        QueueUrlUnrecognised,
        SplitRoleNeedsDurableQueue
    ),
    renderBootError,
 )
import Ecluse.Composition.MemoryPlan (MemoryPlan (mpOverrideViolations, mpQueueMemoryMaxDepth))
import Ecluse.Composition.MirrorQueue (
    MirrorQueuePlan (MemoryBackend, SqsBackend),
    MirrorRuntimePlan (MirrorWith, NoMirroring),
    memoryQueueBootWarning,
 )
import Ecluse.Composition.Plan (
    BootPlan (..),
    BootReport (brAdvisories, brOutcome, brProvenance),
    configDocumentPath,
    defaultConfigPath,
    pilotRefusalWarnings,
    resolveBootPlan,
    roleRefusalWarnings,
 )
import Ecluse.Composition.Support (
    bootInputsFor,
    codeArtifactEnvVars,
    collapsedMirrorRefusal,
    collapsingMirrorTarget,
    expectConfig,
    expectPlan,
    malformedAwsEndpoint,
    mib,
    noCeiling,
    noMaintenanceBackend,
    overrideEnv,
    privateInventoryRefusal,
    privateUpstreamUrl,
    rubyInstallRefusal,
    staticEnvVars,
    withDredgeablePrivate,
    withObservablePrivate,
    withRubyInstallBlock,
    withoutMirrorTargetUrl,
    withoutPrivateUpstreamUrl,
    withoutQueueUrl,
 )
import Ecluse.Composition.Types (
    BootRole (BootMirrorPipeline, BootStorePruner, BootWithoutPipeline),
    MirrorRole (MirrorOnly, ServeOnly),
    everyBootRole,
 )
import Ecluse.Config (AppConfig (cfgAdvisories), Config (configApp), advisoryAgeLines, advisoryEpssLines, mountPostureLines, resolvedKeyProvenance)
import Ecluse.Core.Credential (mkSecret)
import Ecluse.Core.Ecosystem (Ecosystem (Npm))
import Ecluse.Core.Security (Limits (progressFloor), mkProgressFloor, serveCapSeconds)
import Ecluse.Pilot.Plan (pilotPostureLines)
import Ecluse.Rts (EffectiveAxis (..), EffectiveRuntimePlan (..), Provenance (FromCgroup), RtsPosture (..), RuntimeOverrides (..), appliedRuntimePlan, reconcileRuntimePlan, resolveRuntimePlan)
import Ecluse.Rts.Cgroup (CgroupLimits (..))
import Ecluse.Test.Package (unsafeRegistryUrl)

-- | Verify boot reporting and refusals against the resolved configuration.
spec :: Spec
spec = describe "resolveBootPlan" $ do
    it "orders the plan's lines into the one list both entry points emit" $ do
        -- Boot and check-config share this transcript.
        config <- expectConfig staticEnvVars Nothing
        plan <- expectPlan staticEnvVars Nothing config noCeiling
        bpLines plan
            `shouldBe` [ "runtime: private connection pool 256 (computed from file-descriptor limit 1024)"
                       , "runtime: public connection pool 128 (computed from file-descriptor limit 1024)"
                       , "metadata cache: local backend, full retention disabled, selected-version and assembled retention enabled"
                       , "runtime: serve admission 40 (computed from 2 capabilities)"
                       , "memory plan: metadata ingest ceiling 134217728 (built-in default, independent of heap and CPU)"
                       , "memory plan: request byte cap 26214400" <> fallbackClause
                       , "memory plan: cache byte bound 268435456" <> fallbackClause
                       , "memory plan: cache entry bound 16384" <> fallbackClause
                       , "memory plan: memory-queue depth 50000" <> fallbackClause
                       , "memory plan: mirror artifact byte cap 536870912" <> fallbackClause
                       , "memory plan: transient budget 1073741824" <> fallbackClause
                       , "mirror queue: sqs, https://sqs.us-east-1.amazonaws.com/123456789012/mirror (region us-east-1)"
                       ]
                <> mountPostureLines config
                <> [ "rule boot order for mount npm:"
                   , "rule 1: DenyExternalDependencies (precedence 300, applies at admission only)"
                   , "rule 2: DenyInstallTimeExecution (precedence 300, applies at admission only)"
                   , "rule 3: AllowIfOlderThan (precedence 100, applies at admission and revocation)"
                   ]
                <> advisoryAgeLines config
                <> advisoryEpssLines config
                <> pilotPostureLines (cfgAdvisories (configApp config))
        bpWarnings plan `shouldBe` []

    it "states each mount's rule order and the phases each rule applies at, for every role" $ do
        -- The Dredger and the checker print the whole order too, with the rules the Dredger skips.
        let envVars =
                overrideEnv "ECLUSE_MOUNTS__PYPI__RULES" "{\"withdrawn\":{\"type\":\"DenyByIdentity\",\"identity\":\"requests\",\"appliesTo\":[\"admission\"]}}" $
                    overrideEnv "ECLUSE_MOUNTS__PYPI__ENABLED" "true" codeArtifactEnvVars
        config <- expectConfig envVars Nothing
        for_ everyBootRole $ \role ->
            fmap (filter (T.isPrefixOf "rule ") . bpLines) (brOutcome (resolveBootPlan role (bootInputsFor envVars Nothing config noCeiling)))
                `shouldBe` Right
                    [ "rule boot order for mount npm:"
                    , "rule 1: DenyExternalDependencies (precedence 300, applies at admission only)"
                    , "rule 2: DenyInstallTimeExecution (precedence 300, applies at admission only)"
                    , "rule 3: AllowIfOlderThan (precedence 100, applies at admission and revocation)"
                    , "rule boot order for mount pypi:"
                    , "rule 1: DenyByIdentity (precedence 400, applies at admission only)"
                    , "rule 2: AllowIfOlderThan (precedence 100, applies at admission and revocation)"
                    ]

    it "holds every upstream exchange to the configured progress floor" $ do
        let envVars = overrideEnv "ECLUSE_LIMITS__MIN_PROGRESS_BYTES" "4096" (overrideEnv "ECLUSE_LIMITS__PROGRESS_WINDOW" "5" staticEnvVars)
        config <- expectConfig envVars Nothing
        plan <- expectPlan envVars Nothing config noCeiling
        Right (progressFloor (bpLimits plan)) `shouldBe` mkProgressFloor (fromIntegral serveCapSeconds) 5 4096

    it "reports the EPSS feed every compile attempts to the role that compiles, and to no other" $ do
        -- check-config vets under the Pilot's role, so this is the line it prints.
        let envVars = overrideEnv "ECLUSE_ADVISORIES__EPSS_FEED_URL" "https://epss.example.test:8443/feeds/scores.csv.gz" staticEnvVars
            attempt = "pilot: every compile attempts the EPSS feed at epss.example.test:8443, whatever the rules, so its egress must be allowed"
        config <- expectConfig envVars Nothing
        pilot <- expectPlan envVars Nothing config noCeiling
        filter (T.isInfixOf "EPSS feed at") (bpLines pilot) `shouldBe` [attempt]
        for_ [BootMirrorPipeline ServeOnly, BootMirrorPipeline MirrorOnly] $ \role ->
            fmap (filter (T.isInfixOf "EPSS feed at") . bpLines) (brOutcome (resolveBootPlan role (bootInputsFor envVars Nothing config noCeiling)))
                `shouldBe` Right []

    it "reports the EPSS requirement to a role that compiles or reads an advisory artifact, and to no other" $ do
        -- check-config vets under the Pilot's role, so it prints the line with or without a store.
        let bare = overrideEnv "ECLUSE_MOUNTS__PYPI__ENABLED" "true" codeArtifactEnvVars
            stored = overrideEnv "ECLUSE_ADVISORIES__URL" "s3://advisories/ecluse" bare
            epssLines role envVars config = fmap (filter (T.isInfixOf "EPSS enrichment") . bpLines) (brOutcome (resolveBootPlan role (bootInputsFor envVars Nothing config noCeiling)))
        unsourced <- expectConfig bare Nothing
        sourced <- expectConfig stored Nothing
        map (T.takeWhile (/= ':')) (advisoryEpssLines unsourced) `shouldBe` ["mount \"npm\"", "mount \"pypi\""]
        advisoryEpssLines sourced `shouldSatisfy` ((== 2) . length)
        for_ everyBootRole $ \role -> do
            epssLines role bare unsourced `shouldBe` Right (if role == BootWithoutPipeline then advisoryEpssLines unsourced else [])
            epssLines role stored sourced `shouldBe` Right (advisoryEpssLines sourced)

    it "returns the preamble on the refusing path as well as the succeeding one" $ do
        -- A refusal that names a config key stays traceable to the layer that set it.
        let refusingEnv = overrideEnv "ECLUSE_QUEUE__URL" "https://queue.example.test/q" staticEnvVars
        ok <- expectConfig staticEnvVars Nothing
        refused <- expectConfig refusingEnv Nothing
        let okReport = resolveBootPlan BootWithoutPipeline (bootInputsFor staticEnvVars Nothing ok noCeiling)
            refusedReport = resolveBootPlan BootWithoutPipeline (bootInputsFor refusingEnv Nothing refused noCeiling)
        brProvenance okReport `shouldBe` absentDocumentLine : resolvedKeyProvenance ok staticEnvVars Nothing
        brProvenance refusedReport `shouldBe` absentDocumentLine : resolvedKeyProvenance refused refusingEnv Nothing
        refusalsOf refusedReport `shouldSatisfy` isLeft
        -- The plan's own lines never repeat the preamble, so no line has two emission sites.
        fmap (any (`elem` brProvenance okReport) . bpLines) (brOutcome okReport) `shouldBe` Right False

    it "carries the role it vetted under, so a boot starts the behaviour the plan names" $ do
        -- The boot reads the behaviour off this field, so a plan resolved for one role can no
        -- longer start another's. Every role clears this target, the deleting role included.
        config <- expectConfig codeArtifactEnvVars Nothing
        let roleOf role = fmap bpRole (brOutcome (resolveBootPlan role (bootInputsFor codeArtifactEnvVars Nothing config noCeiling)))
        roleOf (BootMirrorPipeline MirrorOnly) `shouldBe` Right (BootMirrorPipeline MirrorOnly)
        roleOf BootStorePruner `shouldBe` Right BootStorePruner
        roleOf BootWithoutPipeline `shouldBe` Right BootWithoutPipeline

    it "decides the mirror runtime, the memory plan, and both connection pools" $ do
        config <- expectConfig staticEnvVars Nothing
        plan <- expectPlan staticEnvVars Nothing config noCeiling
        case bpMirrorRuntime plan of
            MirrorWith (SqsBackend _) -> pass
            other -> expectationFailure ("expected an SQS mirror runtime, got: " <> show other)
        bpPrivateConnections plan `shouldBe` 256
        bpPublicConnections plan `shouldBe` 128
        mpQueueMemoryMaxDepth (bpMemoryPlan plan) `shouldBe` 50000
        mpOverrideViolations (bpMemoryPlan plan) `shouldBe` []

    it "warns on the in-memory queue rollover and names the depth it built with" $ do
        let envVars = withoutQueueUrl staticEnvVars
        config <- expectConfig envVars Nothing
        plan <- expectPlan envVars Nothing config noCeiling
        bpMirrorRuntime plan `shouldBe` MirrorWith MemoryBackend
        bpLines plan `shouldSatisfy` elem "mirror queue: in-memory (depth 50000)"
        bpWarnings plan `shouldBe` [memoryQueueBootWarning]

    it "reports a disabled mirror runtime in one wording for both entry points" $ do
        config <- expectConfig serveOnlyEnvVars Nothing
        plan <- expectPlan serveOnlyEnvVars Nothing config noCeiling
        bpMirrorRuntime plan `shouldBe` NoMirroring
        bpLines plan
            `shouldSatisfy` elem "mirror runtime disabled: no mount mirrors, so no queue is built and no worker starts"
        bpWarnings plan `shouldBe` []

    it "names the document an explicit ECLUSE_CONFIG points at" $ do
        let envVars = overrideEnv "ECLUSE_CONFIG" "/srv/ecluse.yaml" staticEnvVars
            document = "server:\n  helpMessage: from the document\n"
        config <- expectConfig envVars (Just document)
        let preamble = brProvenance (resolveBootPlan BootWithoutPipeline (bootInputsFor envVars (Just document) config noCeiling))
        listToMaybe preamble `shouldBe` Just "Config document: /srv/ecluse.yaml"
        configDocumentPath staticEnvVars `shouldBe` defaultConfigPath

    it "trims the surrounding whitespace an ECLUSE_CONFIG value carries" $
        configDocumentPath (overrideEnv "ECLUSE_CONFIG" "  /etc/x.yaml  " staticEnvVars)
            `shouldBe` "/etc/x.yaml"

    it "falls back to the default path when ECLUSE_CONFIG is all whitespace" $
        configDocumentPath (overrideEnv "ECLUSE_CONFIG" "   " staticEnvVars)
            `shouldBe` defaultConfigPath

    describe "refusals" $ do
        it "refuses a structural composition error" $ do
            let envVars = withRubyInstallBlock staticEnvVars
            config <- expectConfig envVars Nothing
            refusalsOf (resolveBootPlan BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling))
                `shouldBe` Left [rubyInstallRefusal]

        it "refuses a queue URL whose shape names no backend" $ do
            let envVars = overrideEnv "ECLUSE_QUEUE__URL" "https://queue.example.test/q" staticEnvVars
            config <- expectConfig envVars Nothing
            refusalsOf (resolveBootPlan BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling))
                `shouldBe` Left [QueueUrlUnrecognised "https://queue.example.test/q"]

        it "refuses an explicit memory override the shed ladder cannot work around" $ do
            -- A 1 GiB explicit cache on a 256 MiB pod. The override-free plan fits, so
            -- the pin is the named cause.
            let envVars = overrideEnv "ECLUSE_CACHE__MAX_BYTES" "1073741824" serveOnlyEnvVars
            config <- expectConfig envVars Nothing
            case refusalsOf (resolveBootPlan BootWithoutPipeline (bootInputsFor envVars Nothing config tightPod)) of
                Left [MemoryPlanOverrideUnsafe violations] ->
                    violations `shouldSatisfy` any (T.isInfixOf "cache.maxBytes")
                other -> expectationFailure ("expected a refused override, got: " <> show other)

        it "names both groups of a configuration wrong in two independent ways" $ do
            -- Policy and queue refusals come from independent groups.
            let envVars =
                    overrideEnv "ECLUSE_QUEUE__URL" "https://queue.example.test/q" $
                        withRubyInstallBlock staticEnvVars
            config <- expectConfig envVars Nothing
            refusalsOf (resolveBootPlan BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling))
                `shouldBe` Left [rubyInstallRefusal, QueueUrlUnrecognised "https://queue.example.test/q"]

        it "reports the plan's own refusals and the ambient endpoint's in one aggregated list" $ do
            -- The ambient AWS_ENDPOINT_URL is settled over the environment the rest of the pass
            -- reads, so one launch names it beside whatever else the configuration got wrong.
            let envVars =
                    overrideEnv "AWS_ENDPOINT_URL" malformedAwsEndpoint $
                        withRubyInstallBlock staticEnvVars
            config <- expectConfig envVars Nothing
            refusalsOf (resolveBootPlan BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling))
                `shouldBe` Left [rubyInstallRefusal, AwsEndpointMalformed (mkSecret (toText malformedAwsEndpoint))]

        it "adds no refusal when AWS_ENDPOINT_URL is unset" $ do
            let envVars = withRubyInstallBlock staticEnvVars
            config <- expectConfig envVars Nothing
            refusalsOf (resolveBootPlan BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling))
                `shouldBe` Left [rubyInstallRefusal]

        it "reports a refused queue URL alone, because the memory plan is sized against the runtime" $ do
            -- The memory plan reads the resolved backend, so a backend that refuses leaves no
            -- plan to judge the override against. The same override reports once the URL parses.
            let unsafeCache = overrideEnv "ECLUSE_CACHE__MAX_BYTES" "1073741824" staticEnvVars
                refusedQueue = overrideEnv "ECLUSE_QUEUE__URL" "https://queue.example.test/q" unsafeCache
            refusedConfig <- expectConfig refusedQueue Nothing
            refusalsOf (resolveBootPlan BootWithoutPipeline (bootInputsFor refusedQueue Nothing refusedConfig tightPod))
                `shouldBe` Left [QueueUrlUnrecognised "https://queue.example.test/q"]
            cachedConfig <- expectConfig unsafeCache Nothing
            case refusalsOf (resolveBootPlan BootWithoutPipeline (bootInputsFor unsafeCache Nothing cachedConfig tightPod)) of
                Left [MemoryPlanOverrideUnsafe violations] ->
                    violations `shouldSatisfy` any (T.isInfixOf "cache.maxBytes")
                other -> expectationFailure ("expected the override refusal alone, got: " <> show other)

        it "refuses --no-worker over the in-memory queue rather than planning the role" $ do
            -- The config is otherwise complete, so nothing else would refuse: dropping the role
            -- guard would let this plan, and then boot, a runtime whose jobs nothing consumes.
            let envVars = withoutQueueUrl staticEnvVars
            config <- expectConfig envVars Nothing
            refusalsOf (resolveBootPlan (BootMirrorPipeline ServeOnly) (bootInputsFor envVars Nothing config noCeiling))
                `shouldBe` Left [SplitRoleNeedsDurableQueue "ecluse proxy --no-worker"]

    describe "the advisories a pass reports beside its verdict" $ do
        it "reports a writing role's advisory beside the plan it cleared" $ do
            config <- expectConfig collapsedMirrorEnv Nothing
            brAdvisories (resolveBootPlan BootWithoutPipeline (bootInputsFor collapsedMirrorEnv Nothing config noCeiling))
                `shouldBe` [mirrorCollapseAdvisory]

        it "keeps the advisories a refused configuration earned, so one run reports both" $ do
            -- An advisory an operator must act on survives the refusal, so one run reports both.
            let envVars = withRubyInstallBlock collapsedMirrorEnv
            config <- expectConfig envVars Nothing
            let report = resolveBootPlan BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling)
            refusalsOf report `shouldBe` Left [rubyInstallRefusal]
            brAdvisories report `shouldBe` [mirrorCollapseAdvisory]

        it "gives the deleting role the refusal alone, never the writing roles' advisory too" $ do
            -- The collision and each unsupported target contribute their own refusal.
            config <- expectConfig collapsedMirrorEnv Nothing
            let report = resolveBootPlan BootStorePruner (bootInputsFor collapsedMirrorEnv Nothing config noCeiling)
            refusalsOf report `shouldBe` Left [collapsedMirrorRefusal, noMaintenanceBackend, privateInventoryRefusal]
            brAdvisories report `shouldBe` []

    describe "the runtime posture each entry point sizes against" $
        it "decides an override against the posture its own entry point resolved, so the two sides can differ" $ do
            -- The boot measures the posture it reached ('reconcileRuntimePlan') and the checker
            -- predicts one ('appliedRuntimePlan'), so one pass can reach two verdicts.
            let envVars = overrideEnv "ECLUSE_CACHE__MAX_BYTES" "1073741824" serveOnlyEnvVars
            config <- expectConfig envVars Nothing
            let plan = resolveRuntimePlan roomyHeapOverride noCgroup ghcrtsBoundPosture
                verdictUnder effective =
                    refusalsOf (resolveBootPlan BootWithoutPipeline (bootInputsFor envVars Nothing config effective))
            verdictUnder (appliedRuntimePlan noCgroup plan ghcrtsBoundPosture) `shouldBe` Right ()
            case verdictUnder (reconcileRuntimePlan noCgroup plan ghcrtsBoundPosture) of
                Left [MemoryPlanOverrideUnsafe violations] ->
                    violations `shouldSatisfy` any (T.isInfixOf "cache.maxBytes")
                other -> expectationFailure ("expected the measured posture to refuse, got: " <> show other)

    describe "pilotRefusalWarnings -- the one refusal past the shared plan" $
        for_ [([], [wouldRefuse "ecluse pilot" PilotWithoutEcosystem]), (staticEnvVars, [])] $ \(mounts, expected) ->
            it ("reports " <> show (length expected) <> " for an advisory store with " <> (if null mounts then "no mount" else "a mount")) $ do
                let envVars = overrideEnv "ECLUSE_ADVISORIES__URL" "s3://advisories/store" mounts
                config <- expectConfig envVars Nothing
                plan <- expectPlan envVars Nothing config noCeiling
                pilotRefusalWarnings plan `shouldBe` expected

    describe "roleRefusalWarnings -- what a checker with no subcommand still reports" $ do
        it "names both split roles the in-memory queue strands, which its own pass boots" $ do
            let envVars = withoutQueueUrl (withObservablePrivate codeArtifactEnvVars)
            config <- expectConfig envVars Nothing
            roleRefusalWarnings BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling)
                `shouldBe` [ wouldRefuse "ecluse proxy --no-worker" (SplitRoleNeedsDurableQueue "ecluse proxy --no-worker")
                           , wouldRefuse "ecluse mirror" (SplitRoleNeedsDurableQueue "ecluse mirror")
                           ]

        it "names the dedicated worker where no mount declares a mirror target" $ do
            config <- expectConfig serveOnlyEnvVars Nothing
            roleRefusalWarnings BootWithoutPipeline (bootInputsFor serveOnlyEnvVars Nothing config noCeiling)
                `shouldBe` [wouldRefuse "ecluse mirror" MirrorRoleWithoutMirroring]

        it "reports all Dredger refusals on a collapsed unsupported topology" $ do
            config <- expectConfig collapsedMirrorEnv Nothing
            roleRefusalWarnings BootWithoutPipeline (bootInputsFor collapsedMirrorEnv Nothing config noCeiling)
                `shouldBe` [ wouldRefuse "ecluse dredger" collapsedMirrorRefusal
                           , wouldRefuse "ecluse dredger" noMaintenanceBackend
                           , wouldRefuse "ecluse dredger" privateInventoryRefusal
                           , wouldRefuse "ecluse dredger --dry-run" collapsedMirrorRefusal
                           , wouldRefuse "ecluse dredger --dry-run" noMaintenanceBackend
                           , wouldRefuse "ecluse dredger --dry-run" privateInventoryRefusal
                           ]

        it "names the Dredger on a mirror target this build has no maintenance backend for" $ do
            -- The writing roles boot on such a target and log nothing, so this line is where an
            -- operator who never runs the Dredger against it still learns that they cannot.
            let envVars = withDredgeablePrivate staticEnvVars
            config <- expectConfig envVars Nothing
            roleRefusalWarnings BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling)
                `shouldBe` [ wouldRefuse "ecluse dredger" noMaintenanceBackend
                           , wouldRefuse "ecluse dredger --dry-run" noMaintenanceBackend
                           ]

        it "omits the role the caller already reported for" $ do
            let envVars = withoutQueueUrl (withObservablePrivate codeArtifactEnvVars)
            config <- expectConfig envVars Nothing
            roleRefusalWarnings (BootMirrorPipeline MirrorOnly) (bootInputsFor envVars Nothing config noCeiling)
                `shouldBe` [wouldRefuse "ecluse proxy --no-worker" (SplitRoleNeedsDurableQueue "ecluse proxy --no-worker")]

        it "reports nothing where every role boots the configuration" $ do
            let envVars = withObservablePrivate codeArtifactEnvVars
            config <- expectConfig envVars Nothing
            roleRefusalWarnings BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling) `shouldBe` []

        it "names both Dredger modes when the private registry has no inventory backend" $ do
            let envVars = [("ECLUSE_MOUNTS__NPM__PRIVATE_UPSTREAM__REGISTRY__URL", "https://private.example.test/")] <> withoutPrivateUpstreamUrl codeArtifactEnvVars
            config <- expectConfig envVars Nothing
            roleRefusalWarnings BootWithoutPipeline (bootInputsFor envVars Nothing config noCeiling)
                `shouldMatchList` [wouldRefuse "ecluse dredger" privateInventoryRefusal, wouldRefuse "ecluse dredger --dry-run" privateInventoryRefusal]

-- | One warning line as a checker prints it: the command that refuses, and the refusal itself.
wouldRefuse :: Text -> BootError -> Text
wouldRefuse invocation err = invocation <> " would refuse to boot: " <> renderBootError err

-- | The npm mount mirroring where it reads: a writing role's advisory, the Dredger's refusal.
collapsedMirrorEnv :: [(String, String)]
collapsedMirrorEnv = collapsingMirrorTarget staticEnvVars

mirrorCollapseAdvisory :: Advisory
mirrorCollapseAdvisory = MirrorTargetOnPrivateUpstream Npm Npm (unsafeRegistryUrl privateUpstreamUrl)

-- | A plan resolution reduced to its verdict, because 'BootPlan' holds records of functions no assertion compares.
refusalsOf :: BootReport -> Either [BootError] ()
refusalsOf = void . brOutcome

-- | staticEnvVars with the mirror target and its write token dropped: the mount serves only.
serveOnlyEnvVars :: [(String, String)]
serveOnlyEnvVars =
    withoutMirrorTargetUrl (filter ((/= "ECLUSE_MOUNTS__NPM__MIRROR_TARGET__REGISTRY__TOKEN") . fst) staticEnvVars)

-- | The preamble's first line when no document exists at the default path.
absentDocumentLine :: Text
absentDocumentLine = "Config document: none at /etc/ecluse/config.yaml (defaults and environment only)"

-- | No cgroup of either kind, so the plan's heap ceiling rests on the configured override alone.
noCgroup :: CgroupLimits
noCgroup = CgroupLimits{cgCpuCores = Nothing, cgMemoryMaxBytes = Nothing}

-- | A 4 GiB configured ceiling on four cores, which a 256 MiB live posture falls well short of.
roomyHeapOverride :: RuntimeOverrides
roomyHeapOverride = RuntimeOverrides{roCores = Just 4, roCoresCeiling = Nothing, roMaxHeapBytes = Just (4096 * mib)}

-- | An operator @GHCRTS -M256m@ binding the heap below the plan, with the capability count unchanged.
ghcrtsBoundPosture :: RtsPosture
ghcrtsBoundPosture =
    RtsPosture
        { rpCapabilities = 4
        , rpProcessors = 4
        , rpAllocAreaBytes = 4 * mib
        , rpNurseryChunkBytes = Nothing
        , rpMaxHeapBytes = Just (256 * mib)
        }

-- | A 256 MiB pod on four capabilities: the computed tenants shed to fit, and nothing refuses.
tightPod :: EffectiveRuntimePlan
tightPod =
    noCeiling
        { erpCapabilities = EffectiveAxis{axDesired = 4, axObserved = 4, axProvenance = FromCgroup}
        , erpMaxHeapBytes =
            EffectiveAxis{axDesired = Just (256 * mib), axObserved = Just (256 * mib), axProvenance = FromCgroup}
        }

-- | The provenance clause every memory-plan line carries with no heap-ceiling datapoint.
fallbackClause :: Text
fallbackClause = " (built-in default, no heap-ceiling datapoint)"
