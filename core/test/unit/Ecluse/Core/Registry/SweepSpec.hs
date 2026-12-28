-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Cycle permissions, retries, traversal, and pacing through recorded store effects.
module Ecluse.Core.Registry.SweepSpec (spec) where

import Data.Conduit (yield)
import Data.List (lookup)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Hspec
import UnliftIO.Exception (throwIO, try)

import Ecluse.Core.Cve (AdvisoryRange (..), CveLookup (cveCoveredNames), CveQueryFault (CveQueryFault))
import Ecluse.Core.Cve.Types (DbEtag (DbEtag))
import Ecluse.Core.Ecosystem (Ecosystem (Npm, RubyGems))
import Ecluse.Core.Fault (TransportCause (TransportTimeout), transportFault)
import Ecluse.Core.Osv.Types (UpperBound (Unbounded))
import Ecluse.Core.Package (PackageName, mkPackageName, unscopedName)
import Ecluse.Core.Registry.Adapter (adapterProjectName)
import Ecluse.Core.Registry.Maintenance (
    ConsentVerdict (ConsentGranted, ConsentWithheld),
    RetryAdvice (RetryWorthwhile),
    StoreClass (StoreDestroyable, StorePreserved),
    StoreCursor (writeCursor),
    StoreFacts (factBudget, factNameAlphabet),
    StoreFault (StoreFault, faultRetry, faultTransport),
    StoreMaintenance (classifyStore, deleteVersions, enumerateVersions, listPackagesIn, readStoreManifest, storeCursor, verifyConsent),
    StoreObservation (obVerifyConsent),
    StoredVersion,
    VersionOutcome (VersionRefused),
    meteredMaintenance,
    protocolFault,
    storeRefusal,
    storedVersion,
 )
import Ecluse.Core.Registry.Maintenance.Budget (
    BudgetPort (budgetPaced),
    QuotaDimension (StoreRequests),
    QuotaOrigin (QuotaDeclared),
    QuotaScope,
    RequestGate (gateSpend),
    RequestKind (ListingPage, PermissionRead),
    RequestTally,
    StoreBudget (bgCosts, bgOrigin, bgQuotas, bgScope),
    mkQuotaScope,
    paceOf,
    requestKinds,
    tallyCounts,
    undeclaredBudget,
 )
import Ecluse.Core.Registry.Maintenance.NameSpace (
    NamePrefix,
    inBucket,
    mkNameAlphabet,
    parseNamePrefix,
    renderNamePrefix,
 )
import Ecluse.Core.Registry.Npm.Adapter (npmAdapter)
import Ecluse.Core.Registry.Sweep (paceAtCeiling, storeBudgets, sweepCycle, withStoreRetry)
import Ecluse.Core.Registry.Sweep.Candidates (candidateSet, inCandidates)
import Ecluse.Core.Registry.Sweep.Outcome (
    CycleHalt (HaltConsentWithheld, HaltDeletionCap, HaltStoreFault, HaltStorePreserved),
    CycleOutcome (outcomeEvidence, outcomeHalt, outcomePrerequisites, outcomeTally),
    EvidenceGaps (gapAdvisoryGeneration, gapManifests),
    PrerequisiteStatus (PrerequisiteMet, PrerequisiteUnmet, PrerequisiteUnread),
    SweepTally (tallyDeleted, tallyExamined, tallyGuardSkipped, tallyKept),
    TargetPrerequisites (tpClassification, tpConsent),
    outcomeComplete,
    prerequisitesMet,
    unreadUpstream,
 )
import Ecluse.Core.Registry.Sweep.Types (
    SweepMount (smConfigured, smEcosystem, smFirstParty, smRuleDeps, smUpstream),
    SweepPacing (swpChunkPause, swpChunkSize, swpCyclePause, swpCycleWindow, swpDeletionCap, swpShape),
    SweepPorts (sweepBudget, sweepDelay, sweepNow),
    SweepShape (SweepCandidates, SweepEverything),
    deletingCache,
 )
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamEvidence (UpstreamEvidence), UpstreamFacts (UpstreamAbsent, UpstreamSilent, UpstreamYanked), UpstreamWalk (uwCompleted, uwOutpaces, uwUnread, uwVisits), recheckedEvery, yankListEvidence)
import Ecluse.Core.Rules (RuleDeps (rdAdvisoryDatabase, rdAdvisoryFreshness), prepare)
import Ecluse.Core.Rules.Freshness (AdvisoryFreshness (AdvisoryFresh, AdvisoryUndated))
import Ecluse.Core.Rules.Types (DenyIfCveParams (..), DenyIfEpssParams (..), FailureAlignment (FailDeny, FailNoDecision), PrecededRule (PrecededRule), Rule (DenyByIdentity, DenyIfCve, DenyIfEpss, DenyIfYanked), RuleReach (AdmissionAndRevocation))
import Ecluse.Core.Version (Version, mkVersion)
import Ecluse.Test.Cve (countingCoveredNames, fakeCveLookup, unscoredEpssCases)
import Ecluse.Test.Maintenance (
    FakeStore (fakeMaintenance, fakeObservation, readFakeContents, readFakeCursor),
    FakeStoreConfig (..),
    defaultFakeStoreConfig,
    heldVersions,
    newFakeStore,
    seededStoreConfig,
    withBucket,
 )
import Ecluse.Test.Package (npmVersion, sampleManifest, unscopedNpm)
import Ecluse.Test.Rules (atDefaultPrecedence, denyRule, inertRuleDeps, servingRuleDeps, shippedRemediation, staticAdvisoryDatabase)
import Ecluse.Test.Support (TestContractEscape (TestContractEscape))
import Ecluse.Test.Sweep (
    RecordedSweep (..),
    previewMount,
    previewingReport,
    recordingPorts,
    recordingPortsUnder,
    testMount,
    testPacing,
    walkAnswering,
    withPrivateCache,
 )

spec :: Spec
spec = do
    permissionSpec
    previewSpec
    retrySpec
    candidateCycleSpec
    upstreamWalkSpec
    fullWalkSpec
    budgetSpec
    epssSpec
    pacingSpec
    generationSpec
    candidateMemoSpec

permissionSpec :: Spec
permissionSpec = describe "consent and classification" $ do
    it "halts the cycle when the store carries no consent marker, naming the backend" $ do
        store <- seededStore
        let withheld = withStore store (\h -> h{verifyConsent = pure (Right (ConsentWithheld "set permitDeletion to true"))})
        (rec', outcome) <- runCycle testPacing withheld
        outcomeHalt outcome `shouldBe` Just (HaltConsentWithheld Npm "fake" "set permitDeletion to true")
        errors <- recErrors rec'
        errors `shouldSatisfy` any (T.isInfixOf "carries no deletion consent marker")

    it "halts the cycle when the store refills itself, so a delete would change nothing" $ do
        store <- seededStore
        let preserved = withStore store (\h -> h{classifyStore = pure (Right (StorePreserved "it has an upstream"))})
        (_, outcome) <- runCycle testPacing preserved
        outcomeHalt outcome `shouldBe` Just (HaltStorePreserved Npm "fake" "it has an upstream")

    it "deletes nothing without consent, so the next request still serves the revoked version" $ do
        (outcome, held) <- unreadableCycle (\h -> h{verifyConsent = pure (Right (ConsentWithheld "attach it"))})
        outcomeHalt outcome `shouldBe` Just (HaltConsentWithheld Npm "fake" "attach it")
        tallyDeleted (outcomeTally outcome) `shouldBe` 0
        held `shouldBe` [npmVersion "1.0.0"]

    it "deletes nothing from a store that refills itself, so the next request still serves it" $ do
        (outcome, held) <- unreadableCycle (\h -> h{classifyStore = pure (Right (StorePreserved "it has an upstream"))})
        outcomeHalt outcome `shouldBe` Just (HaltStorePreserved Npm "fake" "it has an upstream")
        tallyDeleted (outcomeTally outcome) `shouldBe` 0
        held `shouldBe` [npmVersion "1.0.0"]

    it "deletes on identity alone once both guards pass, so the next request 404s" $ do
        (outcome, held) <- unreadableCycle id
        outcomeHalt outcome `shouldBe` Nothing
        tallyDeleted (outcomeTally outcome) `shouldBe` 1
        held `shouldBe` []

    it "reads both at every cycle start, for each target, so nothing stale decides a delete" $ do
        store <- seededStore
        reads' <- newIORef (0 :: Int)
        rec' <- recordingPorts generation
        let counting h =
                h
                    { verifyConsent = modifyIORef' reads' (+ 1) >> pure (Right ConsentGranted)
                    , classifyStore = modifyIORef' reads' (+ 1) >> pure (Right StoreDestroyable)
                    }
            -- No rule condemns anything here, so the only reads are the two each target opens with.
            mount = testMount (withStore store counting) [] []
        replicateM_ 2 (void (sweepCycle testPacing (recPorts rec') [mount]))
        readIORef reads' `shouldReturn` 8

-- A preview holds the store's observing calls and an execution that counts, so it reaches no
-- delete and no marker. The two standing permissions become findings rather than halts.
previewSpec :: Spec
previewSpec = describe "a preview cycle" $ do
    it "enumerates and counts without the consent marker, reporting it unmet" $ do
        store <- newFakeStore seededConfig{fakeConsent = ConsentWithheld "attach it"}
        (rec', outcome) <- previewCycle testPacing store
        outcomeHalt outcome `shouldBe` Nothing
        tallyDeleted (outcomeTally outcome) `shouldBe` 1
        -- The mirror and the private cache each report their own, in mount order.
        map tpConsent (outcomePrerequisites outcome) `shouldBe` replicate 2 (PrerequisiteUnmet "attach it")
        warnings <- recWarnings rec'
        warnings `shouldSatisfy` any (T.isInfixOf "deletion consent is not met: attach it")

    it "reports a store that refills itself rather than refusing to sweep it" $ do
        store <- newFakeStore seededConfig{fakeClass = StorePreserved "it has an upstream"}
        (_, outcome) <- previewCycle testPacing store
        outcomeHalt outcome `shouldBe` Nothing
        map tpClassification (outcomePrerequisites outcome)
            `shouldBe` replicate 2 (PrerequisiteUnmet "it has an upstream")

    it "leaves every version in the store, because it holds nothing that deletes" $ do
        store <- newFakeStore seededConfig{fakeConsent = ConsentWithheld "attach it"}
        seeded <- readFakeContents store
        (_, outcome) <- previewCycle testPacing store
        tallyDeleted (outcomeTally outcome) `shouldBe` 1
        readFakeContents store `shouldReturn` seeded

    it "counts the names the first-party belt shields apart from what it would delete" $ do
        store <- seededStore
        rec' <- recordingPortsUnder previewingReport generation
        outcome <-
            sweepCycle
                testPacing
                (recPorts rec')
                [(previewMountFor store){smFirstParty = (== unscopedNpm "left-pad")}]
        tallyGuardSkipped (outcomeTally outcome) `shouldBe` 1
        tallyDeleted (outcomeTally outcome) `shouldBe` 0

    it "walks from the first bucket and leaves the store's own marker where it was" $ do
        store <- newFakeStore bucketedConfig
        withBucket "l" $ \completed -> do
            traverse_ (\cursor -> void (writeCursor cursor completed)) (storeCursor (fakeMaintenance store))
            (_, outcome) <- previewCycle walkPacing store
            tallyExamined (outcomeTally outcome) `shouldBe` 2
            readFakeCursor store `shouldReturn` Just completed

    it "reads as complete though a prerequisite it reported is unmet" $ do
        store <- newFakeStore seededConfig{fakeConsent = ConsentWithheld "attach it"}
        (_, outcome) <- previewCycle testPacing store
        outcomeComplete outcome `shouldBe` True
        all prerequisitesMet (outcomePrerequisites outcome) `shouldBe` False

    it "reads as partial when a rule that reads advisories decided without a generation" $ do
        store <- seededStore
        rec' <- recordingPortsUnder previewingReport generation
        let unloaded =
                (previewMountFor store)
                    { smRuleDeps = inertRuleDeps
                    , smConfigured = [DenyByIdentity "left-pad", DenyIfCve (DenyIfCveParams 8.0 FailDeny)]
                    }
        outcome <- sweepCycle testPacing (recPorts rec') [unloaded]
        gapAdvisoryGeneration (outcomeEvidence outcome) `shouldBe` 1
        outcomeComplete outcome `shouldBe` False
        info <- recInfo rec'
        info `shouldSatisfy` any (T.isInfixOf "counted from partial evidence")

    it "reads as complete without a generation where no rule reads one" $ do
        store <- seededStore
        rec' <- recordingPortsUnder previewingReport generation
        outcome <-
            sweepCycle testPacing (recPorts rec') [(previewMountFor store){smRuleDeps = inertRuleDeps}]
        outcomeComplete outcome `shouldBe` True

    it "reads both standing permissions as met where the store carries them" $ do
        store <- seededStore
        (_, outcome) <- previewCycle testPacing store
        map tpConsent (outcomePrerequisites outcome) `shouldBe` replicate 2 PrerequisiteMet
        map tpClassification (outcomePrerequisites outcome) `shouldBe` replicate 2 PrerequisiteMet

    it "carries on when a standing permission could not be read, and reports that as well" $ do
        -- Nothing a preview reads settles the permission, which is a finding rather than an end to
        -- the enumeration: the counts still stand and the status still follows completeness.
        store <- seededStore
        rec' <- recordingPortsUnder previewingReport generation
        outcome <- sweepCycle testPacing (recPorts rec') [unreadableConsent store]
        outcomeHalt outcome `shouldBe` Nothing
        tallyDeleted (outcomeTally outcome) `shouldBe` 1
        outcomeComplete outcome `shouldBe` True
        map tpConsent (outcomePrerequisites outcome) `shouldSatisfy` all unread
        warnings <- recWarnings rec'
        warnings `shouldSatisfy` any (T.isInfixOf "deletion consent could not be read")
  where
    walkPacing = testPacing{swpShape = SweepEverything}
    bucketedConfig = seededConfig{fakeFacts = (fakeFacts seededConfig){factNameAlphabet = mkNameAlphabet "lx"}}

    unread = \case
        PrerequisiteUnread _ -> True
        _ -> False

-- A preview whose consent read alone faults, so the listing it walks still answers.
unreadableConsent :: FakeStore -> SweepMount
unreadableConsent store =
    (previewMount observing [denyRule] [DenyByIdentity "left-pad"]){smRuleDeps = loadedDeps}
  where
    observing =
        (fakeObservation store)
            { obVerifyConsent = pure (Left (protocolFault "the store did not answer the consent read"))
            }

-- A cycle over the store's observing calls alone, under a generation the rules can read, so a
-- complete preview is one whose only open question is the permission it reported.
previewCycle :: SweepPacing -> FakeStore -> IO (RecordedSweep, CycleOutcome)
previewCycle pacing store = do
    rec' <- recordingPortsUnder previewingReport generation
    outcome <- sweepCycle pacing (recPorts rec') [previewMountFor store]
    pure (rec', outcome)

previewMountFor :: FakeStore -> SweepMount
previewMountFor store =
    (previewMount (fakeObservation store) [denyRule] [DenyByIdentity "left-pad"])
        { smRuleDeps = loadedDeps
        }

-- A generation the sweep can read, which leaves the identity half to pin the candidate names.
loadedDeps :: RuleDeps
loadedDeps = servingRuleDeps (DbEtag "etag-1") (fakeCveLookup [])

-- One retry after the wait the fault itself advises. A fault that survives it halts the cycle,
-- and the next cycle re-attempts, so an outage reports once per interval and clears on its own.
retrySpec :: Spec
retrySpec = describe "withStoreRetry" $ do
    it "answers straight through when the call succeeds" $
        retrying (pure (Right ('a' :: Char))) $ \rec' outcome -> do
            outcome `shouldBe` Right 'a'
            recDelays rec' `shouldReturn` 0

    it "retries once after a fault worth another attempt, then answers" $ do
        attempts <- newIORef (0 :: Int)
        let flaky = do
                n <- atomicModifyIORef' attempts (\k -> (k + 1, k))
                pure (if n == 0 then Left retryable else Right 'a')
        retrying flaky $ \rec' outcome -> do
            outcome `shouldBe` Right 'a'
            recDelays rec' `shouldReturn` 1

    it "halts the cycle on a fault that survives the retry" $
        retrying (pure (Left retryable :: Either StoreFault Char)) $ \rec' outcome -> do
            outcome `shouldSatisfy` isLeft
            recDelays rec' `shouldReturn` 1

    it "does not retry a fault whose own advice says another attempt is futile" $ do
        attempts <- newIORef (0 :: Int)
        let futile = modifyIORef' attempts (+ 1) >> pure (Left (protocolFault "it never decodes") :: Either StoreFault Char)
        retrying futile $ \rec' _ -> do
            readIORef attempts `shouldReturn` 1
            recDelays rec' `shouldReturn` 0

    it "warns while it retries, and reserves the error line for the halt after one" $
        -- A retry that clears leaves the cycle running, so it is not something an operator must
        -- act on. Only a fault that survived the retry is.
        retrying (pure (Left retryable :: Either StoreFault Char)) $ \rec' _ -> do
            warnings <- recWarnings rec'
            warnings `shouldSatisfy` any (T.isInfixOf "retrying a call against the")
            recErrors rec' `shouldReturn` []

    it "names the backend on the halt a surviving fault raises, not the ecosystem alone" $
        retrying (pure (Left retryable :: Either StoreFault Char)) $ \_ outcome ->
            case outcome of
                Left (HaltStoreFault Npm backend detail) -> do
                    backend `shouldBe` "fake"
                    -- The cause reads as what happened, never as a constructor name.
                    detail `shouldSatisfy` T.isInfixOf "the peer did not answer in time"
                _ -> expectationFailure "expected a store-fault halt naming the backend"
  where
    retryable = StoreFault{faultTransport = transportFault TransportTimeout "no answer", faultRetry = RetryWorthwhile}

    retrying call assert' = do
        rec' <- recordingPorts generation
        store <- seededStore
        outcome <- withStoreRetry testPacing (recPorts rec') (testMount (fakeMaintenance store) [] []) call
        assert' rec' outcome

-- The default shape carries only the names an advisory or an identity deny can have changed,
-- so the store's listing bounds the cycle and the candidate set bounds the metadata reads.
candidateCycleSpec :: Spec
candidateCycleSpec = describe "the candidate cycle" $ do
    it "decides only the names the candidate set carries" $ do
        store <- seededStore
        (_, outcome) <- runCycleWith store [DenyByIdentity "left-pad"]
        tallyExamined (outcomeTally outcome) `shouldBe` 1
        tallyDeleted (outcomeTally outcome) `shouldBe` 1

    it "examines nothing when no name in the store is a candidate" $ do
        store <- seededStore
        (_, outcome) <- runCycleWith store [DenyByIdentity "not-in-this-store"]
        outcomeTally outcome `shouldSatisfy` \t -> tallyExamined t == 0 && tallyKept t == 0
        outcomeHalt outcome `shouldBe` Nothing

    it "reports once that no advisory generation is loaded, and still sweeps the identity half" $ do
        store <- seededStore
        rec' <- recordingPorts Nothing
        let configured = [shippedRemediation, DenyByIdentity "left-pad"]
        outcome <- sweepCycle testPacing (recPorts rec') [testMount (fakeMaintenance store) [denyRule] configured]
        tallyDeleted (outcomeTally outcome) `shouldBe` 1
        errors <- recErrors rec'
        length (filter (T.isInfixOf "no advisory database generation is loaded") errors) `shouldBe` 1

    it "says nothing about the advisory database for a mount whose rules never read one" $ do
        -- An identity deny names everything it can name without a database, so the missing
        -- generation costs this mount no coverage and is no operator's problem.
        store <- seededStore
        rec' <- recordingPorts Nothing
        outcome <- sweepCycle testPacing (recPorts rec') [testMount (fakeMaintenance store) [denyRule] [DenyByIdentity "left-pad"]]
        tallyDeleted (outcomeTally outcome) `shouldBe` 1
        errors <- recErrors rec'
        errors `shouldSatisfy` (not . any (T.isInfixOf "no advisory database generation is loaded"))

    it "closes a completed cycle with its counts on a routine line" $ do
        store <- seededStore
        (rec', _) <- runCycleWith store [DenyByIdentity "left-pad"]
        info <- recInfo rec'
        info `shouldSatisfy` any (T.isInfixOf "mirror sweep cycle complete: examined 1, deleted 1")

    it "reports a halted cycle on a line an operator must act on" $ do
        store <- seededStore
        let withheld = withStore store (\h -> h{verifyConsent = pure (Right (ConsentWithheld "attach it"))})
        (rec', _) <- runCycle testPacing withheld
        errors <- recErrors rec'
        errors `shouldSatisfy` any (T.isInfixOf "mirror sweep cycle halted")

-- What an opted-in mount's public evidence adds to a candidate cycle, and what a silent registry costs it.
upstreamWalkSpec :: Spec
upstreamWalkSpec = describe "a mount that reads public withdrawals" $ do
    it "visits every stored name when each package's own document is the evidence" $ do
        (_, outcome) <- cycleWith (pure (walkAnswering (const (pure UpstreamSilent))))
        tallyExamined (outcomeTally outcome) `shouldBe` 2

    it "visits only the names the registry's list carries when it keeps one" $ do
        (_, outcome) <- cycleWith (pure (walkAnswering (const (pure UpstreamSilent))){uwVisits = (== unscopedNpm "left-pad")})
        tallyExamined (outcomeTally outcome) `shouldBe` 1

    it "opens the evidence once per cycle, however many buckets it walks" $ do
        opened <- newIORef (0 :: Int)
        void (cycleWith (walkAnswering (const (pure UpstreamSilent)) <$ modifyIORef' opened (+ 1)))
        readIORef opened `shouldReturn` 1

    for_ [("could not be read", pure (walkAnswering (const (pure UpstreamSilent))){uwVisits = const False, uwUnread = Just "HTTP 503"}), ("threw", throwIO (TestContractEscape "the reader threw"))] $ \(label, open) ->
        it ("completes the cycle with one gap and one warning when the list " <> label) $ do
            (rec', outcome) <- cycleWith open
            outcomeHalt outcome `shouldBe` Nothing
            outcomeEvidence outcome `shouldBe` unreadUpstream
            length <$> recWarnings rec' `shouldReturn` 1

    for_ [("a cycle that reached the last bucket", id, 1), ("no cycle that halted", withFault, 0 :: Int)] $ \(label, config, expected) ->
        it ("reports complete " <> label) $ do
            completed <- newIORef 0
            store <- newFakeStore (config seededConfig)
            rec' <- recordingPorts generation
            let walk = (walkAnswering (const (pure UpstreamSilent))){uwCompleted = modifyIORef' completed (+ 1)}
            void (sweepCycle testPacing (recPorts rec') [(testMount (fakeMaintenance store) [] []){smUpstream = Just (UpstreamEvidence (pure walk))}])
            readIORef completed `shouldReturn` expected

    it "reports no walk complete that a stored marker resumed part way" $ do
        completed <- newIORef (0 :: Int)
        store <- newFakeStore (bucketedBy "lx")
        for_ (storeCursor (fakeMaintenance store)) $ \cursor ->
            traverse_ (writeCursor cursor) (parseNamePrefix (mkNameAlphabet "lx") "l")
        rec' <- recordingPorts generation
        let walk = (walkAnswering (const (pure UpstreamSilent))){uwCompleted = modifyIORef' completed (+ 1)}
            mount = (testMount (fakeMaintenance store) [] []){smUpstream = Just (UpstreamEvidence (pure walk))}
        counts <- replicateM 2 (sweepCycle testPacing{swpShape = SweepEverything} (recPorts rec') [mount] >> readIORef completed)
        counts `shouldBe` [0, 1]

    for_ [(True, 0.2), (False, 30)] $ \(outpaces, expected) ->
        it ("runs at " <> (if outpaces then "the ceiling" else "the measured pace") <> " when the walk " <> (if outpaces then "outpaces" else "matches") <> " the last measure") $ do
            store <- newFakeStore seededConfig{fakeFacts = pacedFacts}
            rec' <- recordingPorts generation
            budgetPaced (sweepBudget (recPorts rec')) (Map.singleton pacedScope (paceOf (Map.singleton ListingPage 30)))
            let probing = (walkAnswering (const (gateSpend (recGateFor rec' pacedScope) ListingPage $> UpstreamSilent))){uwOutpaces = outpaces}
            void (sweepCycle testPacing (recPorts rec') [(testMount (fakeMaintenance store) [denyRule] []){smUpstream = Just (UpstreamEvidence (pure probing))}])
            take 1 <$> recBudgetWaits rec' `shouldReturn` [expected]
    it "deletes a stored gem version only where the list marks it and the gem's document has dropped it" $ do
        -- 13.0.4 lost one platform's file, and 12.0.0 is missing from the document with no mark.
        let versions = map (mkVersion RubyGems) ["12.0.0", "13.0.4", "13.0.5", "13.0.6"]
            offered = sampleManifest rake (map (mkVersion RubyGems) ["13.0.4", "13.0.6"])
            marked = Map.singleton rake (fromList ["13.0.4", "13.0.5"])
        store <- newFakeStore (seededStoreConfig [(rake, versions), (mkPackageName RubyGems Nothing "rack", versions)]){fakeManifests = Map.singleton rake (sampleManifest rake versions)}
        rules <- prepare inertRuleDeps [atDefaultPrecedence DenyIfYanked]
        rec' <- recordingPorts generation
        let evidence = yankListEvidence (const pass) (pure (Right marked)) (const (pure (Right offered)))
            mount = (testMount (fakeMaintenance store) rules [DenyIfYanked]){smEcosystem = RubyGems, smUpstream = Just evidence}
        outcome <- sweepCycle testPacing (recPorts rec') [mount]
        outcomeHalt outcome `shouldBe` Nothing
        tallyExamined (outcomeTally outcome) `shouldBe` 4
        heldVersions rake store `shouldReturn` map (mkVersion RubyGems) ["12.0.0", "13.0.4", "13.0.6"]

    it "tries a refused delete again next cycle, with no recheck due" $ do
        let version = npmVersion "1.0.0"
            name = unscopedNpm "left-pad"
        store <- newFakeStore (seededStoreConfig [(name, [version])]){fakeManifests = Map.singleton name (sampleManifest name [version])}
        attempts <- newIORef (0 :: Int)
        rules <- prepare inertRuleDeps [atDefaultPrecedence DenyIfYanked]
        rec' <- recordingPorts generation
        evidence <- recheckedEvery 86400 (sweepNow (recPorts rec')) (UpstreamEvidence (pure (walkAnswering (const (pure (UpstreamYanked (fromList ["1.0.0"])))))))
        let handle = fakeMaintenance store
            refusing = handle{deleteVersions = \_ _ selected -> modifyIORef' attempts (+ 1) $> [(storedVersion v, VersionRefused (storeRefusal "BUSY" "try later")) | v <- selected]}
        replicateM_ 3 (sweepCycle testPacing (recPorts rec') [(testMount refusing rules [DenyIfYanked]){smUpstream = Just evidence}])
        readIORef attempts `shouldReturn` 3

    it "deletes a withdrawn copy once a rule ahead of the yank deny can vet it, with no recheck due" $ do
        let version = npmVersion "1.0.0"
            names = map unscopedNpm ["left-pad", "lodash"]
            answer name = if name == unscopedNpm "left-pad" then UpstreamYanked (fromList ["1.0.0"]) else UpstreamAbsent
            configured = [DenyIfCve (DenyIfCveParams 8.0 FailDeny), DenyIfYanked]
            loaded = servingRuleDeps (DbEtag "etag-1") (fakeCveLookup [])
        store <- newFakeStore (seededStoreConfig [(name, [version]) | name <- names]){fakeManifests = Map.fromList [(name, sampleManifest name [version]) | name <- names]}
        asked <- newIORef []
        rec' <- recordingPorts generation
        evidence <- recheckedEvery 86400 (sweepNow (recPorts rec')) (UpstreamEvidence (pure (walkAnswering (\name -> modifyIORef' asked (name :) $> answer name))))
        held <- forM [inertRuleDeps, loaded] $ \deps -> do
            rules <- prepare deps [PrecededRule 400 AdmissionAndRevocation (DenyIfCve (DenyIfCveParams 8.0 FailDeny)), atDefaultPrecedence DenyIfYanked]
            void (sweepCycle testPacing (recPorts rec') [(testMount (fakeMaintenance store) rules configured){smRuleDeps = deps, smUpstream = Just evidence}])
            traverse (`heldVersions` store) names
        held `shouldBe` [[[version], [version]], [[], [version]]]
        reverse <$> readIORef asked `shouldReturn` names <> take 1 names

    it "asks again about a withdrawn copy an expired advisory push held back" $ do
        let version = npmVersion "1.0.0"
            name = unscopedNpm "left-pad"
            condemning = servingRuleDeps (DbEtag "etag-1") (fakeCveLookup [("left-pad", advisory "MAL-2026-1" Nothing)])
            configured = [DenyIfCve (DenyIfCveParams 8.0 FailDeny), DenyIfYanked]
        store <- newFakeStore (seededStoreConfig [(name, [version])]){fakeManifests = Map.singleton name (sampleManifest name [version])}
        asked <- newIORef (0 :: Int)
        rules <- prepare condemning [PrecededRule 400 AdmissionAndRevocation (DenyIfCve (DenyIfCveParams 8.0 FailDeny)), atDefaultPrecedence DenyIfYanked]
        rec' <- recordingPorts generation
        evidence <- recheckedEvery 86400 (sweepNow (recPorts rec')) (UpstreamEvidence (pure (walkAnswering (const (modifyIORef' asked (+ 1) $> UpstreamYanked (fromList ["1.0.0"]))))))
        -- The rules decided on a fresh push, and the hand-over reads one that has since expired.
        let expired = condemning{rdAdvisoryFreshness = pure AdvisoryUndated}
        replicateM_ 2 (sweepCycle testPacing (recPorts rec') [(testMount (fakeMaintenance store) rules configured){smRuleDeps = expired, smUpstream = Just evidence}])
        heldVersions name store `shouldReturn` [version]
        readIORef asked `shouldReturn` 2

    it "asks about a withdrawn copy once per recheck in a dry run, which deletes nothing" $ do
        let version = npmVersion "1.0.0"
            name = unscopedNpm "left-pad"
        store <- newFakeStore (seededStoreConfig [(name, [version])]){fakeManifests = Map.singleton name (sampleManifest name [version])}
        asked <- newIORef (0 :: Int)
        rules <- prepare inertRuleDeps [atDefaultPrecedence DenyIfYanked]
        rec' <- recordingPortsUnder previewingReport generation
        evidence <- recheckedEvery 86400 (sweepNow (recPorts rec')) (UpstreamEvidence (pure (walkAnswering (const (modifyIORef' asked (+ 1) $> UpstreamYanked (fromList ["1.0.0"]))))))
        outcomes <- replicateM 3 (sweepCycle testPacing (recPorts rec') [(previewMount (fakeObservation store) rules [DenyIfYanked]){smUpstream = Just evidence}])
        map (tallyDeleted . outcomeTally) outcomes `shouldBe` [1, 0, 0]
        readIORef asked `shouldReturn` 1
  where
    rake = mkPackageName RubyGems Nothing "rake"
    withFault config = config{fakeFault = Just (protocolFault "the store stopped answering")}
    cycleWith open = do
        store <- seededStore
        rec' <- recordingPorts generation
        outcome <- sweepCycle testPacing (recPorts rec') [(testMount (fakeMaintenance store) [] []){smUpstream = Just (UpstreamEvidence open)}]
        pure (rec', outcome)

-- The opt-in shape carries every name instead, which is what covers a rule-configuration change,
-- and it records each completed bucket so a restart re-does at most one.
fullWalkSpec :: Spec
fullWalkSpec = describe "the full walk" $ do
    it "decides every name in the store, candidate or not" $ do
        store <- seededStore
        (_, outcome) <- runCycle walkPacing (fakeMaintenance store)
        tallyExamined (outcomeTally outcome) `shouldBe` 2

    it "clears the marker when the walk completes, so the next cycle starts fresh" $ do
        store <- seededStore
        void (runCycle walkPacing (fakeMaintenance store))
        readFakeCursor store `shouldReturn` Nothing

    it "records each completed bucket, so a restart re-does at most the one in flight" $ do
        store <- newFakeStore (bucketedBy "lx")
        (writes, handle) <- recordingCursor (fakeMaintenance store)
        void (runCycle walkPacing handle)
        map renderNamePrefix <$> writes `shouldReturn` ["l", "x"]

    it "walks every bucket the alphabet gives, so no name falls outside the walk" $ do
        store <- newFakeStore (bucketedBy "lx")
        (_, outcome) <- runCycle walkPacing (fakeMaintenance store)
        tallyExamined (outcomeTally outcome) `shouldBe` 2

    it "walks a store that keeps no marker whole, every cycle" $ do
        store <- newFakeStore seededConfig{fakeKeepsCursor = False}
        (_, outcome) <- runCycle walkPacing (fakeMaintenance store)
        outcomeHalt outcome `shouldBe` Nothing
        tallyExamined (outcomeTally outcome) `shouldBe` 2

    it "halts the cycle when the store's listing stops on a fault" $ do
        store <- newFakeStore seededConfig{fakeFault = Just (protocolFault "the store stopped answering")}
        (_, outcome) <- runCycle walkPacing (fakeMaintenance store)
        outcomeHalt outcome `shouldSatisfy` isStoreFault
  where
    walkPacing = testPacing{swpShape = SweepEverything}

    isStoreFault = \case
        Just HaltStoreFault{} -> True
        _ -> False

-- Both seeded names lead with l, so one bucket holds them and any other is walked empty.
bucketedBy :: [Char] -> FakeStoreConfig
bucketedBy chars = seededConfig{fakeFacts = (fakeFacts seededConfig){factNameAlphabet = mkNameAlphabet chars}}

-- The handle over a cursor that records what the walk wrote to it, so a case reads the buckets in
-- the order they completed rather than only the one left behind.
recordingCursor :: StoreMaintenance -> IO (IO [NamePrefix], StoreMaintenance)
recordingCursor handle = do
    written <- newIORef []
    let recorded cursor =
            cursor{writeCursor = \prefix -> modifyIORef' written (prefix :) >> writeCursor cursor prefix}
    pure (reverse <$> readIORef written, handle{storeCursor = recorded <$> storeCursor handle})

-- The cycle measures what it asked of each store, and paces the next one to land inside the target
-- window. A window the measurement cannot reach warns and leaves the sweep at its ceiling.
budgetSpec :: Spec
budgetSpec = describe "the cycle request budget" $ do
    it "counts what the cycle asked of the store it swept" $ do
        (rec', _) <- meteredCycle testPacing
        counted <- Map.lookup pacedScope <$> recRequests rec'
        fmap (`kinds` ListingPage) counted `shouldBe` Just 1
        -- Consent and classification are read again per target, so the grouped pair costs four.
        fmap (`kinds` PermissionRead) counted `shouldBe` Just 4

    it "says nothing about a window the measured cycle fits" $ do
        (rec', _) <- meteredCycle testPacing
        filter (T.isInfixOf "target cycle window") <$> recWarnings rec' `shouldReturn` []

    it "keeps a package whose metadata read faulted, now that no replay repairs it below" $ do
        store <- newFakeStore seededConfig
        rec' <- recordingPorts generation
        prepared <- prepare inertRuleDeps [atDefaultPrecedence needsManifest]
        let faulting handle = handle{readStoreManifest = const (pure (Left unansweredRead))}
        outcome <- sweepCycle testPacing (recPorts rec') [testMount (faulting (fakeMaintenance store)) prepared [pinsName]]
        contents <- readFakeContents store
        tallyDeleted (outcomeTally outcome) `shouldBe` 0
        map storedVersion (Map.findWithDefault [] (unscopedNpm "left-pad") contents) `shouldBe` [npmVersion "1.0.0"]
        gapManifests (outcomeEvidence outcome) `shouldSatisfy` (> 0)

    it "paces two stores that landed in one pool by the narrower of what each claims" $ do
        store <- newFakeStore seededConfig{fakeFacts = pacedFacts}
        cache <- newFakeStore seededConfig{fakeFacts = pacedFacts{factBudget = pacedBudget{bgQuotas = Map.singleton StoreRequests 4}}}
        let mount = withPrivateCache (deletingCache (fakeMaintenance cache)) (testMount (fakeMaintenance store) [denyRule] [])
        map bgQuotas (storeBudgets [mount]) `shouldBe` [Map.singleton StoreRequests 4]

    it "holds the first cycle to its ceiling before anything has measured one" $ do
        store <- newFakeStore seededConfig{fakeFacts = pacedFacts}
        rec' <- recordingPorts generation
        paceAtCeiling testPacing (recPorts rec') [testMount (fakeMaintenance store) [denyRule] []]
        gateSpend (recGateFor rec' pacedScope) ListingPage
        -- Ten requests a second at half the pool: one fifth of a second each.
        recBudgetWaits rec' `shouldReturn` [0.2]

    it "warns and stays at its ceiling when the window cannot be reached" $ do
        (rec', _) <- meteredCycle testPacing{swpCycleWindow = swpCyclePause testPacing}
        warned <- filter (T.isInfixOf "target cycle window") <$> recWarnings rec'
        warned `shouldSatisfy` any (T.isInfixOf "runs on at that ceiling")

-- One cycle over a store whose capacity the operator declared, with every request it makes passing
-- through the meter the ports read back.
meteredCycle :: SweepPacing -> IO (RecordedSweep, CycleOutcome)
meteredCycle pacing = do
    store <- newFakeStore seededConfig{fakeFacts = pacedFacts}
    rec' <- recordingPorts generation
    let handle = meteredMaintenance (recGateFor rec' pacedScope) (fakeMaintenance store)
    outcome <- sweepCycle pacing (recPorts rec') [testMount handle [denyRule] []]
    pure (rec', outcome)

-- A retryable transport fault on the store's own metadata read. A single-attempt maintenance
-- manager no longer repairs one below the sweep, so it reaches the store-fault policy as a value.
unansweredRead :: StoreFault
unansweredRead =
    StoreFault
        { faultTransport = transportFault TransportTimeout "the store did not answer the metadata read"
        , faultRetry = RetryWorthwhile
        }

-- An identity deny on the package alone, which pins its name into the candidate set.
pinsName :: Rule
pinsName = DenyByIdentity "left-pad"

-- A rule that decides on more than identity, so a metadata read it never gets leaves it abstaining.
needsManifest :: Rule
needsManifest = DenyIfCve (DenyIfCveParams 8.0 FailNoDecision)

pacedFacts :: StoreFacts
pacedFacts = (fakeFacts defaultFakeStoreConfig){factBudget = pacedBudget}

-- A store whose operator declared ten requests a second, which is capacity enough to pace against.
pacedBudget :: StoreBudget
pacedBudget =
    undeclaredBudget
        { bgScope = pacedScope
        , bgQuotas = Map.singleton StoreRequests 10
        , bgOrigin = QuotaDeclared
        , bgCosts = Map.fromList [(kind, Map.singleton StoreRequests 1) | kind <- requestKinds]
        }

pacedScope :: QuotaScope
pacedScope = mkQuotaScope "store.example.test"

kinds :: RequestTally -> RequestKind -> Int
kinds tally kind = sum [count | (counted, count) <- tallyCounts tally, counted == kind]

pacingSpec :: Spec
pacingSpec = describe "cycle chunk pacing" $ do
    it "pauses before the second name, though each arrived on its own page" $
        assertPacing SweepCandidates 1 "" [["a"], ["b"]] ["a", "b"] [("a", 0), ("b", 1)]

    it "carries a partial chunk across short pages without a trailing pause" $
        assertPacing
            SweepCandidates
            2
            ""
            [["a"], ["b"], ["c", "d"]]
            ["a", "b", "c", "d"]
            [("a", 0), ("b", 0), ("c", 1), ("d", 1)]

    it "keeps progress across empty pages and filters before counting" $
        assertPacing
            SweepCandidates
            2
            ""
            [[], ["a", "x"], [], ["y"], ["b"], [], ["c"], []]
            ["a", "b", "c"]
            [("a", 0), ("b", 0), ("c", 1)]

    it "does not pause for an empty listing" $
        assertPacing SweepCandidates 1 "" [[], []] [] []

    it "does not pause for pages containing no candidates" $
        assertPacing SweepCandidates 1 "" [["x"], [], ["y"]] [] []

    it "carries a completed chunk across empty candidate buckets" $
        assertPacing SweepCandidates 1 "abc" [["a"], ["c"]] ["a", "c"] [("a", 0), ("c", 1)]

    it "carries a partial chunk across full-walk buckets" $
        assertPacing
            SweepEverything
            2
            "abcd"
            [["a"], [], ["b"], ["d"]]
            []
            [("a", 0), ("b", 0), ("d", 1)]

    it "paces a full walk within a bucket" $
        assertPacing
            SweepEverything
            1
            ""
            [["a", "b"], [], ["c"]]
            []
            [("a", 0), ("b", 1), ("c", 2)]

    it "retains the single-name fallback for a non-positive chunk size" $
        assertPacing SweepCandidates 0 "" [["a", "b"]] ["a", "b"] [("a", 0), ("b", 1)]

    it "halts at the cap without pausing" $ do
        store <- seededStore
        rec' <- recordingPorts generation
        let pacing = testPacing{swpChunkSize = 1, swpDeletionCap = 1}
        outcome <- sweepCycle pacing (recPorts rec') [testMount (fakeMaintenance store) [denyRule] [DenyByIdentity "left-pad"]]
        outcomeHalt outcome `shouldBe` Just (HaltDeletionCap 1 1 Nothing)
        tallyDeleted (outcomeTally outcome) `shouldBe` 1
        recDelays rec' `shouldReturn` 0

    it "shares progress across mounts and resets it for a new cycle" $ do
        stores <- replicateM 2 seededStore
        rec' <- recordingPorts generation
        observed <- newIORef []
        let observe store =
                let handle = fakeMaintenance store
                 in handle
                        { enumerateVersions = \name -> do
                            pauses <- recDelays rec'
                            modifyIORef' observed (pauses :)
                            enumerateVersions handle name
                        }
            mounts = [testMount (observe store) [] [] | store <- stores]
            pacing = testPacing{swpShape = SweepEverything, swpChunkSize = 3}
        replicateM_ 2 $ do
            outcome <- sweepCycle pacing (recPorts rec') mounts
            outcomeHalt outcome `shouldBe` Nothing
            tallyKept (outcomeTally outcome) `shouldBe` 4
        reverse <$> readIORef observed `shouldReturn` [0, 0, 0, 1, 1, 1, 1, 2]
        recDelays rec' `shouldReturn` 2

assertPacing :: SweepShape -> Int -> String -> [[Text]] -> [Text] -> [(Text, Int)] -> Expectation
assertPacing shape chunkSize alphabet pages candidates expected = do
    let names = map unscopedNpm (concat pages)
        config =
            (storeConfigFor names)
                { fakeFacts = (fakeFacts seededConfig){factNameAlphabet = mkNameAlphabet alphabet}
                }
    store <- newFakeStore config
    rec' <- recordingPorts generation
    observed <- newIORef []
    let base = fakeMaintenance store
        handle =
            base
                { listPackagesIn = \prefix -> do
                    -- The walk joins both inventories, so it reads a bucket whole before it
                    -- decides any name in it. Pacing still counts names rather than pages.
                    forM_ pages $ \page -> yield (filter (inBucket prefix) (map unscopedNpm page))
                    pure Nothing
                , enumerateVersions = \name -> do
                    pauses <- recDelays rec'
                    modifyIORef' observed ((name, pauses) :)
                    enumerateVersions base name
                }
        ports =
            (recPorts rec')
                { sweepDelay = \duration -> do
                    duration `shouldBe` 2
                    sweepDelay (recPorts rec') duration
                }
        pacing = testPacing{swpShape = shape, swpChunkSize = chunkSize, swpChunkPause = 2}
    outcome <- sweepCycle pacing ports [testMount handle [denyRule] (map DenyByIdentity candidates)]
    outcomeHalt outcome `shouldBe` Nothing
    tallyDeleted (outcomeTally outcome) `shouldBe` length expected
    -- One examination per name, at the pause count it was reached under. Equal neighbours collapse
    -- (the reassessment re-reads), so a repeat across a pause boundary still stands on its own.
    examined <- mapMaybe listToMaybe . group . reverse <$> readIORef observed
    examined `shouldBe` map (first unscopedNpm) expected
    recDelays rec' `shouldReturn` foldl' max 0 (map snd expected)

epssSpec :: Spec
epssSpec = describe "individual missing EPSS scores under the production evaluator" $ do
    forM_ unscoredEpssCases $ \(label, score) ->
        it ("keeps the stored version for " <> label) $ do
            score `shouldBe` Nothing
            (outcome, contents) <- sweepAdvisories [advisory "MAL-2026-1" score] [epssRule]
            tallyExamined (outcomeTally outcome) `shouldBe` 1
            tallyKept (outcomeTally outcome) `shouldBe` 1
            tallyDeleted (outcomeTally outcome) `shouldBe` 0
            Map.lookup (unscopedNpm "left-pad") contents `shouldBe` Map.lookup (unscopedNpm "left-pad") (fakeContents seededConfig)

    it "keeps below-threshold scores and deletes when a known high score returns" $
        forM_ [(Just 0.01, 0), (Nothing, 0), (Just 0.75, 1)] $ \(score, deleted) -> do
            (outcome, _) <- sweepAdvisories [advisory "CVE-2026-10001" score] [epssRule]
            tallyDeleted (outcomeTally outcome) `shouldBe` deleted

    it "deletes on another affecting advisory above the EPSS threshold" $ do
        (outcome, contents) <-
            sweepAdvisories
                [advisory "MAL-2026-1" Nothing, advisory "CVE-2026-10002" (Just 0.75)]
                [epssRule]
        tallyDeleted (outcomeTally outcome) `shouldBe` 1
        Map.findWithDefault [] (unscopedNpm "left-pad") contents `shouldBe` []

    it "preserves CVSS denial of an unscored malware advisory" $ do
        (outcome, _) <-
            sweepAdvisories
                [advisory "MAL-2026-1" Nothing]
                [epssRule, DenyIfCve (DenyIfCveParams 8.0 FailDeny)]
        tallyDeleted (outcomeTally outcome) `shouldBe` 1

    it "deletes on another decisive rule when EPSS abstains" $ do
        (outcome, _) <-
            sweepAdvisories
                [advisory "MAL-2026-1" Nothing]
                [epssRule, DenyByIdentity "left-pad"]
        tallyDeleted (outcomeTally outcome) `shouldBe` 1
  where
    epssRule = DenyIfEpss (DenyIfEpssParams 0.5 FailDeny)

advisory :: Text -> Maybe Double -> AdvisoryRange
advisory identifier = AdvisoryRange identifier Nothing (Just "0") Unbounded

sweepAdvisories :: [AdvisoryRange] -> [Rule] -> IO (CycleOutcome, Map PackageName [StoredVersion])
sweepAdvisories ranges configured = do
    store <- seededStore
    rec' <- recordingPorts generation
    let deps = servingRuleDeps (DbEtag "etag-1") (fakeCveLookup [("left-pad", ar) | ar <- ranges])
    prepared <- prepare deps (map atDefaultPrecedence configured)
    let mount = (testMount (fakeMaintenance store) prepared configured){smRuleDeps = deps}
    outcome <- sweepCycle testPacing (recPorts rec') [mount]
    contents <- readFakeContents store
    pure (outcome, contents)

runCycle :: SweepPacing -> StoreMaintenance -> IO (RecordedSweep, CycleOutcome)
runCycle pacing handle = do
    rec' <- recordingPorts generation
    outcome <- sweepCycle pacing (recPorts rec') [testMount handle [denyRule] []]
    pure (rec', outcome)

runCycleWith :: FakeStore -> [Rule] -> IO (RecordedSweep, CycleOutcome)
runCycleWith store configured = do
    rec' <- recordingPorts generation
    outcome <- sweepCycle testPacing (recPorts rec') [testMount (fakeMaintenance store) [denyRule] configured]
    pure (rec', outcome)

withStore :: FakeStore -> (StoreMaintenance -> StoreMaintenance) -> StoreMaintenance
withStore store f = f (fakeMaintenance store)

-- A cycle over a store that serves no metadata, carrying the identity deny that identity alone
-- condemns. The transform is where one guard is withdrawn, so each guard is read on its own.
unreadableCycle :: (StoreMaintenance -> StoreMaintenance) -> IO (CycleOutcome, [Version])
unreadableCycle f = do
    store <- newFakeStore seededConfig{fakeManifests = Map.empty}
    rec' <- recordingPorts generation
    prepared <- prepare inertRuleDeps [atDefaultPrecedence revoked]
    outcome <- sweepCycle testPacing (recPorts rec') [testMount (f (fakeMaintenance store)) prepared [revoked]]
    contents <- readFakeContents store
    pure (outcome, maybe [] (map storedVersion) (Map.lookup (unscopedNpm "left-pad") contents))
  where
    revoked = DenyByIdentity "left-pad@1.0.0"

seededStore :: IO FakeStore
seededStore = newFakeStore seededConfig

seededConfig :: FakeStoreConfig
seededConfig = storeConfigFor [unscopedNpm "left-pad", unscopedNpm "lodash"]

storeConfigFor :: [PackageName] -> FakeStoreConfig
storeConfigFor names = seededStoreConfig [(name, [npmVersion "1.0.0"]) | name <- names]

generation :: Maybe DbEtag
generation = Just (DbEtag "etag-1")

generationSpec :: Spec
generationSpec = describe "deletion evidence generation" $
    for_ [SweepCandidates, SweepEverything] $ \shape ->
        it ("credits the lookup acquired after the manifest swaps generation in " <> show shape) $ do
            store <- seededStore
            active <- newIORef (DbEtag "generation-A", fakeCveLookup [("left-pad", advisory "OLD" (Just 0.01))])
            let replacement = (DbEtag "generation-B", fakeCveLookup [("left-pad", advisory "NEW-ONLY" (Just 0.95))])
                deps = inertRuleDeps{rdAdvisoryDatabase = staticAdvisoryDatabase (pure AdvisoryFresh) (\use -> readIORef active >>= use . Just)}
                configured = [DenyIfEpss (DenyIfEpssParams 0.5 FailDeny)]
                original = fakeMaintenance store
                changing = original{readStoreManifest = \name -> writeIORef active replacement *> readStoreManifest original name}
            rules <- prepare deps (map atDefaultPrecedence configured)
            rec' <- recordingPorts (Just (DbEtag "generation-A"))
            let mount = (testMount changing rules configured){smRuleDeps = deps}
            outcome <- sweepCycle testPacing{swpShape = shape, swpDeletionCap = 1} (recPorts rec') [mount]
            outcomeHalt outcome `shouldBe` Just (HaltDeletionCap 1 1 (Just (DbEtag "generation-B")))
            tallyDeleted (outcomeTally outcome) `shouldBe` 1
            info <- recInfo rec'
            let deletions = filter (T.isInfixOf "blocked by") info
            length deletions `shouldBe` 1
            deletions `shouldSatisfy` all (\line -> T.isInfixOf "NEW-ONLY" line && T.isInfixOf "generation-B" line)

-- A walk builds its candidate set once per generation it meets, and still makes the store calls
-- and decisions of a walk that built each bucket's set from that bucket's own lookup.
candidateMemoSpec :: Spec
candidateMemoSpec = describe "the candidate set across a walk's buckets" $ do
    for_ [SweepCandidates, SweepEverything] $ \shape ->
        it ("queries a stable generation's covered names once per cycle in " <> show shape) $
            void (assertMemo shape [("a", Just generationA)] 1)

    it "queries the generation a later bucket's listing swaps in, and decides its new name there" $ do
        calls <- assertMemo SweepCandidates [("a", Just generationA), ("b", Just generationB)] 2
        calls `shouldContain` [Listed "b", Enumerated (unscopedNpm "brine"), Enumerated (unscopedNpm "bronze"), Listed "c"]

    it "sweeps the identity half alone while no generation is loaded, then queries again" $ do
        calls <- assertMemo SweepCandidates [("a", Just generationA), ("b", Nothing), ("c", Just generationA)] 2
        calls `shouldContain` [Listed "b", Enumerated (unscopedNpm "brine"), Listed "c"]

    it "aborts on a later generation's query fault, and queries that generation again next cycle" $ do
        store <- newFakeStore memoConfig
        faulting <- faultingOnce
        let schedule = [("a", Just generationA), ("b", Just faulting)]
        aborted <- memoCycle store SweepCandidates schedule
        leftToMaybe (mrOutcome aborted) `shouldBe` Just queryFault
        mrQueries aborted `shouldBe` 2
        mrCalls aborted `shouldBe` [Listed "a", Enumerated (unscopedNpm "alpha"), Enumerated (unscopedNpm "apex"), Listed "b"]
        resumed <- memoCycle store SweepCandidates schedule
        mrQueries resumed `shouldBe` 2
        mrCalls resumed `shouldContain` [Listed "b", Enumerated (unscopedNpm "brine"), Enumerated (unscopedNpm "bronze"), Listed "c"]

-- A mirror call the memo cases trace, in the order the walk made it.
data StoreCall = Listed Text | Enumerated PackageName | CursorWritten Text
    deriving stock (Eq, Show)

-- One memo cycle: its outcome or the fault that ended it, its calls, its covered-name queries, and
-- the names that still hold a version.
data MemoRun = MemoRun
    { mrOutcome :: Either CveQueryFault CycleOutcome
    , mrCalls :: [StoreCall]
    , mrQueries :: Int
    , mrLeft :: [PackageName]
    }

-- Check one cycle against the per-bucket reference, and that it ran this many queries.
assertMemo :: SweepShape -> [(Text, Maybe (DbEtag, CveLookup))] -> Int -> IO [StoreCall]
assertMemo shape schedule queries = do
    store <- newFakeStore memoConfig
    run <- memoCycle store shape schedule
    reference <- perBucketReference shape schedule
    outcome <- either (fail . show) pure (mrOutcome run)
    let decided = [name | Enumerated name <- reference]
        tally = outcomeTally outcome
    mrCalls run `shouldBe` reference
    mrQueries run `shouldBe` queries
    outcomeHalt outcome `shouldBe` Nothing
    (tallyExamined tally, tallyDeleted tally) `shouldBe` (length decided, length decided)
    mrLeft run `shouldBe` filter (`notElem` decided) memoNames
    pure (mrCalls run)

{- One cycle over the memo store under a rule that deletes whatever it decides. Listing a bucket the
schedule names installs that bucket's generation first, so the bucket's own lookup borrows it. -}
memoCycle :: FakeStore -> SweepShape -> [(Text, Maybe (DbEtag, CveLookup))] -> IO MemoRun
memoCycle store shape schedule = do
    queries <- newIORef 0
    active <- newIORef Nothing
    calls <- newIORef []
    rec' <- recordingPorts Nothing
    let counted = map (second (fmap (second (countingCoveredNames queries)))) schedule
        traced call = modifyIORef' calls (call :)
        base = fakeMaintenance store
        tracedWrites cursor = cursor{writeCursor = \prefix -> traced (CursorWritten (renderNamePrefix prefix)) >> writeCursor cursor prefix}
        handle =
            base
                { listPackagesIn = \prefix -> do
                    lift (traverse_ (writeIORef active) (lookup (renderNamePrefix prefix) counted))
                    lift (traced (Listed (renderNamePrefix prefix)))
                    listPackagesIn base prefix
                , enumerateVersions = \name -> traced (Enumerated name) >> enumerateVersions base name
                , storeCursor = tracedWrites <$> storeCursor base
                }
        deps = inertRuleDeps{rdAdvisoryDatabase = staticAdvisoryDatabase (pure AdvisoryFresh) (\use -> readIORef active >>= use)}
    outcome <- try (sweepCycle testPacing{swpShape = shape} (recPorts rec') [(testMount handle [denyRule] memoConfigured){smRuleDeps = deps}])
    -- A delete re-reads the name it removes, so a repeat of the call before it is the same step.
    steps <- mapMaybe listToMaybe . group . reverse <$> readIORef calls
    MemoRun outcome steps
        <$> readIORef queries
        <*> (Map.keys . Map.filter (not . null) <$> readFakeContents store)

{- The calls of the walk before the memo, from the inventory alone: each bucket lists, decides the
names the candidate set of its own generation carries, and in a full walk records the bucket. -}
perBucketReference :: SweepShape -> [(Text, Maybe (DbEtag, CveLookup))] -> IO [StoreCall]
perBucketReference shape schedule = concat <$> traverse bucketCalls (zip memoBuckets generations)
  where
    generations = drop 1 (scanl (\held bucket -> fromMaybe held (lookup bucket schedule)) Nothing memoBuckets)
    full = shape == SweepEverything
    bucketCalls (bucket, pinned) = do
        candidates <- candidateSet (adapterProjectName npmAdapter) memoConfigured (snd <$> pinned)
        let decided = [name | name <- memoNames, bucket `T.isPrefixOf` unscopedName name, full || inCandidates candidates name]
        pure ([Listed bucket] <> map Enumerated decided <> [CursorWritten bucket | full])

memoBuckets :: [Text]
memoBuckets = ["a", "b", "c"]

-- Seven names over the three buckets, in listing order. An identity deny pins two of them.
memoNames :: [PackageName]
memoNames = map unscopedNpm ["alpha", "apex", "bravo", "brine", "bronze", "charlie", "cobalt"]

memoConfigured :: [Rule]
memoConfigured = [DenyByIdentity "apex", DenyByIdentity "brine"]

memoConfig :: FakeStoreConfig
memoConfig = (storeConfigFor memoNames){fakeFacts = (fakeFacts seededConfig){factNameAlphabet = mkNameAlphabet "abc"}}

-- A covers one name in each bucket. B keeps the first and covers the two names A leaves out.
generationA, generationB :: (DbEtag, CveLookup)
generationA = (DbEtag "generation-A", coveringNames ["alpha", "bravo", "charlie"])
generationB = (DbEtag "generation-B", coveringNames ["alpha", "bronze", "cobalt"])

coveringNames :: [Text] -> CveLookup
coveringNames names = fakeCveLookup [(name, advisory "MEMO-1" Nothing) | name <- names]

-- A generation whose first covered-name query faults and whose later ones answer as B's do.
faultingOnce :: IO (DbEtag, CveLookup)
faultingOnce = do
    faulted <- newIORef False
    let answering = snd generationB
        query = readIORef faulted >>= bool (writeIORef faulted True >> throwIO queryFault) (cveCoveredNames answering)
    pure (DbEtag "generation-F", answering{cveCoveredNames = query})

queryFault :: CveQueryFault
queryFault = CveQueryFault "covered-names" "disk I/O error"
