-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Decide stored versions from the store's evidence and hand named denials to its execution.
module Ecluse.Core.Registry.Sweep.Package (
    previewPackageGroup,
    sweepPackageGroup,
) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List (partition)
import Data.Set qualified as Set
import UnliftIO (tryAny)

import Ecluse.Core.Cve.Types (DbEtag)
import Ecluse.Core.Package (Availability (Deprecated, Yanked), PackageName, renderPackageName)
import Ecluse.Core.Registry.Maintenance (
    StoreFault,
    StoreObservation (obReadManifest),
    StoredVersion (storedPresence, storedVersion),
    VersionOutcome (VersionRefused, VersionRemoved, VersionRemoving, VersionUncertain, VersionUnreached),
    VersionPresence (VersionServed),
    refusalCode,
    refusalDetail,
 )
import Ecluse.Core.Registry.Metadata (Manifest (manifestInfo))
import Ecluse.Core.Registry.Sweep.Deletion (Selection (Selection), deleteGroup)
import Ecluse.Core.Registry.Sweep.Outcome (
    CycleHalt,
    renderGeneration,
    renderStoreFault,
    unreadManifest,
    unreadUpstream,
 )
import Ecluse.Core.Registry.Sweep.Types (
    SweepAudit (auditError, auditInfo, auditWarn),
    SweepMount (smConfigured, smEcosystem, smFirstParty, smRuleDeps, smRules, smStore),
    SweepPacing (swpDeletionCap),
    SweepPorts (sweepAdvisoryEtag, sweepAudit, sweepNow, sweepReport),
    SweepReport (reportOpening, reportRemoval),
    SweepState (stIssued),
    SweepStore (ssObserve),
    countingAt,
    locatedPorts,
    record,
    recordGap,
    recordMetric,
    recordTally,
 )
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamFacts (..), UpstreamWalk (uwRead, uwSettled), availabilityRuleNames, unanswered, upstreamAvailability)
import Ecluse.Core.Rules (PreparedRule (prepName), RuleDeps (rdAdvisoryFreshness), newEvaluator, pushInability)
import Ecluse.Core.Rules.Render (renderInability, renderReason)
import Ecluse.Core.Rules.Types (Decision (Blocked, Undecidable), EvalContext, Fact (Known, Unread), Inability, Reason, Rule (DenyIfDeprecated, DenyIfYanked), RuleEvidence (evAvailability, evName, evVersion), completeEvidence, identityEvidence, mkEvalContext, readsAdvisories, ruleName)
import Ecluse.Core.Server.Metadata (selectVersion)
import Ecluse.Core.Telemetry.Metrics (SweepResult (SweepExamined, SweepGuardSkipped, SweepKept))
import Ecluse.Core.Text (displayExceptionT)
import Ecluse.Core.Version (Version, renderVersion)

{- | One version a named decisive deny condemned, with the rule that named it. Its audit line
and its deletion both read this, so neither can credit a rule the other did not.
-}
data Condemned = Condemned
    { cdVersion :: Version
    , cdRule :: Text
    , cdAdvisoryEtag :: Maybe DbEtag
    , cdReason :: Reason
    }

-- | Evaluate each copy with its own evidence and count each selected version once for the mount.
previewPackageGroup :: SweepPacing -> SweepPorts -> SweepState -> SweepMount -> Maybe UpstreamWalk -> EvalContext -> PackageName -> [(StoreObservation, [StoredVersion])] -> IO (Maybe CycleHalt)
previewPackageGroup pacing ports counters mount public ctx name locations = do
    upstream <- readUpstream ports counters mount public name (concatMap snd locations)
    selections <- traverse (previewLocation ports counters mount upstream ctx name) locations
    settleName public upstream name
    chargePreview pacing ports counters (nubOrdOn (renderVersion . cdVersion) (concat selections))
    pure Nothing

previewLocation :: SweepPorts -> SweepState -> SweepMount -> Maybe PublicAnswer -> EvalContext -> PackageName -> (StoreObservation, [StoredVersion]) -> IO [Condemned]
previewLocation ports counters mount upstream ctx name (store, versions) = do
    selected <-
        selectEligible True located counters locatedMount upstream ctx name versions
    traverse_ (announce located name) selected
    traverse_ (const (recordMetric located (reportRemoval (sweepReport ports)))) selected
    announceKept located name (stillServed versions selected)
    pure selected
  where
    locatedMount = mount{smStore = countingAt (smStore mount) store}
    located = locatedPorts mount store ports

-- The served versions a preview leaves behind, which it reports one line each.
stillServed :: [StoredVersion] -> [Condemned] -> [Version]
stillServed stored selected =
    [ storedVersion version
    | version <- stored
    , storedPresence version == VersionServed
    , Set.notMember (renderVersion (storedVersion version)) condemnedKeys
    ]
  where
    condemnedKeys = Set.fromList (map (renderVersion . cdVersion) selected)

{- A preview charges the cap once per distinct version, however many of the mount's stores hold it,
and counts past the cap rather than halting, so the closing tally names the full reach. -}
chargePreview :: SweepPacing -> SweepPorts -> SweepState -> [Condemned] -> IO ()
chargePreview pacing ports counters logical = do
    issued <- readIORef (stIssued counters)
    let reached = issued + length logical
        cap = swpDeletionCap pacing
        etag = cdAdvisoryEtag =<< listToMaybe (drop (cap - issued - 1) logical)
    writeIORef (stIssued counters) reached
    when (issued < cap && reached >= cap) (announceCap ports cap reached etag)
    traverse_ (const (recordTally counters (reportRemoval (sweepReport ports)))) logical

-- | The grouped executor reuses the complete evaluator with fresh context for every backend batch.
sweepPackageGroup :: SweepPacing -> SweepPorts -> SweepState -> SweepMount -> Maybe UpstreamWalk -> PackageName -> [(SweepStore, [StoredVersion])] -> IO (Maybe CycleHalt)
sweepPackageGroup pacing ports counters mount public name locations = do
    -- One public read serves both stores and every reassessment of a batch, so a name costs the
    -- public registry one request a cycle however many times its copies are decided.
    upstream <- readUpstream ports counters mount public name (concatMap snd locations)
    let select counting located stored = do
            ctx <- mkEvalContext (sweepNow ports) (sweepAdvisoryEtag ports (smEcosystem mount))
            let store = ssObserve (smStore located)
                targetPorts = locatedPorts mount store ports
            selected <- selectEligible counting targetPorts counters located upstream ctx name stored
            -- The backend can refuse a delete, and a cache copy waits for the mirror's to go, so the
            -- name stays unsettled until a walk finds no withdrawn copy of it.
            when (any (withdrawn located upstream . cdVersion) selected) (keepAsking upstream)
            pure [Selection (cdVersion item) (condemnationMessage ports name item) (cdAdvisoryEtag item) | item <- selected]
    halt <- deleteGroup pacing ports counters mount name select (\located -> recordOutcome located counters name) locations
    halt <$ unless (isJust halt) (settleName public upstream name)

-- What the public registry said about one name, and what this walk still has to do on its word.
data PublicAnswer = PublicAnswer
    { paFacts :: UpstreamFacts
    , paPending :: IORef Bool
    -- ^ Whether a withdrawn copy is left that a later cycle could still delete.
    }

keepAsking :: Maybe PublicAnswer -> IO ()
keepAsking = traverse_ (\answer -> writeIORef (paPending answer) True)

-- Whether the public registry flags the version for an availability deny the mount runs.
withdrawn :: SweepMount -> Maybe PublicAnswer -> Version -> Bool
withdrawn mount upstream version = case (`upstreamAvailability` version) . paFacts <$> upstream of
    Just (Known Yanked) -> runs DenyIfYanked
    Just (Known Deprecated) -> runs DenyIfDeprecated
    _ -> False
  where
    runs rule = any ((== ruleName rule) . prepName) (smRules mount)

{- The public registry's current flags for a name the mount would decide. A mount that did not opt
in, a first-party name, and a name with no served copy cost the registry nothing. -}
readUpstream :: SweepPorts -> SweepState -> SweepMount -> Maybe UpstreamWalk -> PackageName -> [StoredVersion] -> IO (Maybe PublicAnswer)
readUpstream ports counters mount public name stored = case public of
    Just walk
        | not (smFirstParty mount name)
        , any ((== VersionServed) . storedPresence) stored -> do
            -- A read that throws is one more unread answer, so it costs the name its flag, not the cycle.
            facts <- either (UpstreamUnread . ("the public read failed: " <>) . displayExceptionT) id <$> tryAny (uwRead walk name)
            case facts of
                UpstreamCurrent _ -> pass
                UpstreamYanked _ -> pass
                UpstreamSilent -> pass
                UpstreamAbsent ->
                    auditInfo (sweepAudit ports) (renderPackageName name <> ": the public registry has no such package, so the availability denies stand aside for its stored copies")
                UpstreamUnread why -> do
                    recordGap counters unreadUpstream
                    auditWarn
                        (sweepAudit ports)
                        (renderPackageName name <> ": the public registry gave no current flags this cycle, so the availability denies stand aside for its stored copies: " <> why)
                -- The refusal that ended the asking warned once, so each later name only counts.
                UpstreamUnasked -> recordGap counters unreadUpstream
            Just . PublicAnswer facts <$> newIORef False
    _ -> pure Nothing

{- Tell the evidence the walk is done with a name the registry answered for, or was never asked about.
A name left unsettled is visited again next cycle rather than at the evidence's next recheck. -}
settleName :: Maybe UpstreamWalk -> Maybe PublicAnswer -> PackageName -> IO ()
settleName public upstream name = do
    pending <- maybe (pure False) (readIORef . paPending) upstream
    unless (pending || any (unanswered . paFacts) upstream) (traverse_ (`uwSettled` name) public)

{- What the rules condemn and the evidence still allows. A withdrawn copy held back here goes once
the evidence recovers, so its name stays unsettled. -}
selectEligible :: Bool -> SweepPorts -> SweepState -> SweepMount -> Maybe PublicAnswer -> EvalContext -> PackageName -> [StoredVersion] -> IO [Condemned]
selectEligible counting ports counters mount upstream ctx name stored = do
    condemned <- selectPackage counting ports counters mount upstream ctx name stored
    eligible <- stillEligible ports counters mount name condemned
    let withheld = filter (`notElem` map cdVersion eligible) (map cdVersion condemned)
    when (any (withdrawn mount upstream) withheld) (keepAsking upstream)
    pure eligible

selectPackage :: Bool -> SweepPorts -> SweepState -> SweepMount -> Maybe PublicAnswer -> EvalContext -> PackageName -> [StoredVersion] -> IO [Condemned]
selectPackage counting ports counters mount upstream ctx name stored
    | smFirstParty mount name = [] <$ when counting (traverse_ (const (record ports counters SweepGuardSkipped)) served)
    | null served = pure []
    | otherwise =
        obReadManifest (ssObserve (smStore mount)) name >>= \case
            Left fault -> do
                recordGap counters unreadManifest
                announceUnread ports name served fault
                decideAll (identityEvidence name)
            Right manifest -> decideAll (evidenceIn name manifest)
  where
    served = [storedVersion s | s <- stored, storedPresence s == VersionServed]
    decideAll evidence = do
        decide <- newEvaluator ctx (smRules mount)
        withoutAvailability <- traverse (const (newEvaluator ctx (filter ((`notElem` availabilityRuleNames) . prepName) (smRules mount)))) upstream
        let chosen ev = do
                decision <- case (withoutAvailability, evAvailability ev) of
                    (Just standAside, Unread) -> standAside ev
                    _ -> decide ev
                -- An earlier rule that could not vet can decide next cycle, and the flag still stands.
                case decision of
                    Undecidable{} | withdrawn mount upstream (evVersion ev) -> keepAsking upstream
                    _ -> pass
                pure decision
        catMaybes <$> traverse (decideVersion counting ports counters chosen (withUpstream upstream evidence)) served

{- An opted-in mount decides availability on the public registry's flag alone. The stored flag is
whatever was true when the copy was made, so it never stands in for a public answer that is missing.
When the public answer is missing, the two availability denies stand aside for that version rather
than fail closed, so a lower deny such as an advisory one still decides it. -}
withUpstream :: Maybe PublicAnswer -> (Version -> RuleEvidence) -> Version -> RuleEvidence
withUpstream upstream evidence version = case upstream of
    Nothing -> evidence version
    Just answer -> (evidence version){evAvailability = upstreamAvailability (paFacts answer) version}

-- The listing establishes exact identity even when the manifest keys an equivalent spelling.
evidenceIn :: PackageName -> Manifest -> Version -> RuleEvidence
evidenceIn name manifest version = case selectVersion version (manifestInfo manifest) of
    Nothing -> identityEvidence name version
    Just details -> (completeEvidence details){evName = name, evVersion = version}

{- Decide one version from whatever evidence it has and count it. Only a named decisive deny
condemns, so this reads the engine's decision rather than the wrapper that folds in deny-by-default. -}
decideVersion ::
    Bool ->
    SweepPorts ->
    SweepState ->
    (RuleEvidence -> IO Decision) ->
    (Version -> RuleEvidence) ->
    Version ->
    IO (Maybe Condemned)
decideVersion counting ports counters decide evidence version = do
    when counting (record ports counters SweepExamined)
    decide (evidence version) >>= \case
        Blocked rule etag reason -> pure (Just Condemned{cdVersion = version, cdRule = rule, cdAdvisoryEtag = etag, cdReason = reason})
        _ -> when counting (record ports counters SweepKept) $> Nothing

{- The push can stop being eligible evidence between a version's decision and this hand-over,
across a long manifest read or a batch, and a delete is permanent. So it is read again here. -}
stillEligible :: SweepPorts -> SweepState -> SweepMount -> PackageName -> [Condemned] -> IO [Condemned]
stillEligible ports counters mount name condemned =
    rdAdvisoryFreshness (smRuleDeps mount) >>= \freshness -> case pushInability freshness of
        Nothing -> pure condemned
        Just why -> do
            let advisoryRules = [ruleName r | r <- smConfigured mount, readsAdvisories r]
                (withheld, keeping) = partition ((`elem` advisoryRules) . cdRule) condemned
            unless (null withheld) $ do
                traverse_ (const (record ports counters SweepGuardSkipped)) withheld
                announceIneligible ports name why withheld
            pure keeping

{- The store served no metadata, so each version is decided on the identity the listing carries. The
shared fetch discards the response status, so a package the store no longer serves arrives here too. -}
announceUnread :: SweepPorts -> PackageName -> [Version] -> StoreFault -> IO ()
announceUnread ports name served fault =
    auditError
        (sweepAudit ports)
        ( renderPackageName name
            <> ": the store served no metadata this cycle, so its "
            <> show (length served)
            <> " versions are decided on identity alone: "
            <> renderStoreFault fault
        )

announceKept :: SweepPorts -> PackageName -> [Version] -> IO ()
announceKept ports name =
    traverse_
        ( \version ->
            auditInfo
                (sweepAudit ports)
                ("dry run, keeping " <> renderPackageName name <> "@" <> renderVersion version)
        )

-- The versions the unusable evidence spared, so an operator sees what a recovered Pilot would act on.
announceIneligible :: SweepPorts -> PackageName -> Inability -> [Condemned] -> IO ()
announceIneligible ports name why withheld =
    auditError
        (sweepAudit ports)
        ( renderPackageName name
            <> ": "
            <> show (length withheld)
            <> " versions an advisory rule denied stay in the store, because "
            <> renderInability why
        )

-- Where a halting run would have stopped, for a run that carries on past the cap instead.
announceCap :: SweepPorts -> Int -> Int -> Maybe DbEtag -> IO ()
announceCap ports cap reached etag =
    auditInfo (sweepAudit ports) $
        "the cycle has handed over "
            <> show reached
            <> " versions and reached the deletion cap of "
            <> show cap
            <> " under advisory generation "
            <> renderGeneration etag
            <> ". This run counts past the cap rather than halting, so its closing tally reports the full reach"

announce :: SweepPorts -> PackageName -> Condemned -> IO ()
announce ports name condemned = auditInfo (sweepAudit ports) (condemnationMessage ports name condemned)

{- Every deletion's audit line: the package, the version, the rule that denied it, and the
advisory generation pinned when it was decided. -}
condemnationMessage :: SweepPorts -> PackageName -> Condemned -> Text
condemnationMessage ports name condemned =
    reportOpening (sweepReport ports)
        <> renderPackageName name
        <> "@"
        <> renderVersion (cdVersion condemned)
        <> ": blocked by "
        <> cdRule condemned
        <> " ("
        <> renderReason (cdReason condemned)
        <> "); advisory generation "
        <> renderGeneration (cdAdvisoryEtag condemned)

{- What the backend reported for one version. A refusal or an unreached call leaves the version
in the store, so it counts as kept and reports for an operator to follow up. -}
recordOutcome :: SweepPorts -> SweepState -> PackageName -> (Version, VersionOutcome) -> IO ()
recordOutcome ports counters name (version, outcome) = case outcome of
    VersionRemoved -> record ports counters removal
    VersionRemoving reference -> do
        -- No backend completes a removal later, so the next cycle's listing settles it: a version
        -- still served is decided and deleted again, which is idempotent.
        auditInfo (sweepAudit ports) (subject <> ": the backend is removing it under " <> reference)
        record ports counters removal
    VersionRefused refusal -> do
        auditError
            (sweepAudit ports)
            (subject <> ": the backend refused the delete, " <> refusalCode refusal <> ": " <> refusalDetail refusal)
        record ports counters SweepKept
    VersionUncertain fault -> do
        auditError (sweepAudit ports) (subject <> ": deletion outcome is uncertain: " <> renderStoreFault fault)
        record ports counters SweepKept
    VersionUnreached fault -> do
        auditError (sweepAudit ports) (subject <> ": the delete did not reach the backend: " <> renderStoreFault fault)
        record ports counters SweepKept
  where
    subject = renderPackageName name <> "@" <> renderVersion version
    removal = reportRemoval (sweepReport ports)
