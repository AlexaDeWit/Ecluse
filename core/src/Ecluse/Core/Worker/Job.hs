-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Decide mirror admission, preparation, integrity, and publication outcomes.
The lease controller owns the receipt, and "Ecluse.Core.Worker.Realise" applies queue outcomes.
-}
module Ecluse.Core.Worker.Job (
    JobOutcome (..),
    RetryLeg (..),
    holdsAnotherRelease,
    mirrorLatest,
    outcomeOfAdmission,
    outcomeOfFetchFault,
    processJob,
) where

import Control.Monad (foldM)
import Control.Monad.Except (throwError)
import Data.Aeson (object, (.=))
import Data.List (partition)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Katip (Severity (DebugS, ErrorS, InfoS, WarningS), SimpleLogPayload, katipAddContext, katipAddNamespace, logFM, ls, sl)
import UnliftIO (withRunInIO)

import Ecluse.Core.Ecosystem (ecosystemName)
import Ecluse.Core.Fault (tfCause)
import Ecluse.Core.Package (Artifact (artFilename, artHashes, artSize, artUrl), Hash, PackageDetails (pkgArtifacts, pkgVersion), PackageInfo (..), hashAlg, hashValue, pkgEcosystem, renderHashAlg, renderPackageName)
import Ecluse.Core.Package.Admission (
    ArtifactAdmission (
        AdmissionAdmit,
        AdmissionBelowFloor,
        AdmissionDenied,
        AdmissionFileAbsent,
        AdmissionIntegrityMissing,
        AdmissionUndecidable
    ),
    admissionTransience,
    admitArtifactWithDecision,
 )
import Ecluse.Core.Package.Integrity (VersionIntegrity (..), classifyDigests, partitionByFloor)
import Ecluse.Core.Queue (MirrorJob (jobPackage, jobTraceContext, jobTriggerFilename, jobVersion))
import Ecluse.Core.Registry (
    FetchFault (FetchBoundExceeded, FetchCooldown, FetchCredential, FetchTransport, FetchUrlUnformable),
    MirrorArtifact (MirrorArtifact, maFilename, maHashes, maSize),
    PublishFault (PublishFetch, PublishIntegrityMismatch, PublishRejected, PublishSourceUnavailable),
    renderUrlFormationError,
 )
import Ecluse.Core.Registry.Adapter.Capability (AdapterArtifact (artifactByUrl))
import Ecluse.Core.Registry.Metadata (
    MetadataError (..),
    VersionDoc (vdDetails),
    VersionEvaluation (VersionCooling, VersionMetadataUnavailable, VersionMissing, VersionPresent),
    versionTransience,
 )
import Ecluse.Core.Registry.MirrorUpload
import Ecluse.Core.Registry.Publish (
    MirrorPublish (mpBuildsFromSource, mpNativeComplete, mpPrepareVersion, mpProbeInventory),
    PreparedMirrorUpload,
    PreparedMirrorVersion,
    PublishPlan (PublishPlan),
    pmvInventory,
    pmvPrepareUpload,
    publishPrepared,
 )
import Ecluse.Core.Rules.Outage (logSkippedCheckEvidence)
import Ecluse.Core.Rules.Render (renderDecision, renderReason)
import Ecluse.Core.Rules.Types (Decision (Admitted, Blocked, BlockedByDefault, Undecidable), Transience (WillResolve, WontResolve), identityEvidence, mkEvalContext, skippedChecks)
import Ecluse.Core.Security (Limits (maxMirrorArtifactBytes), authorityLabel, hostPortAddress)
import Ecluse.Core.Security.Egress (RegistryUrl, registryUrlText)
import Ecluse.Core.Server.Path (Filename, mkFilename, unFilename)
import Ecluse.Core.Telemetry.Record (WorkerMetricsPort (..), timedSeconds)
import Ecluse.Core.Telemetry.Span (JobSpanOutcome (JobSpanOutcome), WorkerTracingPort (..))
import Ecluse.Core.Version (Version, releaseIdentity, renderVersion, selectLatest)
import Ecluse.Core.Worker.Fetch (fetchArtifactBytesCharged)
import Ecluse.Core.Worker.Types

-- | A mirror outcome determines acknowledgement, redelivery, or dead-letter handling.
data JobOutcome
    = -- | The target lists every expected file under a matching digest, including on an idempotent redelivery.
      Succeeded
    | -- | A non-retryable rejection. The worker alarms and acknowledges the message.
      Dropped Text
    | -- | The source version object is unavailable. Retire the job separately from a policy denial.
      SourceUnavailable Text
    | -- | A terminal fault sent to the dead-letter handler instead of silently deleted.
      DeadLettered Text
    | -- | A transient fault leaves the message unacknowledged and retains the failed leg.
      Retried RetryLeg Text
    deriving stock (Eq, Show)

-- | The failed leg determines whether the worker resets queue visibility.
data RetryLeg
    = -- | A failure before publication keeps the lease until redelivery.
      BeforePublish
    | -- | A transient publication failure releases the message for immediate redelivery.
      AfterPublish
    deriving stock (Eq, Show)

-- Incomplete versions mark the span errored even if some physical uploads succeeded.
jobSpanOutcome :: JobOutcome -> JobSpanOutcome
jobSpanOutcome = \case
    Succeeded -> JobSpanOutcome "succeeded" Nothing
    Dropped reason -> JobSpanOutcome "dropped" (Just reason)
    SourceUnavailable reason -> JobSpanOutcome "source-unavailable" (Just reason)
    DeadLettered reason -> JobSpanOutcome "dead-lettered" (Just reason)
    Retried _ reason -> JobSpanOutcome "retried" (Just reason)

-- | Recheck current policy before publishing because queue delays are unbounded.
processJob :: MirrorJob -> WorkerM JobOutcome
processJob job = katipAddNamespace "job" $ do
    logFM DebugS (ls ("starting mirror job for " <> renderJob job))
    tracing <- asks wrTracing
    runtime <- ask
    withRunInIO $ \runInIO ->
        wtpMirrorJobSpan tracing (jobPackage job) (jobVersion job) (jobTraceContext job) jobSpanOutcome $
            runInIO $
                wrInjectTraceContext runtime (reevaluateThenMirror job)

-- Use one ecosystem bundle throughout so a job cannot consult another ecosystem's policy or registry.
reevaluateThenMirror :: MirrorJob -> WorkerM JobOutcome
reevaluateThenMirror job = do
    policies <- asks wrPolicies
    case Map.lookup (pkgEcosystem (jobPackage job)) policies of
        -- Structurally unreachable: only an activated ecosystem enqueues jobs, and activation
        -- implies a bundle. Kept as the fail-closed drop.
        Nothing -> pure (Dropped (noPolicyReason job))
        Just policy
            -- An operator can declare the namespace after the enqueue, so the privilege is read
            -- ahead of the mirror probe: the public leg is never entered for a name it owns.
            | wpFirstParty policy (jobPackage job) -> pure (Dropped (firstPartyReason job))
            | otherwise -> withMirrorBudget policy (\budget -> mirrorUnlessPresent budget policy job)

withMirrorBudget :: WorkerPolicy -> (WorkerBudget -> WorkerM JobOutcome) -> WorkerM JobOutcome
withMirrorBudget policy action = case wpAdmission policy of
    Nothing -> action (WorkerBudget ignore ignore ignore ignore)
      where
        ignore = const (pure ())
    Just admission -> withRunInIO $ \run ->
        fromMaybe (Retried BeforePublish "worker memory admission refused the mirror job") <$> withinWorkerBudget admission (run . action)

noPolicyReason :: MirrorJob -> Text
noPolicyReason job =
    "no rule policy is configured for the "
        <> ecosystemName (pkgEcosystem (jobPackage job))
        <> " ecosystem; refusing to mirror "
        <> renderJob job

firstPartyReason :: MirrorJob -> Text
firstPartyReason job =
    "this deployment owns the namespace of "
        <> renderJob job
        <> "; refusing to mirror public content under a first-party name"

mirrorUnlessPresent :: WorkerBudget -> WorkerPolicy -> MirrorJob -> WorkerM JobOutcome
mirrorUnlessPresent budget policy job = do
    result <- runExceptT $ do
        target <- ExceptT (probeInventory budget policy job)
        if triggerPresent target && mpNativeComplete (wpPublish policy) (jobPackage job) (jobVersion job) target
            then pure DebugS
            else completePass budget policy job target
    case result of
        Left failure -> pure failure
        Right severity -> Succeeded <$ logFM severity (ls ("mirror version complete: " <> renderJob job))
  where
    triggerPresent target = maybe True (\trigger -> any ((== unFilename trigger) . artFilename) (targetFiles job target)) (jobTriggerFilename job)

{- | Copy what the target lacks of the release the public registry offers now, and prove the result from the target's
own inventory. The expected files come from a current public read each time, so a job waits while that registry is out.
-}
completePass :: WorkerBudget -> WorkerPolicy -> MirrorJob -> PackageInfo -> ExceptT JobOutcome WorkerM Severity
completePass budget policy job target = do
    admitted <- ExceptT (reevaluatePolicy budget policy job)
    let expected = map fst (toList (raLocations admitted))
    -- A target that contradicts the public release can be another project's, so it takes no file.
    traverse_ (refuseConflict job target mempty) expected
    when (holdsAnotherRelease job (Set.fromList (map expectedName expected)) target) $
        throwError (Dropped ("the mirror target holds another release of " <> renderJob job))
    if all (heldAsExpected job target mempty) expected
        then pure DebugS
        else do
            digests <- copyMissing budget policy job target admitted
            final <- ExceptT (probeInventory budget policy job)
            traverse_ (refuseConflict job final digests) expected
            case filter (not . heldAsExpected job final digests) expected of
                [] -> pure InfoS
                missing -> throwError (Retried AfterPublish ("mirror remains incomplete: " <> T.intercalate ", " (map expectedName missing)))

expectedName :: ExpectedMirrorFile -> Text
expectedName = artFilename . expectedArtifact

-- | Digests of the bytes this job verified, by filename. They bridge a source and a target that publish different algorithms.
type VerifiedDigests = Map Text [Hash]

-- Whether the target lists this file, with no copy of it lacking a digest that matches the public release.
heldAsExpected :: MirrorJob -> PackageInfo -> VerifiedDigests -> ExpectedMirrorFile -> Bool
heldAsExpected job target digests file = case heldUnder job target (expectedName file) of
    [] -> False
    held -> all (expectedTargetMatchesWith file (Map.findWithDefault [] (expectedName file) digests)) held

heldUnder :: MirrorJob -> PackageInfo -> Text -> [Artifact]
heldUnder job target name = filter ((== name) . artFilename) (targetFiles job target)

targetFiles :: MirrorJob -> PackageInfo -> [Artifact]
targetFiles job target = maybe [] (toList . pkgArtifacts) (Map.lookup (renderVersion (jobVersion job)) (infoVersions target))

{- An unreadable answer is not an empty store, so it reports a fault rather than let the write
declare a tag chosen without the inventory. A 404 is a store holding this package not at all. -}
probeInventory :: WorkerBudget -> WorkerPolicy -> MirrorJob -> WorkerM (Either JobOutcome PackageInfo)
probeInventory budget policy job = do
    -- A probe outside the memory admission counts versions instead.
    probed <- liftIO (mpProbeInventory (wpPublish policy) (wbTargets budget <$ wpAdmission policy) (jobPackage job))
    pure $ case probed of
        Right inventory -> Right inventory
        Left MetadataAbsent -> Right (PackageInfo (jobPackage job) mempty mempty [])
        Left (MetadataFetch fault) -> Left (outcomeOfFetchFault BeforePublish (probeFaultReason job) fault)
        Left (MetadataBoundExceeded limit) -> Left (outcomeOfFetchFault BeforePublish (probeFaultReason job) (FetchBoundExceeded limit))
        Left (MetadataAuthorisationFailure status) -> Left (Retried BeforePublish (probeStatusReason job status))
        Left (MetadataHttpFailure status _) -> Left (Retried BeforePublish (probeStatusReason job status))
        Left MetadataUndecodable -> Left (Retried BeforePublish (probeParseReason job "invalid mirror metadata"))
        Left (MetadataNameMismatch _) -> Left (Retried BeforePublish (probeParseReason job "mismatched package identity"))

probeFaultReason :: MirrorJob -> FetchFault -> Text
probeFaultReason job = \case
    FetchUrlUnformable urlErr -> "unformable mirror probe URL: " <> renderUrlFormationError urlErr
    FetchBoundExceeded limitErr -> "the mirror target's metadata exceeded the response bound: " <> show limitErr
    FetchCooldown _ -> "the public upstream is cooling down"
    FetchCredential cause -> credentialFaultReason cause
    FetchTransport fault -> "mirror inventory probe for " <> renderJob job <> " failed: " <> show (tfCause fault)

probeStatusReason :: MirrorJob -> Int -> Text
probeStatusReason job code =
    "the mirror target answered HTTP "
        <> show code
        <> " for the inventory probe of "
        <> renderJob job
        <> "; refusing to publish a release tag chosen without it"

probeParseReason :: MirrorJob -> Text -> Text
probeParseReason job detail =
    "could not read the mirror target's inventory for "
        <> renderJob job
        <> " ("
        <> detail
        <> "); refusing to publish a release tag chosen without it"

-- The complete version keeps its checked locations beside its adapter-owned upload preparation.
data Readmitted = Readmitted
    { raPrepared :: PreparedMirrorVersion
    , raLocations :: NonEmpty (ExpectedMirrorFile, RegistryUrl)
    , raUpstreamLatest :: Maybe Version
    , raDecision :: Decision
    }

reevaluatePolicy :: WorkerBudget -> WorkerPolicy -> MirrorJob -> WorkerM (Either JobOutcome Readmitted)
reevaluatePolicy budget policy job =
    liftIO (wpResolveVersion policy (wbSource budget) (jobPackage job) (jobVersion job)) >>= admitEvaluation policy job

admitEvaluation :: WorkerPolicy -> MirrorJob -> VersionEvaluation -> WorkerM (Either JobOutcome Readmitted)
admitEvaluation policy job evaluation = case evaluation of
    VersionCooling _ -> pure (Left (unresolved "the public upstream is cooling down"))
    VersionMetadataUnavailable -> pure (Left (unresolved ("could not re-fetch metadata to re-evaluate current policy for " <> renderJob job)))
    VersionMissing -> pure (Left (unresolved ("the public upstream no longer offers " <> renderJob job)))
    VersionPresent doc upstreamLatest -> case triggerFile policy job doc of
        Nothing -> pure (Left (Dropped "the source inventory has no supported trigger artifact"))
        Just trigger -> do
            ctx <- liftIO (mkEvalContext (wpNow policy) (pure Nothing))
            (admission, decision) <- liftIO (admitArtifactWithDecision ctx (wpRules policy) (wpMinIntegrity policy) trigger (vdDetails doc))
            case outcomeOfAdmission job admission of
                Left outcome -> pure (Left outcome)
                Right _ -> do
                    logSkippedCheckEvidence
                        (sl "package" (renderPackageName (jobPackage job)) <> sl "version" (renderVersion (jobVersion job)))
                        (skippedChecks decision)
                    case supportedVersion policy job trigger doc of
                        Left outcome -> pure (Left outcome)
                        Right supported -> case mpPrepareVersion (wpPublish policy) (jobPackage job) (jobVersion job) supported of
                            Left fault -> Left <$> outcomeOfPublish job (Left fault)
                            Right prepared -> pure $ do
                                locations <- traverse (admittedLocation policy job) (inventoryFiles (pmvInventory prepared))
                                pure (Readmitted prepared locations upstreamLatest decision)
  where
    unresolved = retryOrDrop (versionTransience evaluation)

supportedVersion :: WorkerPolicy -> MirrorJob -> Filename -> VersionDoc -> Either JobOutcome VersionDoc
supportedVersion policy job trigger doc = do
    strong <- first (const (Dropped "no source artifact clears the integrity floor")) (partitionByFloor (wpMinIntegrity policy) artHashes (pkgArtifacts details))
    let kept = filter (isRight . sourceLocation policy) (toList strong)
    survivors <- maybeToRight (locationRefusal strong) (nonEmpty kept)
    unless (any ((== unFilename trigger) . artFilename) survivors) $
        Left (Dropped ("the current location policy refuses the requested artifact of " <> renderJob job))
    pure doc{vdDetails = details{pkgArtifacts = survivors}}
  where
    details = vdDetails doc
    locationRefusal (firstArtifact :| _) = fromLeft (Dropped "no supported artifact location") (sourceLocation policy firstArtifact)

sourceLocation :: WorkerPolicy -> Artifact -> Either JobOutcome RegistryUrl
sourceLocation policy artifact = do
    unless (wpArtifactHostHonoured policy (hostPortAddress (artUrl artifact))) $
        Left (Dropped ("the artifact-host policy refuses " <> authorityLabel (artUrl artifact)))
    first (const (Dropped "the source artifact URL violates the egress policy")) (wpEgressUrl policy (artUrl artifact))

triggerFile :: WorkerPolicy -> MirrorJob -> VersionDoc -> Maybe Filename
triggerFile policy job doc = jobTriggerFilename job <|> (find supported (pkgArtifacts (vdDetails doc)) >>= mkFilename . artFilename)
  where
    supported artifact = classifyDigests (wpMinIntegrity policy) (artHashes artifact) == MeetsFloor && isRight (sourceLocation policy artifact)

admittedLocation :: WorkerPolicy -> MirrorJob -> ExpectedMirrorFile -> Either JobOutcome (ExpectedMirrorFile, RegistryUrl)
admittedLocation policy job file = do
    case classifyDigests (wpMinIntegrity policy) (artHashes artifact) of
        MeetsFloor -> Right ()
        BelowFloor -> void (outcomeOfAdmission job AdmissionBelowFloor)
        NoIntegrity -> void (outcomeOfAdmission job AdmissionIntegrityMissing)
    location <- sourceLocation policy artifact
    pure (file, location)
  where
    artifact = expectedArtifact file

sourceUnavailableReason :: MirrorJob -> Text -> Text
sourceUnavailableReason job detail =
    "the source version object for "
        <> renderJob job
        <> " was unavailable ("
        <> detail
        <> "); refusing to mirror a reduced manifest"

-- | Project admission to publication or a queue outcome. 'admissionTransience' determines retry versus drop.
outcomeOfAdmission :: MirrorJob -> ArtifactAdmission -> Either JobOutcome MirrorArtifact
outcomeOfAdmission job admission = case admission of
    AdmissionAdmit filename artifact digests -> Right (readmittedDescriptor filename artifact digests)
    AdmissionDenied (Blocked ruleName _ reason) ->
        refused ("current policy denies " <> renderJob job <> ": blocked by " <> ruleName <> " (" <> renderReason reason <> ")")
    AdmissionDenied _ ->
        refused ("current policy denies " <> renderJob job <> ": no rule admits it")
    AdmissionUndecidable (Undecidable _ reason) ->
        refused ("current policy could not be evaluated for " <> renderJob job <> ": " <> renderReason reason)
    AdmissionUndecidable _ ->
        refused ("current policy could not be evaluated for " <> renderJob job)
    AdmissionFileAbsent ->
        refused ("the public upstream no longer offers the admitted artifact file of " <> renderJob job <> "; refusing to mirror a withdrawn artifact")
    AdmissionBelowFloor ->
        refused ("current admission policy refuses " <> renderJob job <> ": its strongest integrity digest is below the configured public floor")
    AdmissionIntegrityMissing ->
        refused ("current admission policy refuses " <> renderJob job <> ": it no longer carries any integrity digest")
  where
    refused :: Text -> Either JobOutcome MirrorArtifact
    refused = Left . retryOrDrop (admissionTransience admission)

{- The worker's one retry-versus-drop rule, over the shared transience. Only an inability the
evaluator expects to clear redelivers: the rest drop through the terminal path. -}
retryOrDrop :: Maybe Transience -> Text -> JobOutcome
retryOrDrop transience reason = case transience of
    Just (WillResolve _) -> Retried BeforePublish reason
    Just WontResolve -> Dropped reason
    Nothing -> Dropped reason

{- Derive the publish descriptor from what the gate settled, so nothing the queue payload asserted
reaches the trusted-tier publish document unchecked. The size is current metadata's. -}
readmittedDescriptor :: Filename -> Artifact -> NonEmpty Hash -> MirrorArtifact
readmittedDescriptor filename artifact digests =
    MirrorArtifact
        { maFilename = filename
        , maHashes = digests
        , maSize = artSize artifact
        }

-- | Classify fetch and publication faults through one retry-versus-drop table.
outcomeOfFetchFault :: RetryLeg -> (FetchFault -> Text) -> FetchFault -> JobOutcome
outcomeOfFetchFault leg render fault = verdict (render fault)
  where
    verdict = case fault of
        FetchUrlUnformable _ -> Dropped
        FetchBoundExceeded _ -> DeadLettered
        FetchTransport _ -> Retried leg
        FetchCooldown _ -> Retried leg
        -- Nothing was sent, so the lease stays and a credential outage cannot spend the delivery budget at once.
        FetchCredential _ -> Retried BeforePublish

-- Shared by every leg, since the credential names no request.
credentialFaultReason :: Text -> Text
credentialFaultReason cause = "the mirror target's credential could not be obtained: " <> cause

-- | Choose the mirror latest tag from the public tag and post-write inventory, which includes the published version.
mirrorLatest :: Maybe Version -> [Version] -> Version -> Version
mirrorLatest upstreamLatest inventory published =
    fromMaybe published (selectLatest upstreamLatest (published : inventory))

-- Keep fixed inputs lazy so inspecting the context does not force the plan or target inventory.
data CopyPass = CopyPass
    { cpBudget :: ~WorkerBudget
    , cpPolicy :: ~WorkerPolicy
    , cpJob :: ~MirrorJob
    , cpPlan :: ~PublishPlan
    , cpTarget :: ~PackageInfo
    , cpAdmitted :: ~Readmitted
    }

{- A file that cannot be fetched or published does not hold back the others, so one unmirrorable file cannot keep
the rest of its version out. Retryable failures one after another look like an outage, so the pass stops there. The
file whose download queued the job goes first, so no other prebuilt file can keep it out. Bytes or a target that
contradict the public release end the pass at once, because the target may hold another project's release. The files a
client builds from go last, even when one of them queued the job, and only once every other file is held: offline, a
client that finds no prebuilt file for its platform would otherwise build from source without a word.
-}
copyMissing :: WorkerBudget -> WorkerPolicy -> MirrorJob -> PackageInfo -> Readmitted -> ExceptT JobOutcome WorkerM VerifiedDigests
copyMissing budget policy job target admitted = copyEach unproven mempty >>= copyEach (asked <> others) >>= copyEach built
  where
    located = toList (raLocations admitted)
    (proven, copies) = partition (heldAsExpected job target mempty . fst) located
    -- With no held file proven by its digest, the held ones are checked by their bytes before anything is added.
    (unproven, missing)
        | null proven = partition (not . null . heldUnder job target . expectedName . fst) copies
        | otherwise = ([], copies)
    (built, prebuilt) = partition (buildsFromSource . fst) missing
    (asked, others) = partition ((== fmap unFilename (jobTriggerFilename job)) . Just . expectedName . fst) prebuilt
    copyEach files digests = do
        run <- foldM attempt (CopyRun digests [] 0 0) files
        when (crLeft run > 0) $
            lift (logFM WarningS (ls ("mirror files left for a later delivery of " <> renderJob job <> ": " <> show (crLeft run))))
        maybe (pure (crDigests run)) (throwError . passOutcome) (nonEmpty (reverse (crFailures run)))
    attempt run source
        | crInARow run >= failuresInARow = pure run{crLeft = crLeft run + 1}
        | oversize (fst source) = failed run source (DeadLettered "its published size exceeds the mirror's artifact bound")
        | otherwise = do
            result <- lift (runExceptT (copyFile context source))
            lift recordWorkerProgress
            case result of
                Right computed -> pure run{crDigests = Map.insert (expectedName (fst source)) computed (crDigests run), crInARow = 0}
                Left contradicted@(Dropped _) -> throwError contradicted
                Left failure -> failed run source failure
    -- The pass reports one outcome, so each file's own cause is logged here.
    failed run (file, _) failure = do
        lift (logFM WarningS (ls ("mirror file not copied: " <> renderJob job <> " " <> expectedName file <> ": " <> outcomeReason failure)))
        pure run{crFailures = failure : crFailures run, crInARow = crInARow run + if retryable failure then 1 else 0}
    -- A refusal of one file's own content or size says nothing of the registry.
    retryable = \case
        Retried _ _ -> True
        _ -> False
    -- Only PyPI publishes sizes. Another ecosystem's oversize file is refused once its download passes the bound.
    oversize file = maybe False (> maxMirrorArtifactBytes (wpArtifactLimits policy)) (artSize (expectedArtifact file))
    buildsFromSource = mpBuildsFromSource (wpPublish policy) (jobPackage job) (jobVersion job) . expectedName
    context =
        CopyPass
            { cpBudget = budget
            , cpPolicy = policy
            , cpJob = job
            , cpPlan = PublishPlan (mirrorLatest (raUpstreamLatest admitted) (map pkgVersion (Map.elems (infoVersions target))) (jobVersion job))
            , cpTarget = target
            , cpAdmitted = admitted
            }

-- What a pass has done so far: the digests it verified, the failures newest first, and the files it did not try.
data CopyRun = CopyRun
    { crDigests :: VerifiedDigests
    , crFailures :: [JobOutcome]
    , crInARow :: Int
    , crLeft :: Int
    }

-- Retryable failures one after another before a pass leaves the rest for a later delivery.
failuresInARow :: Int
failuresInARow = 3

{- | Whether the target holds this version from another release. One that shares no filename with the public release
proves nothing, so it takes no file, as in the listing. Neither does a version the registry treats as the same one
under another spelling, such as a Cargo version that differs in build metadata.
-}
holdsAnotherRelease :: MirrorJob -> Set Text -> PackageInfo -> Bool
holdsAnotherRelease job known target = disjoint || any respelled (Map.elems (infoVersions target))
  where
    held = Set.fromList (map artFilename (targetFiles job target))
    disjoint = not (Set.null held) && Set.disjoint held known
    respelled details =
        releaseIdentity (pkgVersion details) == releaseIdentity (jobVersion job) && renderVersion (pkgVersion details) /= renderVersion (jobVersion job)

refuseConflict :: MirrorJob -> PackageInfo -> VerifiedDigests -> ExpectedMirrorFile -> ExceptT JobOutcome WorkerM ()
refuseConflict job target digests file =
    when (any (targetIdentityConflict file (Map.findWithDefault [] name digests)) (heldUnder job target name)) $
        throwError (Dropped ("mirror target identity conflicts: " <> name))
  where
    name = expectedName file

outcomeReason :: JobOutcome -> Text
outcomeReason outcome = fromMaybe label reason
  where
    JobSpanOutcome label reason = jobSpanOutcome outcome

-- A failure that a later delivery can clear keeps the job, and one before publication keeps its lease.
passOutcome :: NonEmpty JobOutcome -> JobOutcome
passOutcome failures@(earliest :| _) = fromMaybe earliest (find (isRetried BeforePublish) failures <|> find (isRetried AfterPublish) failures)
  where
    isRetried leg = \case
        Retried failed _ -> failed == leg
        _ -> False

-- Upload a file the target lacks, or check the bytes behind one it lists under no digest the public release confirms.
copyFile :: CopyPass -> (ExpectedMirrorFile, RegistryUrl) -> ExceptT JobOutcome WorkerM [Hash]
copyFile context (file, location) = do
    bytes <- lift (fetchArtifactBytesCharged (wbArtifacts budget) (wpArtifactLimits policy) (artifactByUrl (wpArtifact policy)) location) >>= either (throwError . outcomeOfFetchFault BeforePublish (artifactFetchReason location)) pure
    verified <- publishAction job (pure (verifyMirrorBytes file bytes))
    let name = expectedName file
        computed = verifiedDigests verified
        held = heldUnder job (cpTarget context) name
    if null held
        then do
            ready <- publishAction job (liftIO (pmvPrepareUpload (raPrepared admitted) (wbArchive budget) file verified))
            lift (katipAddContext (mirrorAdmissionPayload job (raDecision admitted) file (verifiedTargetHash verified)) (publishVerified job (cpPlan context) ready)) >>= \case
                Succeeded -> pass
                failure -> throwError failure
        else do
            refuseConflict job (cpTarget context) (Map.singleton name computed) file
            unless (all (expectedTargetMatchesWith file computed) held) $
                throwError (Retried BeforePublish ("mirror file lacks compatible current identity: " <> name))
    pure computed
  where
    budget = cpBudget context
    policy = cpPolicy context
    job = cpJob context
    admitted = cpAdmitted context

publishAction :: MirrorJob -> WorkerM (Either PublishFault a) -> ExceptT JobOutcome WorkerM a
publishAction job action =
    ExceptT $
        action >>= \case
            Right value -> pure (Right value)
            Left fault -> Left <$> outcomeOfPublish job (Left fault)

artifactFetchReason :: RegistryUrl -> FetchFault -> Text
artifactFetchReason location = \case
    FetchUrlUnformable urlErr -> "unformable artifact URL: " <> renderUrlFormationError urlErr
    FetchBoundExceeded limitErr -> "artifact exceeded the response bound: " <> show limitErr
    FetchCooldown _ -> "the public upstream is cooling down"
    FetchCredential cause -> credentialFaultReason cause
    FetchTransport fault -> "artifact fetch from " <> authorityLabel (registryUrlText location) <> " failed: " <> show (tfCause fault)

mirrorAdmissionPayload :: MirrorJob -> Decision -> ExpectedMirrorFile -> Hash -> SimpleLogPayload
mirrorAdmissionPayload job decision file digest =
    sl "event" ("mirror_publication" :: Text)
        <> sl "package" (renderPackageName (jobPackage job))
        <> sl "version" (renderVersion (jobVersion job))
        <> sl "ecosystem" (ecosystemName (pkgEcosystem (jobPackage job)))
        <> sl "target" ("mirrorTarget" :: Text)
        <> sl "artifact" (artFilename artifact)
        <> sl "digest" (object ["algorithm" .= renderHashAlg (hashAlg digest), "value" .= hashValue digest])
        <> sl "admission" (renderDecision (identityEvidence (jobPackage job) (jobVersion job)) decision)
        <> ruleField
  where
    artifact = expectedArtifact file
    ruleField = case decision of
        Admitted name _ _ -> sl "rule" name
        Blocked name _ _ -> sl "rule" name
        BlockedByDefault _ -> sl "rule" ("BlockedByDefault" :: Text)
        Undecidable _ _ -> mempty

publishVerified :: MirrorJob -> PublishPlan -> PreparedMirrorUpload -> WorkerM JobOutcome
publishVerified job plan prepared = do
    metrics <- asks wrMetrics
    (result, seconds) <- timedSeconds (liftIO (publishPrepared prepared plan))
    liftIO (wmpMirrorPublishDuration metrics seconds)
    outcomeOfPublish job result

outcomeOfPublish :: MirrorJob -> Either PublishFault () -> WorkerM JobOutcome
outcomeOfPublish job = \case
    Right () -> Succeeded <$ logFM InfoS (ls ("mirrored artifact published: " <> renderJob job))
    Left (PublishIntegrityMismatch detail) -> do
        logFM ErrorS (ls ("artifact integrity mismatch, refusing to publish: " <> detail))
        pure (Dropped ("integrity mismatch: " <> detail))
    Left (PublishRejected err) -> pure (Retried AfterPublish ("registry rejected publish: " <> show err))
    Left (PublishSourceUnavailable detail) -> pure (SourceUnavailable (sourceUnavailableReason job detail))
    Left (PublishFetch fault) -> pure (outcomeOfFetchFault AfterPublish publishFaultReason fault)

-- The mirror target is operator-configured, so its rendered transport detail is diagnosable
-- rather than attacker-supplied.
publishFaultReason :: FetchFault -> Text
publishFaultReason = \case
    FetchUrlUnformable urlErr -> "unformable publish URL: " <> renderUrlFormationError urlErr
    FetchBoundExceeded limitErr -> "the publication target's response exceeded the response bound: " <> show limitErr
    FetchCooldown _ -> "the public upstream is cooling down"
    FetchCredential cause -> credentialFaultReason cause
    FetchTransport fault -> "publish transport failure: " <> show fault
