-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Merge authorised private metadata with admitted public versions. First-party names use only
private metadata, and a private read that fails refuses every name with the status its cause sets.
-}
module Ecluse.Core.Server.Pipeline.Packument (
    PackumentReplies (..),
    DocumentRejectionObserver (..),
    AdmittedDocument (..),
    RowSource (..),
    rowSource,
    packumentAction,
    servePackument,
    headPackument,
    withObservedAdmittedDocument,
    answerMetadataBytes,
    answerDigestedMetadataBytes,
    mapPackumentReplies,

    -- * The first-party private miss (exported for its unit spec)
    firstPartyMissDecision,
    firstPartyMissReply,

    -- * The refusal when no version survives (exported for its unit spec)
    noSurvivors,

    -- * The 404 for a name no upstream lists a version of
    notFoundReply,
) where

import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Katip (Severity (DebugS), logFM, ls)
import Network.HTTP.Types (Method)
import Network.Wai (Request, ResponseReceived)
import UnliftIO (concurrently)
import UnliftIO.Exception (catchAny, evaluate, throwIO)

import Ecluse.Core.Credential (ClientCredential)
import Ecluse.Core.Cve.Types (DbEtag)
import Ecluse.Core.Mirror.Documents (MirrorDocuments)
import Ecluse.Core.Mirror.State (ProjectMirrorRecord, StateRevision)
import Ecluse.Core.Package (Artifact (artFilename, artHashes), PackageDetails (pkgArtifacts), PackageInfo (infoInvalidEntries, infoVersions), PackageName, droppedEveryEntry, renderPackageName)
import Ecluse.Core.Package.Filter (filterPlanFromDecisions, fpDecisions, fpSurvivors, restrictToSurvivors)
import Ecluse.Core.Package.Integrity (IntegrityFloor, MinTrustedIntegrity, VersionIntegrity (BelowFloor, MeetsFloor, NoIntegrity), classifyDigests)
import Ecluse.Core.Package.Merge (MergePlan (mpDivergences, mpSurvivors), Provenance (GatedSource, TrustedSource), integrityDivergences, mergePackuments, withoutTrustedReleases)
import Ecluse.Core.Registry.Adapter.Capability (AdapterMetadata (metadataChargeFactors, metadataSerialise))
import Ecluse.Core.Registry.CachedDocument (CachedDoc)
import Ecluse.Core.Registry.Metadata (Manifest (manifestBodyBytes, manifestDigest, manifestInfo, manifestRaw))
import Ecluse.Core.Rules (newEvaluator)
import Ecluse.Core.Rules.Types (Decision (Undecidable), EvalContext (ctxAdvisoryEtag), Transience (WillResolve), completeEvidence, mkEvalContext)
import Ecluse.Core.Security.Egress (registryUrlText)
import Ecluse.Core.Server.Admission.Budget (scaleCharge)
import Ecluse.Core.Server.Admission.Meter (ChargePart, MemoryTicket, awaitingFlight, charge, chargePart, newChargePart, servingFlight, stepDown)
import Ecluse.Core.Server.Admission.Types (ChargeFactors (cfOutputPermille))
import Ecluse.Core.Server.Cache (resolveAssembled)
import Ecluse.Core.Server.Cache.Types (assembledKey)
import Ecluse.Core.Server.Conditional (ETag)
import Ecluse.Core.Server.Context (Handler, MountBinding (bindingPackumentDeps), PackumentDeps (..), ResponseAction (RunPipeline), ServeRuntime (..), ctxMount, ctxRuntime, pdPrivateBaseUrl, pdPublicBaseUrl)
import Ecluse.Core.Server.Fault (RenderEscape (RenderEscape))
import Ecluse.Core.Server.MirrorView (mirrorProjectViews, mirrorViewDocuments, validateMirrorProject)
import Ecluse.Core.Server.Pipeline.Diagnostics (logVersionlessRefusal, warnDivergences)
import Ecluse.Core.Server.Pipeline.Internal (VersionVerdict (VersionVerdict, vvDecision), admitByIntegrity, evalTier, logDenials, packumentServeDecision, recordDenials, recordEffectfulFailures, statusServeDecision)
import Ecluse.Core.Server.Pipeline.Origin (OriginMiss (..), OriginResult (OriginAbsent, OriginAuthorisationFailure, OriginBudgetExceeded, OriginNotFound), ReadFailure, fetchPrivateOriginObserved, fetchPublicOriginObserved, originManifest, originMiss, publicFailure)
import Ecluse.Core.Server.Pipeline.Packument.Answer (PackumentServe (..), answerDigestedMetadataBytes, answerMetadataBytes, answerMetadataConditional)
import Ecluse.Core.Server.Pipeline.Packument.Refusal (collectDecisions, firstPartyMissDecision, firstPartyMissReply, malformedEntries, noSurvivors, notFoundReply, privateDecision, unheldMessage)
import Ecluse.Core.Server.Pipeline.Packument.Replies (PackumentReplies (..), mapPackumentReplies, uncacheable)
import Ecluse.Core.Server.Pipeline.Packument.Representation (Contribution (Contribution, srcBodyBytes, srcDigest, srcInfo, srcProvenance), assembleServedBody, fingerprintPiece, outputBasisBytes, packumentETag)
import Ecluse.Core.Server.Pipeline.Shared (edgeTokenMatches, flightOf, forwardedCredential, integrityBelowFloor, integrityMissing, privateAuthorisationRefusal, shedMessage, trustedIntegrityBelowFloor, trustedIntegrityMissing, unauthorisedMessage, withListingAdmission)
import Ecluse.Core.Server.Response (RejectReason (UpstreamInvalid), Rejection (Rejection), ServeDecision (..), mkRefusal, packumentStatus, serveDecisionOf)
import Ecluse.Core.Server.Route (isHead)
import Ecluse.Core.Snapshot (Snapshot (..))
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (..), timedSeconds)
import Ecluse.Core.Telemetry.Span (TracingPort, spanPackumentGate)
import Ecluse.Core.Version (Version, renderVersion)

-- | Observe checked version and file rejections for native coordinate resolution.
data DocumentRejectionObserver response = DocumentRejectionObserver
    { observeVersionRejection :: EvalContext -> PackageDetails -> Rejection -> IO ()
    -- ^ Keep the original gate context with each checked version or file exclusion.
    , onCheckedNoSurvivorAdmission :: IO response
    -- ^ Resolve a checked public inventory after settled private absence and no surviving contribution.
    }

-- | A merged document with what its reader must know about the origins behind it.
data AdmittedDocument = AdmittedDocument
    { adDocument :: CachedDoc
    , adSourceBytes :: Int
    , adSources :: [Contribution]
    , adPlan :: MergePlan
    , adPublicFailure :: Maybe ReadFailure
    -- ^ Why the public origin was not read. The document then lists only what the private one holds.
    , adUnsettled :: Bool
    -- ^ A failed public read or a transiently undecidable version shortened it, so no cache may keep the document.
    }

-- | Where one listed file can be read. A mirrored copy has both.
data RowSource = RowSource
    { rsPrivate :: Bool
    , rsPublic :: Bool
    , rsPublicUnread :: Bool
    -- ^ The public origin could not be read, so nothing settles what it holds.
    }
    deriving stock (Eq, Show)

-- | The origins that hold a listed file of a version, the public one only where its release was admitted into the listing.
rowSource :: AdmittedDocument -> Version -> Text -> RowSource
rowSource document version file = RowSource (listedBy TrustedSource) (describedBy == Just GatedSource && listedBy GatedSource) (isJust (adPublicFailure document))
  where
    key = renderVersion version
    listedBy provenance = or [file == artFilename artifact | source <- adSources document, srcProvenance source == provenance, Just details <- [Map.lookup key (infoVersions (srcInfo source))], artifact <- toList (pkgArtifacts details)]
    describedBy = do
        position <- Map.lookup key (mpSurvivors (adPlan document))
        srcProvenance <$> (adSources document !!? position)

-- | GET and HEAD use the same gate and merge. HEAD withholds the body.
packumentAction :: PackumentReplies response -> Method -> PackageName -> ResponseAction response
packumentAction replies method name
    | isHead method = RunPipeline perimeterFallback (headPackument replies name)
    | otherwise = RunPipeline perimeterFallback (servePackument replies name)
  where
    perimeterFallback = packumentInternal replies [] (mkRefusal Nothing "internal server error")

-- | Serve merged metadata while retaining private access authority and package identity checks.
servePackument ::
    PackumentReplies response ->
    PackageName ->
    Request ->
    (response -> IO ResponseReceived) ->
    Handler ResponseReceived
servePackument = packumentWith PackumentFull

-- | Serve the packument's GET status and headers without its body.
headPackument ::
    PackumentReplies response ->
    PackageName ->
    Request ->
    (response -> IO ResponseReceived) ->
    Handler ResponseReceived
headPackument = packumentWith PackumentHead

data PackumentServing response = PackumentServing
    { psvMode :: PackumentServe
    , psvReplies :: PackumentReplies response
    , psvDeps :: PackumentDeps
    , psvName :: PackageName
    , psvRequest :: Request
    , psvRuntime :: ServeRuntime
    , psvTicket :: MemoryTicket
    -- ^ The request's account with the memory meter, which its reads and its output pay into.
    , psvPrivateRead :: ChargePart
    -- ^ What the private read paid. It steps down to what the read keeps, and goes once the body exists.
    , psvInputBytes :: Int -> IO ()
    , psvDocumentBytes :: Int -> IO (Either response ())
    , psvRejectionObserver :: Maybe (DocumentRejectionObserver response)
    , psvAbsent :: Maybe response
    , psvPublicFailure :: Maybe ReadFailure
    -- ^ Why the public read failed, once it has. The listing then lacks what only the public origin holds.
    , psvUndecided :: Bool
    -- ^ A rule could not yet decide a public release, so the listing omits one that a retry may admit.
    , psvResolved :: PackumentServing response -> [Contribution] -> MergePlan -> Handler response
    , psvPublicRead :: ChargePart
    -- ^ The same for the public read, which pays only when this request leads the shared fetch.
    }

servingMetrics :: PackumentServing response -> MetricsPort
servingMetrics = srMetrics . psvRuntime

-- Authenticate before egress. Write after the CPU slot releases, under the memory ticket.
packumentWith ::
    PackumentServe ->
    PackumentReplies response ->
    PackageName ->
    Request ->
    (response -> IO ResponseReceived) ->
    Handler ResponseReceived
packumentWith mode replies name request respond = do
    ctx <- ask
    let mount = ctxMount ctx
        deps = bindingPackumentDeps mount
        clientToken = forwardedCredential mount request
        serving ticket = newServing mode replies name request ticket answerPackumentConditional
    if edgeTokenMatches (pdInboundToken deps) clientToken
        then withListingAdmission (ctxRuntime ctx) (\headers -> refuse packumentUnavailable headers shedMessage) (serving >=> (`serveAdmittedPackument` clientToken) >=> evaluate) (liftIO . respond)
        else refuse packumentUnauthorised [] unauthorisedMessage
  where
    refuse reply headers message = liftIO (respond (reply replies headers (mkRefusal Nothing message)))

{- | Observe source sizes and checked rejections, including admission with no surviving contribution.
A caller that supplies an absent answer receives it for a name both origins answered @404@ for.
-}
withObservedAdmittedDocument ::
    PackumentReplies response ->
    MemoryTicket ->
    (Int -> IO ()) ->
    (Int -> IO (Either response ())) ->
    Maybe (DocumentRejectionObserver response) ->
    PackageName ->
    Request ->
    Maybe response ->
    (AdmittedDocument -> Handler response) ->
    Handler response
withObservedAdmittedDocument replies ticket observe checkDocument rejected name request absent consume = do
    mount <- asks ctxMount
    let deps = bindingPackumentDeps mount
        clientToken = forwardedCredential mount request
        refuse reply message = pure (reply replies [] (mkRefusal Nothing message))
    if edgeTokenMatches (pdInboundToken deps) clientToken
        then do
            serving <- newServing PackumentFull replies name request ticket admitted
            serveAdmittedPackument serving{psvAbsent = absent, psvInputBytes = observe, psvDocumentBytes = checkDocument, psvRejectionObserver = rejected} clientToken
        else refuse packumentUnauthorised unauthorisedMessage
  where
    admitted serving sources plan = do
        let basis = outputBasisBytes plan sources
            factor = cfOutputPermille (metadataChargeFactors (pdMetadata (psvDeps serving)))
        output <- liftIO (newChargePart ticket)
        liftIO (chargePart output (scaleCharge factor basis))
        document <- evaluate (renderServedBody (psvDeps serving) sources plan)
        result <- consume (AdmittedDocument document (sum (map srcBodyBytes sources)) sources plan (psvPublicFailure serving) (unsettled serving))
        liftIO (releaseReads serving >> stepDown output 0)
        pure result

newServing ::
    PackumentServe ->
    PackumentReplies response ->
    PackageName ->
    Request ->
    MemoryTicket ->
    (PackumentServing response -> [Contribution] -> MergePlan -> Handler response) ->
    Handler (PackumentServing response)
newServing mode replies name request ticket resolved = do
    ctx <- ask
    privateRead <- liftIO (newChargePart ticket)
    publicRead <- liftIO (newChargePart ticket)
    pure
        PackumentServing
            { psvMode = mode
            , psvReplies = replies
            , psvDeps = bindingPackumentDeps (ctxMount ctx)
            , psvName = name
            , psvRequest = request
            , psvRuntime = ctxRuntime ctx
            , psvTicket = ticket
            , psvPrivateRead = privateRead
            , psvPublicRead = publicRead
            , psvInputBytes = const pass
            , psvDocumentBytes = const (pure (Right ()))
            , psvRejectionObserver = Nothing
            , psvAbsent = Nothing
            , psvPublicFailure = Nothing
            , psvUndecided = False
            , psvResolved = resolved
            }

serveAdmittedPackument :: PackumentServing response -> Maybe ClientCredential -> Handler response
serveAdmittedPackument serving clientToken = do
    logFM DebugS (ls ("serving packument request for " <> renderPackageName (psvName serving)))
    evalCtx <- liftIO (mkEvalContext (pdNow deps) (pdAdvisoryEtag deps))
    case pdMirrorState deps of
        Just mirror | not (pdFirstParty deps (psvName serving)) -> do
            ((private, checked), public) <-
                concurrently
                    ( do
                        private <- readPrivate serving clientToken
                        checked <-
                            if refusesBeforeMirror private
                                then pure (Right Nothing)
                                else liftIO (validateMirrorProject mirror (psvTicket serving) (psvName serving))
                        pure (private, checked)
                    )
                    (readPublic serving)
            case private of
                OriginAuthorisationFailure code -> privateAccessRefused serving code
                _ -> case checked of
                    Left _ -> mirrorUnavailable serving
                    Right record -> serveMergedPackument serving{psvPublicFailure = publicFailure public} evalCtx ((mirrorViewDocuments mirror,) <$> record) private public
        _ -> do
            (private, public) <- resolveOrigins serving clientToken
            case private of
                OriginAuthorisationFailure code -> privateAccessRefused serving code
                _ -> serveMergedPackument serving{psvPublicFailure = publicFailure public} evalCtx Nothing private public
  where
    deps = psvDeps serving

-- An access refusal or a failed private read decides the request before mirror state can.
refusesBeforeMirror :: OriginResult -> Bool
refusesBeforeMirror = \case
    OriginAuthorisationFailure _ -> True
    result -> case originMiss result of
        Just (MissUnresolved _) -> True
        _ -> False

resolveOrigins :: PackumentServing response -> Maybe ClientCredential -> Handler (OriginResult, OriginResult)
resolveOrigins serving clientToken
    | pdFirstParty (psvDeps serving) (psvName serving) = (,OriginAbsent) <$> readPrivate serving clientToken
    | otherwise = concurrently (readPrivate serving clientToken) (readPublic serving)

readPrivate :: PackumentServing response -> Maybe ClientCredential -> Handler OriginResult
readPrivate serving clientToken = fetchPrivateOriginObserved (psvInputBytes serving) (psvDeps serving) (psvRuntime serving) (psvPrivateRead serving) clientToken (psvName serving)

readPublic :: PackumentServing response -> Handler OriginResult
readPublic serving = fetchPublicOriginObserved (psvInputBytes serving) (psvDeps serving) (psvRuntime serving) (psvTicket serving) (psvPublicRead serving) (psvName serving)

privateAccessRefused :: PackumentServing response -> Int -> Handler response
privateAccessRefused serving code = do
    liftIO (mpServeDecision (servingMetrics serving) Metric.Deny)
    pure (packumentPrivateRefused (psvReplies serving) code [] (privateAuthorisationRefusal (pdHelp (psvDeps serving))))

serveMergedPackument ::
    PackumentServing response ->
    EvalContext ->
    Maybe (MirrorDocuments, (StateRevision, ProjectMirrorRecord)) ->
    OriginResult ->
    OriginResult ->
    Handler response
serveMergedPackument serving evalCtx record privResult pubResult
    | OriginBudgetExceeded fault <- privResult = budgetRefused fault
    | Just (MissUnresolved failure) <- originMiss privResult = privateUnresolved serving evalCtx privResult failure
    | OriginBudgetExceeded fault <- pubResult = budgetRefused fault
    | not (pdFirstParty deps name)
    , settledAbsence privResult
    , settledAbsence pubResult =
        notFound (unheldMessage deps)
    | otherwise = withCheckedSourceDocuments serving (catMaybes [originManifest privResult, originManifest pubResult]) $ case views of
        Left _ -> mirrorUnavailable serving
        Right (unmanagedManifest, managedManifest) -> do
            let (unmanaged, privateExclusions) = admitTrusted (pdMinTrustedIntegrity deps) unmanagedManifest
                (managed, managedExclusions) = admitTrusted (pdMinTrustedIntegrity deps) managedManifest
                privateSources = catMaybes [unmanaged, managed]
                trustedVersions = Map.unions (map (infoVersions . srcInfo) privateSources)
                -- A public version that a private one claims under another spelling of its release is not offered.
                publicManifest = (\manifest -> manifest{manifestInfo = withoutTrustedReleases trustedVersions (manifestInfo manifest)}) <$> originManifest pubResult
            public <- liftIO (gatePublic (observeVersionRejection <$> psvRejectionObserver serving) (srTracing rt) (servingMetrics serving) deps name evalCtx trustedVersions publicManifest)
            let sources = privateSources <> maybeToList (paContribution public)
            case originMiss privResult of
                Just MissAbsent | pdFirstParty deps name -> firstPartyMissed serving MissAbsent
                _ -> case packumentPlan sources trustedVersions (paDeniedEvidence public) of
                    Just plan -> do
                        liftIO $ do
                            paReportRejections public
                            for_ (psvRejectionObserver serving) $ \observer ->
                                for_ (catMaybes [unmanagedManifest, managedManifest]) $ \manifest ->
                                    reportIntegrityRejections (observeVersionRejection observer) evalCtx (pdMinTrustedIntegrity deps) trustedIntegrityBelowFloor trustedIntegrityMissing (manifestInfo manifest)
                        serveResolved serving{psvUndecided = paUndecided public} sources plan
                    Nothing
                        | Just observer <- psvRejectionObserver serving
                        , settledAbsence privResult
                        , Just manifest <- originManifest pubResult
                        , null (infoInvalidEntries (manifestInfo manifest)) ->
                            liftIO (paReportRejections public >> onCheckedNoSurvivorAdmission observer)
                        | otherwise ->
                            let refused = privateExclusions <> managedExclusions <> paVerdicts public
                             in case collectDecisions privResult pubResult (map vvDecision refused) of
                                    [] -> unlisted refused
                                    decisions -> noServeableVersions serving (ctxAdvisoryEtag evalCtx) refused decisions
  where
    budgetRefused fault =
        noServeableVersions serving (ctxAdvisoryEtag evalCtx) [] [Reject (Rejection UpstreamInvalid ("the cumulative metadata input exceeded its bound: " <> show fault))]
    settledAbsence OriginAbsent = True
    settledAbsence OriginNotFound = True
    settledAbsence _ = False
    -- A listing answers 404 with this cause, and a coordinate lookup takes its own answer.
    notFound message = maybe (liftIO (notFoundReply (servingMetrics serving) (psvReplies serving) (pdHelp deps) message)) pure (psvAbsent serving)
    -- With no other cause, documents that dropped every version entry refuse the request, each named in one line beside
    -- its read's log of the entries. Documents that list no version leave a 404.
    unlisted refused = case [(upstream, url, manifest) | (upstream, url, result) <- origins, Just manifest <- [originManifest result], droppedEveryEntry (manifestInfo manifest)] of
        [] -> notFound "no upstream lists a version of the requested package"
        dropped -> do
            for_ dropped $ \(upstream, url, manifest) -> logVersionlessRefusal name upstream url (length (infoInvalidEntries (manifestInfo manifest)))
            noServeableVersions serving (ctxAdvisoryEtag evalCtx) refused [malformedEntries [upstream | (upstream, _, _) <- dropped]]
    origins = [("the private upstream", maybe "" registryUrlText (pdPrivateBaseUrl deps), privResult), ("the public upstream", registryUrlText (pdPublicBaseUrl deps), pubResult)]
    deps = psvDeps serving
    name = psvName serving
    rt = psvRuntime serving
    views = case record of
        Nothing -> Right (originManifest privResult, Nothing)
        Just (documents, (revision, current)) -> mirrorProjectViews documents revision current (originManifest privResult)

withCheckedSourceDocuments :: PackumentServing response -> [Manifest] -> Handler response -> Handler response
withCheckedSourceDocuments serving manifests action = go manifests
  where
    go [] = action
    go (manifest : rest) = do
        checked <- liftIO (psvDocumentBytes serving (manifestBodyBytes manifest))
        case checked of
            Left refusal -> pure refusal
            Right () -> go rest

mirrorUnavailable :: PackumentServing response -> Handler response
mirrorUnavailable serving = do
    liftIO (mpServeDecision (servingMetrics serving) Metric.Unavailable)
    pure (packumentUnavailable (psvReplies serving) [] (mkRefusal (pdHelp (psvDeps serving)) "managed mirror view is unavailable"))

admitTrusted :: MinTrustedIntegrity -> Maybe Manifest -> (Maybe Contribution, [VersionVerdict])
admitTrusted minTrusted = \case
    Nothing -> (Nothing, [])
    Just manifest ->
        let (admissible, integrityRefusals) =
                admitByIntegrity minTrusted trustedIntegrityBelowFloor trustedIntegrityMissing (manifestInfo manifest)
         in if Map.null (infoVersions admissible)
                then (Nothing, integrityRefusals)
                else (Just (Contribution TrustedSource admissible (manifestRaw manifest) (manifestDigest manifest) (manifestBodyBytes manifest)), integrityRefusals)

data PublicAdmission = PublicAdmission
    { paContribution :: Maybe Contribution
    , -- Every integrity refusal, and the rule verdicts when no version survives.
      paVerdicts :: [VersionVerdict]
    , -- Integrity-admitted public details of trusted versions the gate denied, compared for divergence only.
      paDeniedEvidence :: Map Text PackageDetails
    , -- A rule lacked what it needed for some version, and a retry could decide it.
      paUndecided :: Bool
    , -- Integrity-admitted but rule-denied versions contribute alarms, never served entries.
      paReportRejections :: IO ()
    }

gatePublic :: Maybe (EvalContext -> PackageDetails -> Rejection -> IO ()) -> TracingPort -> MetricsPort -> PackumentDeps -> PackageName -> EvalContext -> Map Text PackageDetails -> Maybe Manifest -> IO PublicAdmission
gatePublic rejected tracing metrics deps name ctx trustedVersions = \case
    Nothing -> pure (PublicAdmission Nothing [] Map.empty False pass)
    Just manifest -> spanPackumentGate tracing name $ do
        let (admissible, integrityRefusals) = admitByIntegrity (pdMinIntegrity deps) integrityBelowFloor integrityMissing (manifestInfo manifest)
        (decisions, seconds) <- timedSeconds (decideVersions deps ctx admissible)
        mpRuleEvalDuration metrics (evalTier (pdRules deps)) seconds
        recordEffectfulFailures metrics (Map.elems decisions)
        let plan = filterPlanFromDecisions decisions
            deniedEvidence = Map.withoutKeys (Map.intersection (infoVersions admissible) trustedVersions) (fpSurvivors plan)
            undecided = or [True | Undecidable (WillResolve _) _ <- Map.elems decisions]
            reportRejections = for_ rejected $ \report -> do
                reportIntegrityRejections report ctx (pdMinIntegrity deps) integrityBelowFloor integrityMissing (manifestInfo manifest)
                for_ (Map.toList (infoVersions admissible)) $ \(version, details) ->
                    for_ (Map.lookup version decisions) $ \decision -> case serveDecisionOf (completeEvidence details) decision of
                        Admit -> pass
                        Reject rejection -> report ctx details rejection
        pure $
            if Set.null (fpSurvivors plan)
                then PublicAdmission Nothing (projectDecisions admissible (fpDecisions plan) <> integrityRefusals) deniedEvidence undecided reportRejections
                else
                    PublicAdmission
                        (Just (Contribution GatedSource (restrictToSurvivors (fpSurvivors plan) admissible) (manifestRaw manifest) (manifestDigest manifest) (manifestBodyBytes manifest)))
                        integrityRefusals
                        deniedEvidence
                        undecided
                        reportRejections

reportIntegrityRejections :: (IntegrityFloor floor) => (EvalContext -> PackageDetails -> Rejection -> IO ()) -> EvalContext -> floor -> ServeDecision -> ServeDecision -> PackageInfo -> IO ()
reportIntegrityRejections report ctx floorSpec below missing info =
    for_ (Map.elems (infoVersions info)) $ \details ->
        for_ (pkgArtifacts details) $ \artifact ->
            case classifyDigests floorSpec (artHashes artifact) of
                MeetsFloor -> pass
                BelowFloor -> rejected details artifact below
                NoIntegrity -> rejected details artifact missing
  where
    rejected details artifact = \case
        Admit -> pass
        Reject rejection -> report ctx details{pkgArtifacts = artifact :| []} rejection

decideVersions :: PackumentDeps -> EvalContext -> PackageInfo -> IO (Map Text Decision)
decideVersions deps ctx info = do
    decide <- newEvaluator ctx (pdRules deps)
    traverse (decide . completeEvidence) (infoVersions info)

projectDecisions :: PackageInfo -> [Decision] -> [VersionVerdict]
projectDecisions info =
    zipWith versionVerdict (Map.toList (infoVersions info))
  where
    versionVerdict (ver, details) d = VersionVerdict ver (serveDecisionOf (completeEvidence details) d)

packumentPlan :: [Contribution] -> Map Text PackageDetails -> Map Text PackageDetails -> Maybe MergePlan
packumentPlan sources trustedVersions deniedEvidence = do
    plan <- mergePackuments [(srcProvenance s, Snapshot (srcDigest s) (srcInfo s)) | s <- sources]
    guard (not (Map.null (mpSurvivors plan)))
    pure plan{mpDivergences = mpDivergences plan <> integrityDivergences trustedVersions deniedEvidence}

serveResolved :: PackumentServing response -> [Contribution] -> MergePlan -> Handler response
serveResolved serving sources plan = do
    warnDivergences (servingMetrics serving) (psvName serving) plan
    -- A coordinate lookup records its decision once it serves or misses its coordinate.
    when (isNothing (psvAbsent serving)) $ liftIO (mpServeDecision (servingMetrics serving) Metric.Admit)
    psvResolved serving serving sources plan

-- | Whether a failed public read or a transiently undecidable version shortened this answer.
unsettled :: PackumentServing response -> Bool
unsettled serving = isJust (psvPublicFailure serving) || psvUndecided serving

answerPackumentConditional :: PackumentServing response -> [Contribution] -> MergePlan -> Handler response
answerPackumentConditional serving sources plan =
    answerMetadataConditional ((if unsettled serving then uncacheable else id) (psvReplies serving)) deps (psvTicket serving) (psvRequest serving) (psvMode serving) identityTag $ do
        bytes <- servedBytes serving sources plan identityTag
        releaseReads serving
        pure bytes
  where
    deps = psvDeps serving
    origins = map registryUrlText (maybeToList (pdPrivateBaseUrl deps) <> [pdPublicBaseUrl deps])
    identityTag = packumentETag (pdMountBaseUrl deps) origins (psvName serving) (map fingerprintPiece sources)

-- Once the body exists nothing reaches the reads' documents, so only the output charge stays while it is sent.
releaseReads :: PackumentServing response -> IO ()
releaseReads serving = traverse_ (`stepDown` 0) [psvPrivateRead serving, psvPublicRead serving]

-- Distinct private views produce distinct cache keys. A cache miss pays for the merged document and
-- its encoding before either exists, and wraps a render escape, which breaks the totality contract.
servedBytes :: PackumentServing response -> [Contribution] -> MergePlan -> ETag -> IO ByteString
servedBytes serving sources plan etag =
    awaitingFlight (psvTicket serving) flight . resolveAssembled (srMetrics rt) (srMetadataCache rt) key $ do
        charge (servingFlight flight (psvTicket serving)) outputCharge
        markRenderEscape $
            either throwIO (\body -> pure $! LBS.toStrict body) (metadataSerialise (pdMetadata deps) (renderServedBody deps sources plan))
  where
    rt = psvRuntime serving
    deps = psvDeps serving
    key = assembledKey etag
    flight = flightOf key
    outputCharge = scaleCharge (cfOutputPermille (metadataChargeFactors (pdMetadata deps))) (outputBasisBytes plan sources)
    markRenderEscape :: IO ByteString -> IO ByteString
    markRenderEscape render = render `catchAny` (throwIO . RenderEscape)

renderServedBody :: PackumentDeps -> [Contribution] -> MergePlan -> CachedDoc
renderServedBody deps = assembleServedBody (pdMetadata deps) (pdMountBaseUrl deps)

noServeableVersions ::
    PackumentServing response ->
    Maybe DbEtag ->
    [VersionVerdict] ->
    [ServeDecision] ->
    Handler response
noServeableVersions serving etag verdicts decisions = do
    liftIO (mpServeDecision metrics (statusServeDecision status))
    liftIO (recordDenials metrics decisions)
    logDenials (psvName serving) etag verdicts
    pure (noSurvivors (psvReplies serving) (pdHelp (psvDeps serving)) status decisions)
  where
    metrics = servingMetrics serving
    status = packumentStatus decisions

-- A private origin that was not read refuses every name, so no public namesake stands in for a
-- private package. Its cause alone sets the status, whatever the public leg did.
privateUnresolved :: PackumentServing response -> EvalContext -> OriginResult -> ReadFailure -> Handler response
privateUnresolved serving evalCtx privResult failure
    | pdFirstParty (psvDeps serving) (psvName serving) = firstPartyMissed serving (MissUnresolved failure)
    | otherwise = noServeableVersions serving (ctxAdvisoryEtag evalCtx) [] (privateDecision privResult)

firstPartyMissed :: PackumentServing response -> OriginMiss -> Handler response
firstPartyMissed serving miss = do
    liftIO (mpServeDecision metrics (packumentServeDecision [decision]))
    liftIO (recordDenials metrics [decision])
    pure (firstPartyMissReply (psvReplies serving) (pdHelp (psvDeps serving)) name miss)
  where
    metrics = servingMetrics serving
    name = psvName serving
    decision = firstPartyMissDecision name miss
