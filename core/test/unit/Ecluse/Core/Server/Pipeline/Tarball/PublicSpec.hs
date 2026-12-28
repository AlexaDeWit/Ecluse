-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Public artifact admission, origin-failure observations, skipped-check evidence, and the status a failed public version read answers.
module Ecluse.Core.Server.Pipeline.Tarball.PublicSpec (spec) where

import Data.Aeson (encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.Text qualified as T
import Data.Time (UTCTime (UTCTime), fromGregorian)
import Network.HTTP.Types (Status, hContentType, methodGet, methodHead, mkStatus, status200, status400, status401, status403, status404, status429, status500, status503, statusCode)
import Network.HTTP.Types.Header (hHost)
import Network.Wai (Application, Request (pathInfo, rawPathInfo, requestHeaders), Response, defaultRequest, responseLBS, responseStatus)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Test (SResponse (..), runSession)
import Network.Wai.Test qualified as Wai
import Test.Hspec

import Ecluse.Core.Package (PackageDetails)
import Ecluse.Core.Package.Admission (ArtifactAdmission (AdmissionBelowFloor, AdmissionDenied, AdmissionFileAbsent, AdmissionIntegrityMissing, AdmissionUndecidable))
import Ecluse.Core.Queue (MirrorQueue (enqueue))
import Ecluse.Core.Registry.Npm.Route.Internal (npmPackumentContract, npmPackumentReplies, npmTarballContract, npmTarballReplies)
import Ecluse.Core.Registry.RubyGems.Adapter (rubyGemsAdapter)
import Ecluse.Core.Registry.RubyGems.Credential (rubyReadCredential)
import Ecluse.Core.Registry.RubyGems.Project (projectName, projectVersion)
import Ecluse.Core.Registry.RubyGems.Route (rubyGemsRouter)
import Ecluse.Core.Rules (RuleDeps (rdSourceReporter), prepare)
import Ecluse.Core.Rules.Outage (OutageState (Healthy), SourceHealth (SourceAnswered), SourceReporter (noteAdmission, reportSource), sourceReporter, tvarOutageStore)
import Ecluse.Core.Rules.Types (Decision (Blocked, Undecidable), Inability (EvaluationFailed), PrecededRule, Reason (RuleUnable), Rule (AllowIfOlderThan), Transience (WillResolve, WontResolve))
import Ecluse.Core.Rules.Types qualified as Rules
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Admission.Types (ChargeFactors (ChargeFactors))
import Ecluse.Core.Server.Context (MountBinding (MountBinding), PackumentDeps (pdMountBaseUrl, pdNoteAdmission, pdRules), RequestCtx (RequestCtx), ServeRuntime (srQueue), runHandler)
import Ecluse.Core.Server.Contract (PassthroughBody (..), passthroughContract, passthroughResponse, responseToWai)
import Ecluse.Core.Server.Pipeline (headTarball, servePackument, serveTarball)
import Ecluse.Core.Server.Pipeline.Support
import Ecluse.Core.Server.Pipeline.Tarball.Public (PublicArtifactGate (Admitted, Refused), publicArtifactGate, servePublicArtifact)
import Ecluse.Core.Server.Pipeline.Tarball.Refusal (artifactOutcomeStatus)
import Ecluse.Core.Server.Pipeline.Tarball.Relay (ArtifactServe (ServeFull))
import Ecluse.Core.Server.Pipeline.Tarball.Types (ArtifactRequest (..), TarballReplies (..))
import Ecluse.Core.Server.Response (ArtifactStatus (Forbidden, NotFound, ServerError, Unavailable'), renderRefusal)
import Ecluse.Core.Server.Upstream (MirrorServePlan (MirrorOnAdmit, NoMirrorWrite))
import Ecluse.Core.Telemetry.Metrics (Decision (Unavailable), RelayAnomaly (RelayNonSuccess))
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpPublicRelayAnomaly, mpUpstreamFetchError))
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Log (captureJsonLog, lineMessage)
import Ecluse.Test.Package (leftpadName, npmVersion, sampleDetails, thingName, unsafeFilename)
import Ecluse.Test.Port (noopMetricsPort, recordingMetricsPort)
import Ecluse.Test.Rules (atDefaultPrecedence, inertRuleDeps, revocation)
import Ecluse.Test.Server.Handler (captureServe, captureServeWithLog, testServeRuntime)
import Ecluse.Test.Server.Mount (pypiServeDeps, serveDepsFor, withPrivateBaseUrl)
import Ecluse.Test.Support (expectRight)
import Ecluse.Test.Wai (closedResponse)

details :: PackageDetails
details = sampleDetails thingName (npmVersion "1.0.0")

statusOf :: ArtifactAdmission -> Maybe ArtifactStatus
statusOf admission = case publicArtifactGate details admission [] of
    Admitted{} -> Nothing
    Refused decision -> Just (artifactOutcomeStatus decision)

spec :: Spec
spec = describe "publicArtifactGate -- the shared admission verdict on the serve surface" $ do
    skippedCheckAuditSpec
    publicReadFailureSpec
    originFailureSpec
    it "renders an inability the evaluator expects to clear as a 503" $
        -- The transience comes from the shared projection, the one the worker reads to
        -- redeliver the job.
        statusOf (AdmissionUndecidable (Undecidable (WillResolve Nothing) (RuleUnable "DenyIfCve" EvaluationFailed)))
            `shouldBe` Just (Unavailable' Nothing)

    it "renders an inability no retry can clear as a 500, never as a forwarded 404" $
        -- The 404 belongs to a version the upstream does not have. An internal fault that
        -- reported one would tell a client the version does not exist.
        statusOf (AdmissionUndecidable (Undecidable WontResolve (RuleUnable "DenyIfCve" EvaluationFailed)))
            `shouldBe` Just ServerError

    it "renders a version whose admitted file the upstream no longer carries as a 404" $
        -- The forwarded miss, and the one refusal the 404 override covers.
        statusOf AdmissionFileAbsent `shouldBe` Just NotFound

    it "renders a policy denial as a 403" $
        statusOf (AdmissionDenied (Blocked "test-deny" Nothing revocation)) `shouldBe` Just Forbidden

    it "renders an artifact the integrity floor refuses as a 403" $ do
        statusOf AdmissionBelowFloor `shouldBe` Just Forbidden
        statusOf AdmissionIntegrityMissing `shouldBe` Just Forbidden

originFailureSpec :: Spec
originFailureSpec = describe "public origin outcomes" $ do
    for_ [(status404, status404), (status500, status500), (status401, status401), (status403, status403), (status429, status429), (status503, status503)] $ \(originStatus, clientStatus) ->
        it ("observes HTTP " <> show (statusCode originStatus) <> " once without mirror enqueue") $ do
            (response, observations, messages, attempts, archive, requests) <- publicOutcome originStatus
            simpleStatus response `shouldBe` clientStatus
            requests `shouldBe` 1
            observations `shouldBe` [RelayNonSuccess]
            let failures = filter (T.isInfixOf "the public upstream answered a non-success") messages
            length failures `shouldBe` 1
            failures `shouldSatisfy` all (T.isInfixOf ("HTTP " <> show (statusCode originStatus)))
            simpleBody response `shouldBe` fromStrict archive
            attempts `shouldBe` 0
    it "does not report a successful artifact as a non-success" $ do
        (response, observations, messages, attempts, archive, requests) <- publicOutcome status200
        simpleStatus response `shouldBe` status200
        requests `shouldBe` 1
        simpleBody response `shouldBe` fromStrict archive
        observations `shouldBe` []
        filter (T.isInfixOf "the public upstream answered a non-success") messages `shouldBe` []
        attempts `shouldBe` 1
    it "logs a file read the origin dropped once, and mirrors nothing" $ do
        failures <- newIORef []
        (response, observations, messages, attempts, _, _) <- publicOutcomeOf (\upstream cause -> modifyIORef' failures (<> [(upstream, cause)])) (const closedResponse)
        statusCode (simpleStatus response) `shouldBe` 503
        observations `shouldBe` []
        filter (== "a file read could not reach the upstream, so the download failed") messages `shouldSatisfy` ((== 1) . length)
        readIORef failures `shouldReturn` [(Metric.Public, Metric.Connection)]
        attempts `shouldBe` 0

publicOutcome :: Status -> IO (SResponse, [RelayAnomaly], [Text], Int, ByteString, Int)
publicOutcome originStatus = publicOutcomeOf (\_ _ -> pass) (responseLBS originStatus [("Content-Type", "application/octet-stream")] . fromStrict)

-- 'publicOutcome' over whatever the origin answers for the gem's bytes.
publicOutcomeOf :: (Metric.Upstream -> Metric.Cause -> IO ()) -> (ByteString -> Response) -> IO (SResponse, [RelayAnomaly], [Text], Int, ByteString, Int)
publicOutcomeOf onFetchError answer = withSweeper $ \deadlines -> do
    listing <- BS.readFile "test/fixtures/rubygems/info/ecluse-fixture-root"
    archive <- BS.readFile "test/fixtures/rubygems/gems/ecluse-fixture-root-1.0.0.gem"
    observations <- newIORef []
    requests <- newIORef (0 :: Int)
    attempts <- newIORef (0 :: Int)
    let source request respond = case pathInfo request of
            ["info", "ecluse-fixture-root"] -> respond (responseLBS status200 [] (fromStrict listing))
            ["gems", "ecluse-fixture-root-1.0.0.gem"] -> modifyIORef' requests (+ 1) >> respond (answer archive)
            _ -> respond (responseLBS status404 [] "")
        metrics =
            noopMetricsPort
                { mpPublicRelayAnomaly = \verdict -> modifyIORef' observations (<> [verdict])
                , mpUpstreamFetchError = onFetchError
                }
    testWithApplication (pure source) $ \port -> do
        baseRuntime <- testServeRuntime deadlines metrics
        rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowIfOlderThan 0)]
        name <- expectRight (projectName "ecluse-fixture-root")
        version <- expectRight (projectVersion "1.0.0")
        let queue = srQueue baseRuntime
            runtime = baseRuntime{srQueue = queue{enqueue = \job -> modifyIORef' attempts (+ 1) >> enqueue queue job}}
            adapter = rubyGemsAdapter (ChargeFactors 1000 1000 1000)
            origin = loopbackRegistryUrl ("http://localhost:" <> show port)
            deps = serveDepsFor adapter (Just (loopbackRegistryUrl "http://localhost:1")) origin (MirrorOnAdmit (loopbackRegistryUrl "http://localhost:2")) rules (pure (UTCTime (fromGregorian 2030 1 1) 0))
            binding = MountBinding ("rubygems" :| []) rubyGemsRouter rubyReadCredential deps Nothing
            contract = passthroughContract "The public artifact response."
            replies =
                TarballReplies
                    { tarballError = \status headers -> passthroughResponse status headers . PassthroughBytes . fromStrict . encodeUtf8 . renderRefusal
                    , tarballPrivateRefused = \code headers -> passthroughResponse (mkStatus code "") headers . PassthroughBytes . fromStrict . encodeUtf8 . renderRefusal
                    , tarballStream = \status headers -> passthroughResponse status headers . PassthroughStream
                    , tarballEmpty = \status headers -> passthroughResponse status headers PassthroughEmpty
                    }
        (response, logged) <- captureJsonLog $ \logEnv -> runSession (Wai.request defaultRequest) $ \_ respond ->
            runHandler
                logEnv
                mempty
                (RequestCtx runtime binding)
                ( servePublicArtifact
                    ArtifactRequest
                        { arMode = ServeFull
                        , arReplies = replies
                        , arRuntime = runtime
                        , arDeps = deps
                        , arValidators = []
                        , arPackage = name
                        , arVersion = version
                        , arFile = unsafeFilename "ecluse-fixture-root-1.0.0.gem"
                        , arRespond = respond . responseToWai contract
                        }
                    Nothing
                )
        requestCount <- readIORef requests
        (response,,,,archive,requestCount) <$> readIORef observations <*> pure (mapMaybe lineMessage (T.lines logged)) <*> readIORef attempts

skippedCheckAuditSpec :: Spec
skippedCheckAuditSpec = describe "skipped-check evidence at the public artifact gate" $ do
    it "logs the skipped check once, at the artifact admission, and not for the packument that listed it" $
        testWithApplication (pure upstreamApp) $ \port -> withSweeper $ \deadlines -> do
            (metricsPort, _decisions) <- recordingMetricsPort
            rt <- testServeRuntime deadlines metricsPort
            deps <- skippingDeps port
            (_, logged) <- captureJsonLog $ \logEnv -> do
                packument <- captureServeWithLog logEnv npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
                statusCode (responseStatus packument) `shouldBe` 200
                tarball <- captureServeWithLog logEnv npmTarballContract rt (mountWith deps) (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
                statusCode (responseStatus tarball) `shouldBe` 200
            let evidence = filter (T.isInfixOf "skipped for unavailability") (lines logged)
            length evidence `shouldBe` 1
            for_ ["\"sev\":\"Warning\"", "\"package\":\"leftpad\"", "\"version\":\"1.0.0\"", "\"rule\":\"DenyIfCve\"", "\"cause\":\"no advisory database loaded\""] $ \field ->
                logged `shouldSatisfy` T.isInfixOf field

    it "logs the line once per admission identity for the life of the outage, and again after recovery" $
        testWithApplication (pure twoVersionUpstream) $ \port -> withSweeper $ \deadlines -> do
            (metricsPort, _decisions) <- recordingMetricsPort
            rt <- testServeRuntime deadlines metricsPort
            (reporter, deps) <- observedSkippingDeps port
            twoSkips <- prepare (ruleDepsOf reporter) (atDefaultPrecedence (Rules.DenyIfEpss (Rules.DenyIfEpssParams 0.5 Rules.FailNoDecision)) : skipPolicy)
            let serve logEnv d ver = do
                    tarball <- captureServeWithLog logEnv npmTarballContract rt (mountWith d) (serveTarball npmTarballReplies leftpadName (npmVersion ver) (unsafeFilename ("leftpad-" <> ver <> ".tgz")) defaultRequest)
                    statusCode (responseStatus tarball) `shouldBe` 200
                evidenceLines = length . filter (T.isInfixOf "skipped for unavailability") . lines
            (_, logged) <- captureJsonLog $ \logEnv -> do
                replicateM_ 5 (serve logEnv deps "1.0.0")
                serve logEnv deps "2.0.0"
                serve logEnv deps{pdRules = twoSkips} "1.0.0"
                replicateM_ 3 (serve logEnv deps "1.0.0")
                for_ ["DenyIfCve", "DenyIfEpss"] (reportSource reporter . SourceAnswered)
                serve logEnv deps "1.0.0"
            evidenceLines logged `shouldBe` 5
            length (filter (T.isInfixOf "\"version\":\"2.0.0\"") (lines logged)) `shouldBe` 1
            length (filter (T.isInfixOf "\"rule\":\"DenyIfEpss\"") (lines logged)) `shouldBe` 1

    it "logs nothing for a trusted private serve, which runs no rules" $
        testWithApplication (pure upstreamApp) $ \port -> withSweeper $ \deadlines -> do
            (metricsPort, _decisions) <- recordingMetricsPort
            rt <- testServeRuntime deadlines metricsPort
            deps <- withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show port))) <$> skippingDeps 1
            (_, logged) <- captureJsonLog $ \logEnv ->
                replicateM_ 3 $ do
                    tarball <- captureServeWithLog logEnv npmTarballContract rt (mountWith deps) (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
                    statusCode (responseStatus tarball) `shouldBe` 200
            logged `shouldSatisfy` (not . T.isInfixOf "skipped for unavailability")

skippingDeps :: Int -> IO PackumentDeps
skippingDeps publicPort = do
    base <- depsFor publicPort
    skipping <- prepare inertRuleDeps skipPolicy
    pure base{pdRules = skipping}

skipPolicy :: [PrecededRule]
skipPolicy = atDefaultPrecedence (Rules.DenyIfCve (Rules.DenyIfCveParams 8.0 Rules.FailNoDecision)) : allowPolicy

observedSkippingDeps :: Int -> IO (SourceReporter, PackumentDeps)
observedSkippingDeps publicPort = do
    base <- depsFor publicPort
    shared <- newTVarIO Healthy
    let reporter = sourceReporter 900 (pure fixedNow) (tvarOutageStore shared) (const pass)
    skipping <- prepare (ruleDepsOf reporter) skipPolicy
    pure (reporter, base{pdRules = skipping, pdNoteAdmission = noteAdmission reporter})

ruleDepsOf :: SourceReporter -> RuleDeps
ruleDepsOf reporter = inertRuleDeps{rdSourceReporter = reporter}

twoVersionUpstream :: Application
twoVersionUpstream req respond =
    case rawPathInfo req of
        "/leftpad" ->
            respond (responseLBS status200 [(hContentType, "application/json")] (encode (privatePackumentOver host (sha512Integrity artifactBytes) ["1.0.0", "2.0.0"] "2.0.0")))
        path
            | "/leftpad/-/leftpad-" `BS.isPrefixOf` path ->
                respond (responseLBS status200 [(hContentType, "application/octet-stream")] (LBS.fromStrict artifactBytes))
        _ -> respond (responseLBS status404 [] "")
  where
    host = maybe "localhost" snd (find ((== hHost) . fst) (requestHeaders req))

-- A public read the artifact routes cannot use refuses 502, as the listing does on the same read. Only an unavailable one keeps 503.
publicReadFailureSpec :: Spec
publicReadFailureSpec = describe "a failed public version read on the artifact routes" $
    for_ publicReadCases $ \(label, npmPublic, pypiPublic, expected) -> do
        it ("answers the npm artifact " <> show expected <> " when the public document " <> label <> ", for GET and HEAD") $
            testWithApplication (pure npmPublic) $ \publicPort -> withSweeper $ \deadlines -> do
                (metricsPort, decisions) <- recordingMetricsPort
                rt <- testServeRuntime deadlines metricsPort
                deps <- withPrivateBaseUrl Nothing <$> depsFor publicPort
                for_ [serveTarball, headTarball] $ \serve -> do
                    response <- captureServe npmTarballContract rt (mountWith deps) (serve npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
                    statusCode (responseStatus response) `shouldBe` expected
                decisions `shouldReturn` [Unavailable, Unavailable]

        it ("answers the PyPI distribution and its companion " <> show expected <> " when the public index " <> label <> ", for GET and HEAD") $
            testWithApplication (pure pypiPublic) $ \publicPort -> withSweeper $ \deadlines -> do
                (metricsPort, decisions) <- recordingMetricsPort
                rt <- testServeRuntime deadlines metricsPort
                prepared <- prepare inertRuleDeps allowPolicy
                let deps = (pypiServeDeps Nothing (loopbackRegistryUrl ("http://localhost:" <> show publicPort)) NoMirrorWrite prepared (pure fixedNow)){pdMountBaseUrl = "http://proxy.test"}
                for_ [(method, file) | method <- [methodGet, methodHead], file <- ["requests-1.0.0.tar.gz", "requests-1.0.0.tar.gz.metadata"]] $ \(method, file) -> do
                    response <- fetchPypiPath rt deps method file []
                    statusCode (simpleStatus response) `shouldBe` expected
                decisions `shouldReturn` replicate 4 Unavailable
  where
    publicReadCases :: [(String, Application, Application, Int)]
    publicReadCases =
        [ ("names another package", answering status200 (encode misnamedPackument), misnamedPypiApp, 502)
        , ("does not decode", answering status200 "not a document", answering status200 "not a document", 502)
        , ("answers 400", answering status400 "", answering status400 "", 502)
        , ("answers 401", answering status401 "", answering status401 "", 502)
        , ("answers 403", answering status403 "", answering status403 "", 502)
        , ("answers 503", answering status503 "", answering status503 "", 503)
        ]
    answering status body _ respond = respond (responseLBS status [(hContentType, "application/json")] body)
