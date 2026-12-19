-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Client responses and metrics through core handlers and ecosystem routes.
module Ecluse.Core.Server.PipelineSpec (spec) where

import Data.Aeson (encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (lookup)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime (UTCTime), fromGregorian)
import Network.HTTP.Types (hContentType, methodGet, methodHead, status200, status206, status302, status304, status400, status401, status403, status404, status410, status429, status500, status503, statusCode)
import Network.HTTP.Types.Header (RequestHeaders, hAcceptEncoding, hContentEncoding, hContentRange, hDate, hLocation)
import Network.Wai (Application, Request (rawPathInfo, requestHeaders), defaultRequest, mapResponseHeaders, responseHeaders, responseLBS, responseStatus)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Internal (Response)
import Network.Wai.Test (SResponse (..), runSession)
import Network.Wai.Test qualified as WaiTest
import Test.Hspec
import UnliftIO.Exception (throwIO)

import Ecluse.Core.Credential (ClientCredential (credSecret), bareCredential, mkSecret, unSecret)
import Ecluse.Core.Cve (AdvisoryRange (AdvisoryRange))
import Ecluse.Core.Cve.Types (DbEtag (DbEtag))
import Ecluse.Core.Osv.Types (UpperBound (Unbounded))
import Ecluse.Core.Registry.Maintenance (ConsentVerdict (ConsentWithheld), StoreClass (StorePreserved), StoreFacts (factBackend))
import Ecluse.Core.Registry.Npm.Credential (npmCredential)
import Ecluse.Core.Registry.Npm.Route.Internal (npmPackumentContract, npmPackumentReplies, npmTarballContract, npmTarballReplies)
import Ecluse.Core.Registry.Request (CredentialMapping, credentialMapping)
import Ecluse.Core.Registry.Sweep (sweepCycle)
import Ecluse.Core.Registry.Sweep.Outcome (CycleOutcome (outcomeTally), SweepTally (tallyDeleted, tallyExamined))
import Ecluse.Core.Registry.Sweep.Types (SweepMount (smFirstParty), SweepPacing (swpShape), SweepShape (SweepCandidates, SweepEverything), deletingCache)
import Ecluse.Core.Rules (PreparedRule, prepare)
import Ecluse.Core.Rules.Types (PrecededRule)
import Ecluse.Core.Rules.Types qualified as Rules
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Admission (newServeAdmission, newServeAdmissionTuned, withServeAdmission)
import Ecluse.Core.Server.Admission.Meter (meterSnapshot)
import Ecluse.Core.Server.Admission.Types (MeterSnapshot (snChargedBytes))
import Ecluse.Core.Server.Context (PackumentDeps (pdFirstParty, pdInboundToken, pdMountBaseUrl, pdRules), RequestCtx (RequestCtx), ServeRuntime (srMemoryMeter, srMetrics), runHandler)
import Ecluse.Core.Server.Contract (responseToWai)
import Ecluse.Core.Server.Pipeline (headTarball, servePackument, serveTarball)
import Ecluse.Core.Server.Pipeline.Shared (hRetryAfter)
import Ecluse.Core.Server.Pipeline.Support
import Ecluse.Core.Server.Upstream (MirrorServePlan (NoMirrorWrite))
import Ecluse.Core.Telemetry.Metrics (Decision (Admit, Deny, Unavailable), SweepResult (SweepDeleted), SweepTarget (SweepPrivate))
import Ecluse.Core.Version (Version)
import Ecluse.Test.Cve (fakeCveLookup)
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Log (captureJsonLog, newTestLogEnv)
import Ecluse.Test.Maintenance (FakeStore (fakeMaintenance, readFakeContents, writeFakeContents), FakeStoreConfig (fakeClass, fakeConsent, fakeFacts, fakeManifests), defaultFakeStoreConfig, heldVersions, newFakeStore, seededStoreConfig, servedVersion, servedVersions)
import Ecluse.Test.Package (leftpadName, npmVersion, sampleDetails, sampleManifest, unsafeFilename)
import Ecluse.Test.Port (noopMetricsPort, recordingMetricsPort)
import Ecluse.Test.Rules (admittedBy, atDefaultPrecedence, atPrecedence, blockedBy, evalRules, inertRuleDeps, isUndecidable, servingRuleDeps)
import Ecluse.Test.Server.Handler (MissingFixtureResponse (MissingFixtureResponse), captureServe, captureServeWithLog, responseBytes, testServeRuntime, testServeRuntimeWith)
import Ecluse.Test.Server.Mount (pypiServeDeps, withPrivateBaseUrl)
import Ecluse.Test.Sweep (RecordedSweep (recPorts, recTargetResults), recordingPorts, testMount, testPacing, withPrivateCache)
import Ecluse.Test.Wai (countingUpstream)

-- | Pin client responses and metrics, including trusted reads after a policy change.
spec :: Spec
spec = describe "Ecluse.Core.Server.Pipeline (core handlers over a ServeRuntime)" $ do
    admissionLifetimeSpec
    cacheRetentionSpec

    for_ [(status200, Admit), (status304, Admit), (status401, Deny), (status403, Deny)] $ \(upstreamStatus, expected) ->
        it ("records private artifact HTTP " <> show (statusCode upstreamStatus) <> " as " <> show expected <> " for GET and HEAD") $
            testWithApplication (pure (\_ respond -> respond (responseLBS upstreamStatus [] "private response"))) $ \port -> withSweeper $ \deadlines -> do
                (metricsPort, decisions) <- recordingMetricsPort
                rt <- testServeRuntime deadlines metricsPort
                base <- depsFor 1
                let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show port))) base
                for_ [serveTarball, headTarball] $ \serve -> do
                    response <- captureServe npmTarballContract rt (mountWith deps) (serve npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
                    statusCode (responseStatus response) `shouldBe` if expected == Deny then 403 else statusCode upstreamStatus
                decisions `shouldReturn` [expected, expected]

    it "serves a merged packument and records an admit through the metrics port" $
        testWithApplication (pure upstreamApp) $ \port -> withSweeper $ \deadlines -> do
            (metricsPort, decisions) <- recordingMetricsPort
            rt <- testServeRuntime deadlines metricsPort
            deps <- depsFor port
            resp <- captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
            statusCode (responseStatus resp) `shouldBe` 200
            decisions >>= (`shouldBe` [Admit])

    it "records an unavailability and renders 503 when no upstream resolves" $ withSweeper $ \deadlines -> do
        (metricsPort, decisions) <- recordingMetricsPort
        rt <- testServeRuntime deadlines metricsPort
        deps <- closedPrivate <$> depsFor 1
        resp <- captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
        statusCode (responseStatus resp) `shouldBe` 503
        decisions >>= (`shouldBe` [Unavailable])

    it "admits exactly the credential presentation the mount's ecosystem declares" $ withSweeper $ \deadlines -> do
        (metricsPort, _decisions) <- recordingMetricsPort
        rt <- testServeRuntime deadlines metricsPort
        -- Closed upstream ports distinguish edge refusal from an admitted request's fetch failure.
        gated <- gatedDeps
        let serveUnder mapping headers =
                statusCode . responseStatus
                    <$> captureServe
                        npmPackumentContract
                        rt
                        (mountUnder mapping gated)
                        (servePackument npmPackumentReplies leftpadName (requestWith headers))
        serveUnder npmCredential [("Authorization", "Bearer " <> edgeToken)] >>= (`shouldBe` 503)
        serveUnder npmCredential [("X-Api-Key", edgeToken)] >>= (`shouldBe` 401)
        serveUnder apiKeyCredential [("X-Api-Key", edgeToken)] >>= (`shouldBe` 503)
        serveUnder apiKeyCredential [("Authorization", "Bearer " <> edgeToken)] >>= (`shouldBe` 401)

    it "refuses public metadata and direct artifacts on MAL evidence with structured audit IDs" $
        testWithApplication (pure upstreamApp) $ \port -> withSweeper $ \deadlines -> do
            rt <- testServeRuntime deadlines noopMetricsPort
            base <- depsFor port
            let source = servingRuleDeps (DbEtag "mal-generation") (fakeCveLookup [("leftpad", AdvisoryRange "MAL-pipeline" Nothing Nothing Unbounded Nothing)])
            rules <- prepare source (atDefaultPrecedence (Rules.DenyIfKnownMalicious Rules.FailDeny) : allowPolicy)
            let deps = withPrivateBaseUrl Nothing base{pdRules = rules}
            metadata <- captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
            statusCode (responseStatus metadata) `shouldBe` 404
            (_, logged) <- captureJsonLog $ \logEnv -> do
                artifact <- captureServeWithLog logEnv npmTarballContract rt (mountWith deps) (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
                statusCode (responseStatus artifact) `shouldBe` 403
            for_ ["\"rule\":\"DenyIfKnownMalicious\"", "\"cve\":\"MAL-pipeline\""] $ \field ->
                logged `shouldSatisfy` T.isInfixOf field

    it "serves a gated tarball and records an admit, driving the metrics and tracing ports" $
        testWithApplication (pure upstreamApp) $ \port -> withSweeper $ \deadlines -> do
            (metricsPort, decisions) <- recordingMetricsPort
            rt <- testServeRuntime deadlines metricsPort
            deps <- depsFor port
            resp <-
                captureServe
                    npmTarballContract
                    rt
                    (mountWith deps)
                    (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
            statusCode (responseStatus resp) `shouldBe` 200
            decisions >>= (`shouldBe` [Admit])

    it "answers 503 for every name when the private origin cannot be read, keeping a first-party name off the public upstream" $ withSweeper $ \deadlines -> do
        (metricsPort, decisions) <- recordingMetricsPort
        rt <- testServeRuntime deadlines metricsPort
        hits <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream hits upstreamApp)) $ \port -> do
            base <- closedPrivate <$> depsFor port
            let serveUnder firstParty =
                    captureServe
                        npmPackumentContract
                        rt
                        (mountWith base{pdFirstParty = firstParty})
                        (servePackument npmPackumentReplies leftpadName defaultRequest)
            -- A cold cache makes a zero count prove that the public leg never ran.
            firstParty <- serveUnder (== leftpadName)
            statusCode (responseStatus firstParty) `shouldBe` 503
            readIORef hits >>= (`shouldBe` 0)
            decisions >>= (`shouldBe` [Unavailable])
            thirdParty <- serveUnder (/= leftpadName)
            statusCode (responseStatus thirdParty) `shouldBe` 503
            readIORef hits >>= (`shouldSatisfy` (> 0))
            decisions >>= (`shouldBe` [Unavailable, Unavailable])

    for_ [(status404, 200, Admit), (status302, 502, Unavailable), (status400, 502, Unavailable), (status429, 503, Unavailable), (status500, 503, Unavailable), (status503, 503, Unavailable)] $ \(privateStatus, expectedStatus, expectedDecision) ->
        it ("answers " <> show expectedStatus <> " for a merged packument after private HTTP " <> show (statusCode privateStatus) <> " for GET and HEAD") $
            mergedListingAfter (responseLBS privateStatus [] "private refusal") expectedStatus Nothing expectedDecision

    for_ [(status429, 503, Just "120"), (status503, 503, Just "120"), (status302, 502, Nothing)] $ \(privateStatus, expectedStatus, expectedRetry) ->
        it ("answers " <> show expectedStatus <> " for a merged packument after private HTTP " <> show (statusCode privateStatus) <> " with Retry-After, keeping the delay only on a 503") $
            mergedListingAfter (responseLBS privateStatus [(hRetryAfter, "120")] "private refusal") expectedStatus expectedRetry Unavailable

    it "answers 502 for a merged packument after an undecodable private document for GET and HEAD" $
        mergedListingAfter (responseLBS status200 [(hContentType, "application/json")] "not a packument") 502 Nothing Unavailable

    it "answers 502 for a merged packument whose private document names another package, for GET and HEAD" $
        mergedListingAfter (responseLBS status200 [(hContentType, "application/json")] (encode misnamedPackument)) 502 Nothing Unavailable

    it "answers 502 in first-party wording when a first-party name's private origin redirects, without a public read" $ withSweeper $ \deadlines -> do
        (metricsPort, decisions) <- recordingMetricsPort
        rt <- testServeRuntime deadlines metricsPort
        hits <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream hits upstreamApp)) $ \publicPort ->
            testWithApplication (pure (\_ respond -> respond (responseLBS status302 [(hLocation, "http://elsewhere.test/leftpad")] ""))) $ \privatePort -> do
                base <- depsFor publicPort
                let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base{pdFirstParty = (== leftpadName)}
                response <- captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
                statusCode (responseStatus response) `shouldBe` 502
                body <- responseBytes response
                LBS.toStrict body `shouldSatisfy` BS.isInfixOf "first-party to this deployment"
                readIORef hits `shouldReturn` 0
                decisions `shouldReturn` [Unavailable]

    it "keeps a first-party artifact off the public upstream, answering 503 when the private port is closed" $ withSweeper $ \deadlines -> do
        (metricsPort, decisions) <- recordingMetricsPort
        rt <- testServeRuntime deadlines metricsPort
        hits <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream hits upstreamApp)) $ \port -> do
            base <- closedPrivate <$> depsFor port
            for_ [serveTarball, headTarball] $ \serve -> do
                firstParty <-
                    captureServe
                        npmTarballContract
                        rt
                        (mountWith base{pdFirstParty = (== leftpadName)})
                        (serve npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
                statusCode (responseStatus firstParty) `shouldBe` 503
                lookup hRetryAfter (responseHeaders firstParty) `shouldBe` Nothing
            readIORef hits `shouldReturn` 0
            decisions `shouldReturn` [Unavailable, Unavailable]

    for_ [(status404, 404, Deny), (status302, 502, Unavailable), (status400, 502, Unavailable), (status429, 503, Unavailable), (status500, 503, Unavailable), (status503, 503, Unavailable)] $ \(privateStatus, expectedStatus, expectedDecision) ->
        it ("keeps first-party artifact HTTP " <> show (statusCode privateStatus) <> " private, answering " <> show expectedStatus <> " for GET and HEAD") $ withSweeper $ \deadlines -> do
            (metricsPort, decisions) <- recordingMetricsPort
            rt <- testServeRuntime deadlines metricsPort
            publicHits <- newIORef (0 :: Int)
            testWithApplication (pure (countingUpstream publicHits upstreamApp)) $ \publicPort ->
                testWithApplication (pure (\_ respond -> respond (responseLBS privateStatus [] "private refusal"))) $ \privatePort -> do
                    base <- depsFor publicPort
                    let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base{pdFirstParty = (== leftpadName)}
                    for_ [serveTarball, headTarball] $ \serve -> do
                        response <-
                            captureServe
                                npmTarballContract
                                rt
                                (mountWith deps)
                                (serve npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
                        statusCode (responseStatus response) `shouldBe` expectedStatus
                        lookup hRetryAfter (responseHeaders response) `shouldBe` Nothing
                    readIORef publicHits `shouldReturn` 0
                    decisions `shouldReturn` [expectedDecision, expectedDecision]

    it "keeps the public artifact status, headers and bytes after a private 404" $
        testWithApplication (pure (dated upstreamApp)) $ \publicPort -> withSweeper $ \deadlines -> do
            rt <- testServeRuntime deadlines noopMetricsPort
            base <- depsFor publicPort
            logEnv <- newTestLogEnv
            let fetch deps =
                    runSession (WaiTest.request defaultRequest) $ \req respond ->
                        runHandler
                            logEnv
                            mempty
                            (RequestCtx rt (mountWith deps))
                            (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") req (respond . responseToWai npmTarballContract))
            baseline <- fetch (withPrivateBaseUrl Nothing base)
            simpleBody baseline `shouldBe` LBS.fromStrict artifactBytes
            let assertSame response = do
                    simpleStatus response `shouldBe` simpleStatus baseline
                    simpleHeaders response `shouldBe` simpleHeaders baseline
                    simpleBody response `shouldBe` simpleBody baseline
            testWithApplication (pure (\_ respond -> respond (responseLBS status404 [] "private refusal"))) $ \privatePort ->
                fetch (withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base) >>= assertSame

    it "refuses a merged artifact with 503 after a private outage, forwarding the private Retry-After, without a public read" $ withSweeper $ \deadlines -> do
        (metricsPort, decisions) <- recordingMetricsPort
        rt <- testServeRuntime deadlines metricsPort
        publicHits <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream publicHits upstreamApp)) $ \publicPort -> do
            base <- depsFor publicPort
            refusedArtifact rt (closedPrivate base) 503 Nothing
            for_ [(status429, []), (status500, []), (status503, []), (status429, [(hRetryAfter, "120")]), (status503, [(hRetryAfter, "120")])] $ \(privateStatus, headers) ->
                testWithApplication (pure (\_ respond -> respond (responseLBS privateStatus headers "private refusal"))) $ \privatePort ->
                    refusedArtifact rt (withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base) 503 (lookup hRetryAfter headers)
            readIORef publicHits `shouldReturn` 0
            decisions `shouldReturn` replicate 12 Unavailable

    it "refuses a merged artifact with 502 after a private redirect or another unexpected status, without a public read" $ withSweeper $ \deadlines -> do
        (metricsPort, decisions) <- recordingMetricsPort
        rt <- testServeRuntime deadlines metricsPort
        publicHits <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream publicHits upstreamApp)) $ \publicPort -> do
            base <- depsFor publicPort
            for_ [status302, status400, status410] $ \privateStatus ->
                testWithApplication (pure (\_ respond -> respond (responseLBS privateStatus [(hRetryAfter, "120")] "private refusal"))) $ \privatePort ->
                    refusedArtifact rt (withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base) 502 Nothing
            readIORef publicHits `shouldReturn` 0
            decisions `shouldReturn` replicate 6 Unavailable

    for_ [(200, upstreamApp), (206, partialUpstream)] $ \(expected, upstream) ->
        it ("relays an upstream " <> show expected <> " npm artifact unchanged to a client that accepts gzip, for GET and HEAD") $
            testWithApplication (pure (dated upstream)) $ \publicPort -> withSweeper $ \deadlines -> do
                rt <- testServeRuntime deadlines noopMetricsPort
                deps <- withPrivateBaseUrl Nothing <$> depsFor publicPort
                logEnv <- newTestLogEnv
                for_ [serveTarball, headTarball] $ \serve -> do
                    let fetch headers =
                            runSession (WaiTest.request defaultRequest{requestHeaders = headers}) $ \req respond ->
                                runHandler logEnv mempty (RequestCtx rt (mountWith deps)) (serve npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") req (respond . responseToWai npmTarballContract))
                    relaysUncoded expected fetch

    for_ [(200, status200), (206, status206)] $ \(expected, artifactStatus) ->
        it ("relays an upstream " <> show expected <> " PyPI distribution unchanged to a client that accepts gzip, for GET and HEAD") $
            testWithApplication (pure (dated (pypiPublicApp artifactStatus))) $ \publicPort -> withSweeper $ \deadlines -> do
                rt <- testServeRuntime deadlines noopMetricsPort
                prepared <- prepare inertRuleDeps allowPolicy
                let deps = (pypiServeDeps Nothing (loopbackRegistryUrl ("http://localhost:" <> show publicPort)) NoMirrorWrite prepared (pure (UTCTime (fromGregorian 2026 6 20) 0))){pdMountBaseUrl = "http://proxy.test"}
                for_ [methodGet, methodHead] $ \method ->
                    relaysUncoded expected (fetchPypiArtifact rt deps method)

    it "sheds packument work when metadata admission refuses" $ withSweeper $ \deadlines -> do
        (metricsPort, _decisions) <- recordingMetricsPort
        admission <- newServeAdmissionTuned deadlines 1 0 0
        rt <- testServeRuntimeWith deadlines admission metricsPort
        deps <- depsFor 1
        held <- withServeAdmission (srMetrics rt) admission (captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest))
        response <- either (const (throwIO MissingFixtureResponse)) pure held
        statusCode (responseStatus response) `shouldBe` 503
        (snd <$> find ((== hRetryAfter) . fst) (responseHeaders response)) `shouldBe` Just "1"

    it "releases metadata admission after an admitted operation completes" $
        testWithApplication (pure upstreamApp) $ \port -> withSweeper $ \deadlines -> do
            (metricsPort, _decisions) <- recordingMetricsPort
            admission <- newServeAdmissionTuned deadlines 1 0 0
            rt <- testServeRuntimeWith deadlines admission metricsPort
            deps <- depsFor port
            saturated <- withServeAdmission (srMetrics rt) admission (captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest))
            (statusCode . responseStatus <$> saturated) `shouldBe` Right 503
            admitted <- captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
            statusCode (responseStatus admitted) `shouldBe` 200

    it "sheds a tarball miss when its public metadata gate cannot acquire admission" $ withSweeper $ \deadlines -> do
        (metricsPort, _decisions) <- recordingMetricsPort
        admission <- newServeAdmissionTuned deadlines 1 0 0
        rt <- testServeRuntimeWith deadlines admission metricsPort
        deps <- depsFor 1
        held <-
            withServeAdmission (srMetrics rt) admission $
                captureServe
                    npmTarballContract
                    rt
                    (mountWith deps)
                    (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
        response <- either (const (throwIO MissingFixtureResponse)) pure held
        statusCode (responseStatus response) `shouldBe` 503
        (snd <$> find ((== hRetryAfter) . fst) (responseHeaders response)) `shouldBe` Just "1"

    it "does not hold metadata admission around a trusted private tarball stream" $
        testWithApplication (pure upstreamApp) $ \port -> withSweeper $ \deadlines -> do
            (metricsPort, _decisions) <- recordingMetricsPort
            admission <- newServeAdmission deadlines 1
            rt <- testServeRuntimeWith deadlines admission metricsPort
            deps <- depsFor 1
            let privateDeps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show port))) deps
            held <-
                withServeAdmission (srMetrics rt) admission $
                    captureServe
                        npmTarballContract
                        rt
                        (mountWith privateDeps)
                        (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
            (statusCode . responseStatus <$> held) `shouldBe` Right 200

    it "releases both gates before public artifact relay starts" $ withSweeper $ \deadlines -> do
        admission <- newServeAdmissionTuned deadlines 1 0 0
        rt <- testServeRuntimeWith deadlines admission noopMetricsPort
        released <- newIORef Nothing
        let upstream req respond = do
                when ("/leftpad/-/" `BS.isPrefixOf` rawPathInfo req) $ do
                    available <- withServeAdmission noopMetricsPort admission (pure ())
                    held <- snChargedBytes <$> meterSnapshot (srMemoryMeter rt)
                    writeIORef released (Just (available, held))
                upstreamApp req respond
        testWithApplication (pure upstream) $ \port -> do
            deps <- depsFor port
            response <-
                captureServe
                    npmTarballContract
                    rt
                    (mountWith deps)
                    (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
            statusCode (responseStatus response) `shouldBe` 200
            readIORef released `shouldReturn` Just (Right (), 0)

admissionLifetimeSpec :: Spec
admissionLifetimeSpec = describe "admission lifetime after removing an allow" $
    for_ [SweepCandidates, SweepEverything] $ \shape -> describe (show shape) $ do
        it "retains the copy and serves the next private GET when the only allow disappears" $
            checkLifetime shape (LifetimePolicy [] (== Rules.BlockedByDefault []) Retained) Sweepable
        it "removes the copy and denies the next GET when an existing identity deny becomes decisive" $
            checkLifetime shape winningDeny Sweepable
        it "keeps trusting the copy when an unchanged higher-priority allow still beats the deny" $
            checkLifetime
                shape
                (LifetimePolicy [atPrecedence 600 (Rules.AllowByIdentity "leftpad"), identityDeny] ((== Just "AllowByIdentity") . admittedBy) Retained)
                Sweepable
        it "retains the copy when unavailable advisory evidence wins ahead of the existing deny" $
            checkLifetime
                shape
                (LifetimePolicy [unavailableCveDeny, identityDeny] isUndecidable Retained)
                Sweepable
        it "retains the copy when unavailable advisory evidence is the only remaining rule" $
            checkLifetime
                shape
                (LifetimePolicy [unavailableCveDeny] isUndecidable Retained)
                Sweepable
        for_ [FirstParty, ConsentMissing, TargetPreserved] $ \guard' ->
            it ("retains the denied copy and serves the next private GET under " <> show guard') $
                checkLifetime shape winningDeny guard'
        it "removes a version whose manifest the store no longer serves, so the next private GET is denied" $
            checkLifetime shape winningDeny ManifestMissing
        it "retains a version with no manifest when no exact deny wins, so the next private GET serves it" $
            checkLifetime
                shape
                (LifetimePolicy [unavailableCveDeny] isUndecidable Retained)
                ManifestMissing

-- A trusted read restores the deleted version before the next grouped sweep.
cacheRetentionSpec :: Spec
cacheRetentionSpec = describe "a private read that retains a version the cycle removed" $
    it "serves the read untouched, removes the copy it restored, and keeps the version policy allows" $ do
        mirror <- newFakeStore (retentionStore "mirror" [deniedVersion, keptVersion])
        cache <- newFakeStore (retentionStore "cache" [])
        rules <- prepare inertRuleDeps [identityDeny]
        let mount = withPrivateCache (deletingCache (fakeMaintenance cache)) (testMount (fakeMaintenance mirror) rules [Rules.prRule identityDeny])
        cleared <- recordingPorts Nothing
        _ <- sweepCycle testPacing (recPorts cleared) [mount]
        heldVersions leftpadName mirror `shouldReturn` [keptVersion]
        heldVersions leftpadName cache `shouldReturn` []
        nextPrivateGet (retainingUpstream cache) rules True
        heldVersions leftpadName cache `shouldReturn` [deniedVersion]
        reconciled <- recordingPorts Nothing
        _ <- sweepCycle testPacing (recPorts reconciled) [mount]
        recTargetResults reconciled >>= (`shouldSatisfy` elem (SweepPrivate, SweepDeleted))
        heldVersions leftpadName cache `shouldReturn` []
        heldVersions leftpadName mirror `shouldReturn` [keptVersion]

-- Each store answers under its own backend name, because a grouped cycle keys its inventories on it.
retentionStore :: Text -> [Version] -> FakeStoreConfig
retentionStore backend versions =
    (seededStoreConfig [(leftpadName, versions)])
        { -- Both stores answer for the pair, so a delete never hides behind an unread manifest.
          fakeManifests = Map.singleton leftpadName (sampleManifest leftpadName [deniedVersion, keptVersion])
        , fakeFacts = (fakeFacts defaultFakeStoreConfig){factBackend = backend}
        }

-- A cache that retains what it serves, the way a read through an upstream relationship refills one.
retainingUpstream :: FakeStore -> Application
retainingUpstream store req respond = do
    writeFakeContents store (Map.singleton leftpadName (servedVersions [deniedVersion]))
    upstreamApp req respond

deniedVersion, keptVersion :: Version
deniedVersion = npmVersion "1.0.0"
keptVersion = npmVersion "2.0.0"

data CopyDisposition = Retained | Removed
    deriving stock (Eq)

-- An unread manifest still lets a rule that reads only identity decide.
data LifetimeStore = Sweepable | FirstParty | ConsentMissing | TargetPreserved | ManifestMissing
    deriving stock (Eq, Show)

stopsBeforeRules :: LifetimeStore -> Bool
stopsBeforeRules = \case
    FirstParty -> True
    ConsentMissing -> True
    TargetPreserved -> True
    Sweepable -> False
    ManifestMissing -> False

data LifetimePolicy = LifetimePolicy
    { lpRules :: [PrecededRule]
    , lpDecision :: Rules.Decision -> Bool
    , lpDisposition :: CopyDisposition
    }

identityDeny :: PrecededRule
identityDeny = atDefaultPrecedence (Rules.DenyByIdentity "leftpad@1.0.0")

unavailableCveDeny :: PrecededRule
unavailableCveDeny = atPrecedence 600 (Rules.DenyIfCve (Rules.DenyIfCveParams 0 Rules.FailDeny))

winningDeny :: LifetimePolicy
winningDeny = LifetimePolicy [identityDeny] ((== Just "DenyByIdentity") . blockedBy) Removed

checkLifetime :: SweepShape -> LifetimePolicy -> LifetimeStore -> Expectation
checkLifetime shape policy storeState = do
    ctx <- Rules.mkEvalContext (pure fixedNow) (pure Nothing)
    let version = npmVersion "1.0.0"
        details = sampleDetails leftpadName version
        initialPolicy = atPrecedence 700 (Rules.AllowByIdentity "leftpad@1.0.0") : lpRules policy
    initial <- prepare inertRuleDeps initialPolicy
    admittedBy <$> evalRules ctx initial (Rules.completeEvidence details) `shouldReturn` Just "AllowByIdentity"
    store <- newFakeStore (lifetimeStoreConfig storeState)
    preparedAfter <- prepare inertRuleDeps (lpRules policy)
    evalRules ctx preparedAfter (Rules.completeEvidence details) >>= (`shouldSatisfy` lpDecision policy)
    recorded <- recordingPorts Nothing
    let mount =
            (testMount (fakeMaintenance store) preparedAfter (map Rules.prRule (lpRules policy)))
                { smFirstParty = \name -> storeState == FirstParty && name == leftpadName
                }
    outcome <- sweepCycle testPacing{swpShape = shape} (recPorts recorded) [mount]
    let retained = stopsBeforeRules storeState || lpDisposition policy == Retained
        expectedVersions = [servedVersion version | retained]
        examined
            | stopsBeforeRules storeState = 0
            | shape == SweepCandidates && identityDeny `notElem` lpRules policy = 0
            | otherwise = 1
    tallyExamined (outcomeTally outcome) `shouldBe` examined
    tallyDeleted (outcomeTally outcome) `shouldBe` if retained then 0 else 1
    Map.lookup leftpadName <$> readFakeContents store `shouldReturn` Just expectedVersions
    nextPrivateGet (storedUpstream store) preparedAfter retained

lifetimeStoreConfig :: LifetimeStore -> FakeStoreConfig
lifetimeStoreConfig storeState = case storeState of
    ConsentMissing -> seeded{fakeConsent = ConsentWithheld "operator withdrew consent"}
    TargetPreserved -> seeded{fakeClass = StorePreserved "the store has an upstream"}
    ManifestMissing -> seeded{fakeManifests = Map.empty}
    _ -> seeded
  where
    version = npmVersion "1.0.0"
    seeded = seededStoreConfig [(leftpadName, [version])]

nextPrivateGet :: Application -> [PreparedRule] -> Bool -> Expectation
nextPrivateGet privateUpstream rules retained = do
    publicHits <- newIORef (0 :: Int)
    privateHits <- newIORef (0 :: Int)
    testWithApplication (pure (countingUpstream publicHits upstreamApp)) $ \publicPort ->
        testWithApplication (pure (countingUpstream privateHits privateUpstream)) $ \privatePort -> withSweeper $ \deadlines -> do
            (metricsPort, decisions) <- recordingMetricsPort
            rt <- testServeRuntime deadlines metricsPort
            base <- depsFor publicPort
            let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base{pdRules = rules}
            response <-
                captureServe
                    npmTarballContract
                    rt
                    (mountWith deps)
                    (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
            statusCode (responseStatus response) `shouldBe` if retained then 200 else 403
            decisions `shouldReturn` [if retained then Admit else Deny]
            readIORef privateHits `shouldReturn` 1
            readIORef publicHits `shouldReturn` if retained then 0 else 1

-- The private registry reads the same inventory that the sweep's delete capability mutates.
storedUpstream :: FakeStore -> Application
storedUpstream store req respond = do
    contents <- readFakeContents store
    if servedVersion (npmVersion "1.0.0") `elem` Map.findWithDefault [] leftpadName contents
        then upstreamApp req respond
        else respond (responseLBS status404 [] "")

-- A merged listing whose public origin admits leftpad and whose private origin gives one fixed answer.
mergedListingAfter :: Response -> Int -> Maybe ByteString -> Decision -> Expectation
mergedListingAfter privateResponse = listingOver (\_ respond -> respond privateResponse) upstreamApp id

-- The leftpad artifact refused for GET and HEAD with this status and Retry-After.
refusedArtifact :: ServeRuntime -> PackumentDeps -> Int -> Maybe ByteString -> Expectation
refusedArtifact rt deps expectedStatus expectedRetry =
    for_ [serveTarball, headTarball] $ \serve -> do
        response <- captureServe npmTarballContract rt (mountWith deps) (serve npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
        statusCode (responseStatus response) `shouldBe` expectedStatus
        lookup hRetryAfter (responseHeaders response) `shouldBe` expectedRetry

apiKeyCredential :: CredentialMapping
apiKeyCredential = credentialMapping recoverApiKey "X-Api-Key" (encodeUtf8 . unSecret . credSecret)
  where
    recoverApiKey headers = bareCredential . mkSecret . decodeUtf8 <$> lookup "X-Api-Key" headers

edgeToken :: (IsString s) => s
edgeToken = "edge-token"

-- Closed upstream ports distinguish an edge refusal from a fetch failure.
gatedDeps :: IO PackumentDeps
gatedDeps = do
    base <- closedPrivate <$> depsFor 1
    pure base{pdInboundToken = Just (mkSecret edgeToken)}

-- A private origin on a port that never listens, so every private read fails.
closedPrivate :: PackumentDeps -> PackumentDeps
closedPrivate = withPrivateBaseUrl (Just (loopbackRegistryUrl "http://localhost:1"))

-- Pin the upstream's Date, so two relays of one artifact cannot differ by a clock tick.
dated :: Application -> Application
dated upstream req respond = upstream req (respond . mapResponseHeaders ((hDate, "Thu, 01 Jan 2026 00:00:00 GMT") :))

-- A relay with and without Accept-Encoding gzip: the same status, headers and bytes, and no coding.
relaysUncoded :: Int -> (RequestHeaders -> IO SResponse) -> Expectation
relaysUncoded expected fetch = do
    plain <- fetch []
    offered <- fetch [(hAcceptEncoding, "gzip")]
    statusCode (simpleStatus offered) `shouldBe` expected
    simpleStatus offered `shouldBe` simpleStatus plain
    simpleHeaders offered `shouldBe` simpleHeaders plain
    simpleBody offered `shouldBe` simpleBody plain
    lookup hContentEncoding (simpleHeaders offered) `shouldBe` Nothing

-- An upstream that answers the artifact with a partial reply, as a range-serving store may.
partialUpstream :: Application
partialUpstream req respond
    | rawPathInfo req == "/leftpad/-/leftpad-1.0.0.tgz" =
        respond (responseLBS status206 [(hContentType, "application/octet-stream"), (hContentRange, "bytes 0-6/22")] (LBS.fromStrict (BS.take 7 artifactBytes)))
    | otherwise = upstreamApp req respond
