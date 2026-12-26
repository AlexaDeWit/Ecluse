-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Which private-origin metadata outcomes leave the artifact leg nothing to stream, and how PyPI first-party private artifacts answer.
module Ecluse.Core.Server.Pipeline.Tarball.PrivateSpec (spec) where

import Data.Aeson (Value (Bool, String), encode)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (lookup)
import Network.HTTP.Types (Method, Status, hContentType, methodGet, methodHead, status200, status302, status401, status404, status429, status500, status503, statusCode)
import Network.Wai (Application, Request (rawPathInfo), defaultRequest, responseHeaders, responseLBS, responseStatus)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Internal (Response)
import Network.Wai.Test (SResponse (..))
import Test.Hspec
import UnliftIO.Exception (throwIO)

import Ecluse.Core.Fault (RetryAfter (RetryAfter))
import Ecluse.Core.Registry.Adapter.Capability (AdapterArtifact (artifactHosts))
import Ecluse.Core.Registry.Metadata (MetadataError (MetadataAbsent, MetadataAuthorisationFailure, MetadataHttpFailure, MetadataNameMismatch, MetadataUndecodable))
import Ecluse.Core.Registry.Npm.Route.Internal (npmTarballContract, npmTarballReplies)
import Ecluse.Core.Registry.PyPI.Route.Internal (artifactCoordinate)
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Context (PackumentDeps (pdArtifact, pdFirstParty, pdMountBaseUrl), ResponseAction (RunPipeline), ServeRuntime)
import Ecluse.Core.Server.Pipeline (serveTarball)
import Ecluse.Core.Server.Pipeline.Origin (OriginMiss (MissAbsent, MissUnresolved), ReadFailure (ReadInvalid, ReadUnavailable))
import Ecluse.Core.Server.Pipeline.Shared (hRetryAfter)
import Ecluse.Core.Server.Pipeline.Sidecar (sidecarAction)
import Ecluse.Core.Server.Pipeline.Support
import Ecluse.Core.Server.Pipeline.Tarball.Private (privateMetadataMiss)
import Ecluse.Core.Server.Upstream (MirrorServePlan (MirrorOnAdmit, NoMirrorWrite))
import Ecluse.Core.Telemetry.Metrics (Decision (Deny, Unavailable))
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpUpstreamFetchError))
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Log (captureJsonLog, lineField, lineMessage)
import Ecluse.Test.Package (leftpadName, npmVersion, requestsName, unsafeFilename)
import Ecluse.Test.Port (noopMetricsPort, recordingDenials, recordingMetricsPort)
import Ecluse.Test.Registry.PyPI (simpleFile, simpleIndex, withFileKeys)
import Ecluse.Test.Server.Handler (MissingFixtureResponse (MissingFixtureResponse), captureServe, responseBytes, testServeRuntime)
import Ecluse.Test.Server.Mount (pypiServeDeps, withPrivateBaseUrl)
import Ecluse.Test.Wai (closedResponse, countingUpstream, selfBaseUrl)

spec :: Spec
spec = do
    pypiPrivateArtifactSpec
    privateMissSpec

privateMissSpec :: Spec
privateMissSpec = describe "privateMetadataMiss -- the metadata faults the artifact leg answers from" $ do
    it "settles only a 404 as an absence, and leaves an access refusal to its own reply" $ do
        privateMetadataMiss MetadataAbsent `shouldBe` Just MissAbsent
        privateMetadataMiss (MetadataAuthorisationFailure 403) `shouldBe` Nothing

    it "refuses a private identity fault as an invalid reply, so no public namesake serves" $ do
        privateMetadataMiss (MetadataNameMismatch "other-package") `shouldBe` Just (MissUnresolved ReadInvalid)
        privateMetadataMiss MetadataUndecodable `shouldBe` Just (MissUnresolved ReadInvalid)
        privateMetadataMiss (MetadataHttpFailure 302 Nothing) `shouldBe` Just (MissUnresolved ReadInvalid)

    it "keeps an unavailable private registry's delay" $
        privateMetadataMiss (MetadataHttpFailure 503 (Just (RetryAfter 30))) `shouldBe` Just (MissUnresolved (ReadUnavailable (Just (RetryAfter 30))))

pypiPrivateArtifactSpec :: Spec
pypiPrivateArtifactSpec = describe "PyPI first-party private artifacts" $ do
    it "keeps indexed private addressing when the public artifact host list is empty" $ withSweeper $ \deadlines -> do
        rt <- testServeRuntime deadlines noopMetricsPort
        privateHits <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream privateHits (pypiPrivateApp status404))) $ \privatePort -> do
            let deps = pypiPrivateDeps privatePort 1
                independent = deps{pdArtifact = (pdArtifact deps){artifactHosts = []}}
            response <- capturePypiArtifact rt independent methodGet
            statusCode (responseStatus response) `shouldBe` 404
            readIORef privateHits `shouldReturn` 2

    it "keeps npm's conventional private path when it declares a public artifact host" $ withSweeper $ \deadlines -> do
        rt <- testServeRuntime deadlines noopMetricsPort
        privateHits <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream privateHits upstreamApp)) $ \privatePort -> do
            deps <- depsFor 1
            let privateDeps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) deps
                independent = privateDeps{pdArtifact = (pdArtifact privateDeps){artifactHosts = ["https://artifacts.example"]}}
            response <- captureServe npmTarballContract rt (mountWith independent) (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
            statusCode (responseStatus response) `shouldBe` 200
            readIORef privateHits `shouldReturn` 1

    it "answers 503 without a suggested delay when the private origin cannot be read" $ withSweeper $ \deadlines -> do
        (metricsPort, decisions) <- recordingMetricsPort
        rt <- testServeRuntime deadlines metricsPort
        publicHits <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream publicHits upstreamApp)) $ \publicPort -> do
            let deps = pypiPrivateDeps 1 publicPort
            for_ [methodGet, methodHead] $ \method -> do
                response <- capturePypiArtifact rt deps method
                statusCode (responseStatus response) `shouldBe` 503
                lookup hRetryAfter (responseHeaders response) `shouldBe` Nothing
            readIORef publicHits `shouldReturn` 0
            decisions `shouldReturn` [Unavailable, Unavailable]

    it "answers 503 for a name outside first-party when the private index cannot be read, without a public read" $ withSweeper $ \deadlines -> do
        (metricsPort, decisions) <- recordingMetricsPort
        rt <- testServeRuntime deadlines metricsPort
        publicHits <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream publicHits (pypiPublicApp status200))) $ \publicPort -> do
            let deps = (pypiPrivateDeps 1 publicPort){pdFirstParty = const False}
            for_ [methodGet, methodHead] $ \method -> do
                response <- capturePypiArtifact rt deps method
                statusCode (responseStatus response) `shouldBe` 503
                lookup hRetryAfter (responseHeaders response) `shouldBe` Nothing
            readIORef publicHits `shouldReturn` 0
            decisions `shouldReturn` [Unavailable, Unavailable]

    for_ [(status404, 404, Deny), (status302, 502, Unavailable), (status429, 503, Unavailable), (status500, 503, Unavailable)] $ \(privateStatus, expectedStatus, expectedDecision) ->
        it ("answers " <> show expectedStatus <> " after a private index hit and artifact HTTP " <> show (statusCode privateStatus)) $ withSweeper $ \deadlines -> do
            (metricsPort, decisions) <- recordingMetricsPort
            rt <- testServeRuntime deadlines metricsPort
            publicHits <- newIORef (0 :: Int)
            privateHits <- newIORef (0 :: Int)
            testWithApplication (pure (countingUpstream publicHits upstreamApp)) $ \publicPort ->
                testWithApplication (pure (countingUpstream privateHits (pypiPrivateApp privateStatus))) $ \privatePort -> do
                    for_ [methodGet, methodHead] $ \method -> do
                        response <- capturePypiArtifact rt (pypiPrivateDeps privatePort publicPort) method
                        statusCode (responseStatus response) `shouldBe` expectedStatus
                        lookup hRetryAfter (responseHeaders response) `shouldBe` Nothing
                    readIORef privateHits `shouldReturn` 4
                    readIORef publicHits `shouldReturn` 0
                    decisions `shouldReturn` [expectedDecision, expectedDecision]

    for_ [("requests-1.0.0.tar.gz", "artifact"), ("requests-1.0.0.tar.gz.metadata", "companion")] $ \(file, served) ->
        it ("answers 502 for the " <> served <> " of a name outside first-party when the private index names another project, without a public read") $ withSweeper $ \deadlines -> do
            rt <- testServeRuntime deadlines noopMetricsPort
            publicHits <- newIORef (0 :: Int)
            testWithApplication (pure (countingUpstream publicHits (pypiPublicAppWith True status200))) $ \publicPort ->
                testWithApplication (pure misnamedPypiApp) $ \privatePort -> do
                    let deps = (pypiPrivateDeps privatePort publicPort){pdFirstParty = const False}
                    for_ [methodGet, methodHead] $ \method -> do
                        response <- fetchPypiPath rt deps method file []
                        statusCode (simpleStatus response) `shouldBe` 502
                    readIORef publicHits `shouldReturn` 0

    for_ [(status302, 502, Nothing), (status503, 503, Just "120")] $ \(companionStatus, expectedStatus, expectedRetry) ->
        it ("answers " <> show expectedStatus <> " after a private index hit and companion HTTP " <> show (statusCode companionStatus) <> ", without a public read") $ withSweeper $ \deadlines -> do
            rt <- testServeRuntime deadlines noopMetricsPort
            publicHits <- newIORef (0 :: Int)
            testWithApplication (pure (countingUpstream publicHits (pypiPublicAppWith True status200))) $ \publicPort ->
                testWithApplication (pure (pypiPrivateCompanionApp companionStatus)) $ \privatePort ->
                    for_ [methodGet, methodHead] $ \method -> do
                        response <- fetchPypiPath rt (pypiPrivateDeps privatePort publicPort){pdFirstParty = const False} method "requests-1.0.0.tar.gz.metadata" []
                        statusCode (simpleStatus response) `shouldBe` expectedStatus
                        lookup hRetryAfter (simpleHeaders response) `shouldBe` expectedRetry
            readIORef publicHits `shouldReturn` 0

    let unavailable = [(Nothing, Metric.ReasonUnavailable)]
        absent = [(Nothing, Metric.ReasonAbsent)]
    for_ [(status200, 200, Metric.Admit, []), (status401, 403, Metric.Deny, []), (status302, 502, Metric.Unavailable, unavailable), (status404, 200, Metric.Admit, []), (status503, 503, Metric.Unavailable, unavailable)] $ \(companionStatus, expectedStatus, decision, counted) ->
        it ("records one decision per request after a private index hit and companion HTTP " <> show (statusCode companionStatus)) $ withSweeper $ \deadlines -> do
            (recording, decisions) <- recordingMetricsPort
            (metrics, denials) <- recordingDenials recording
            rt <- testServeRuntime deadlines metrics
            testWithApplication (pure (pypiPublicAppWith True status200)) $ \publicPort ->
                testWithApplication (pure (pypiPrivateCompanionApp companionStatus)) $ \privatePort ->
                    for_ [methodGet, methodHead] $ \method -> do
                        response <- fetchPypiPath rt (pypiPrivateDeps privatePort publicPort){pdFirstParty = const False} method "requests-1.0.0.tar.gz.metadata" []
                        statusCode (simpleStatus response) `shouldBe` expectedStatus
            decisions `shouldReturn` [decision, decision]
            denials `shouldReturn` counted <> counted

    for_ ["requests-1.0.0.tar.gz", "requests-1.0.0.tar.gz.metadata"] $ \file ->
        it ("warns with the host and answers 503 when the private registry drops the read of " <> toString file) $ withSweeper $ \deadlines -> do
            failures <- newIORef []
            rt <- testServeRuntime deadlines noopMetricsPort{mpUpstreamFetchError = \upstream cause -> modifyIORef' failures (<> [(upstream, cause)])}
            testWithApplication (pure (pypiPublicAppWith True status200)) $ \publicPort ->
                testWithApplication (pure pypiPrivateDroppingApp) $ \privatePort -> do
                    (response, logged) <- captureJsonLog $ \logEnv ->
                        fetchPypiPathLogging logEnv rt (pypiPrivateDeps privatePort publicPort) methodGet file []
                    statusCode (simpleStatus response) `shouldBe` 503
                    [lineField ["data", "upstream"] line | line <- lines logged, lineMessage line == Just "a file read could not reach the upstream, so the download failed"]
                        `shouldBe` [Just ("localhost:" <> show privatePort)]
            readIORef failures >>= (`shouldSatisfy` \counted -> map fst counted == [Metric.Private])

    it "counts a failed private artifact and companion read as upstream errors, and an absent one as none" $ withSweeper $ \deadlines -> do
        failures <- newIORef []
        rt <- testServeRuntime deadlines noopMetricsPort{mpUpstreamFetchError = \upstream cause -> modifyIORef' failures (<> [(upstream, cause)])}
        testWithApplication (pure (pypiPublicAppWith True status200)) $ \publicPort -> do
            let fetched app file = testWithApplication (pure app) $ \privatePort ->
                    void (fetchPypiPath rt (pypiPrivateDeps privatePort publicPort) methodGet file [])
            fetched (pypiPrivateApp status500) "requests-1.0.0.tar.gz"
            fetched (pypiPrivateCompanionApp status500) "requests-1.0.0.tar.gz.metadata"
            fetched (pypiPrivateCompanionApp status404) "requests-1.0.0.tar.gz.metadata"
        readIORef failures `shouldReturn` replicate 2 (Metric.Private, Metric.UpstreamStatus)

    for_ [(status500, [(Metric.Public, Metric.UpstreamStatus)]), (status404, []), (status200, [])] $ \(publicStatus, counted) ->
        it ("counts " <> show (length counted) <> " upstream errors for a public companion relayed as HTTP " <> show (statusCode publicStatus)) $ withSweeper $ \deadlines -> do
            failures <- newIORef []
            rt <- testServeRuntime deadlines noopMetricsPort{mpUpstreamFetchError = \upstream cause -> modifyIORef' failures (<> [(upstream, cause)])}
            testWithApplication (pure (pypiPublicAppWith True publicStatus)) $ \publicPort -> do
                let deps = (pypiServeDeps Nothing (loopbackRegistryUrl ("http://localhost:" <> show publicPort)) NoMirrorWrite [] (pure fixedNow)){pdMountBaseUrl = "http://proxy.test"}
                response <- fetchPypiPath rt deps methodGet "requests-1.0.0.tar.gz.metadata" []
                simpleStatus response `shouldBe` publicStatus
            readIORef failures `shouldReturn` counted

    for_ [("requests-1.0.0.tar.gz.metadata", 200, Metric.Admit, []), ("requests-9.0.0.tar.gz.metadata", 404, Metric.Absent, absent)] $ \(file, expectedStatus, decision, counted) ->
        it ("records one decision per request for the public companion " <> toString file) $ withSweeper $ \deadlines -> do
            (recording, decisions) <- recordingMetricsPort
            (metrics, denials) <- recordingDenials recording
            rt <- testServeRuntime deadlines metrics
            testWithApplication (pure (pypiPublicAppWith True status200)) $ \publicPort -> do
                let deps = (pypiServeDeps Nothing (loopbackRegistryUrl ("http://localhost:" <> show publicPort)) NoMirrorWrite [] (pure fixedNow)){pdMountBaseUrl = "http://proxy.test"}
                for_ [methodGet, methodHead] $ \method -> do
                    response <- fetchPypiPath rt deps method file []
                    statusCode (simpleStatus response) `shouldBe` expectedStatus
            decisions `shouldReturn` [decision, decision]
            denials `shouldReturn` counted <> counted

    for_ [(status302, 502, "returned an invalid or unusable reply"), (status503, 503, "was unavailable")] $ \(companionStatus, expectedStatus, expectedWords) ->
        it ("keeps the first-party wording after a private index hit and companion HTTP " <> show (statusCode companionStatus) <> ", without a public read") $ withSweeper $ \deadlines -> do
            rt <- testServeRuntime deadlines noopMetricsPort
            publicHits <- newIORef (0 :: Int)
            testWithApplication (pure (countingUpstream publicHits (pypiPublicAppWith True status200))) $ \publicPort ->
                testWithApplication (pure (pypiPrivateCompanionApp companionStatus)) $ \privatePort -> do
                    response <- captureWordedCompanion rt (pypiPrivateDeps privatePort publicPort)
                    statusCode (responseStatus response) `shouldBe` expectedStatus
                    body <- responseBytes response
                    LBS.toStrict body `shouldSatisfy` BS.isInfixOf ("the private upstream for this first-party artifact " <> expectedWords)
            readIORef publicHits `shouldReturn` 0

pypiPrivateDeps :: Int -> Int -> PackumentDeps
pypiPrivateDeps privatePort publicPort =
    (pypiServeDeps (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) (loopbackRegistryUrl ("http://localhost:" <> show publicPort)) (MirrorOnAdmit (loopbackRegistryUrl "http://mirror.test")) [] (pure fixedNow))
        { pdFirstParty = (== requestsName)
        }

capturePypiArtifact :: ServeRuntime -> PackumentDeps -> Method -> IO Response
capturePypiArtifact rt deps method = captureRouted rt (pypiBinding deps) method ["simple", "requests", "requests-1.0.0.tar.gz"]

-- The companion of the requests sdist under npm's error body, because a PyPI refusal carries no words to read.
captureWordedCompanion :: ServeRuntime -> PackumentDeps -> IO Response
captureWordedCompanion rt deps =
    case uncurry (sidecarAction npmTarballReplies methodGet requestsName) <$> artifactCoordinate requestsName "requests-1.0.0.tar.gz" of
        Just (RunPipeline _ action) -> captureServe npmTarballContract rt (pypiBinding deps) (action defaultRequest)
        _ -> throwIO MissingFixtureResponse

pypiPrivateApp :: Status -> Application
pypiPrivateApp privateStatus req respond
    | rawPathInfo req == "/simple/requests/" =
        respond (responseLBS status200 [(hContentType, "application/vnd.pypi.simple.v1+json")] (encode index))
    | otherwise = respond (responseLBS privateStatus [] "private refusal")
  where
    index = simpleIndex "requests" [withFileKeys [("url", String (selfBaseUrl req <> "/files/requests-1.0.0.tar.gz"))] (simpleFile "requests-1.0.0.tar.gz")]

-- A private index whose one file and its companion are dropped without an answer.
pypiPrivateDroppingApp :: Application
pypiPrivateDroppingApp req respond
    | rawPathInfo req == "/simple/requests/" = pypiPrivateCompanionApp status200 req respond
    | otherwise = respond closedResponse

-- A private index whose one file declares a companion that answers with the given status.
pypiPrivateCompanionApp :: Status -> Application
pypiPrivateCompanionApp companionStatus req respond
    | rawPathInfo req == "/simple/requests/" = respond (responseLBS status200 [(hContentType, "application/vnd.pypi.simple.v1+json")] (encode index))
    | otherwise = respond (responseLBS companionStatus [(hRetryAfter, "120")] "private refusal")
  where
    index = simpleIndex "requests" [withFileKeys [("url", String (selfBaseUrl req <> "/files/requests-1.0.0.tar.gz")), ("core-metadata", Bool True)] (simpleFile "requests-1.0.0.tar.gz")]
