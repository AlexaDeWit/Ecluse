-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | A listing or artifact with nothing to serve refuses by the cause its origins and gate settled.
module Ecluse.Core.Server.Pipeline.Packument.RefusalSpec (spec) where

import Data.Aeson (KeyValue ((.=)), Value (Null), eitherDecode, encode, object)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (lookup)
import Data.Text qualified as T
import Network.HTTP.Types (Status (statusCode), hContentType, methodGet, methodHead, status200, status302, status400, status401, status403, status404, status500, status503)
import Network.HTTP.Types.Header (hLocation)
import Network.Wai (Application, Request (rawPathInfo), defaultRequest, responseHeaders, responseLBS, responseStatus)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Internal (Response)
import Test.Hspec
import UnliftIO (concurrently, mapConcurrently, timeout)

import Ecluse.Core.Ecosystem (Ecosystem (Cargo, Npm, PyPI, RubyGems), ecosystemName)
import Ecluse.Core.Registry.Cargo.Credential (cargoCredential)
import Ecluse.Core.Registry.Cargo.Route (cargoRouter)
import Ecluse.Core.Registry.Npm.Credential (npmCredential)
import Ecluse.Core.Registry.Npm.Route (npmRouter)
import Ecluse.Core.Registry.Npm.Route.Internal (npmPackumentContract, npmPackumentReplies)
import Ecluse.Core.Registry.PyPI.Credential (pypiCredential)
import Ecluse.Core.Registry.PyPI.Route (pypiRouter)
import Ecluse.Core.Registry.Request (CredentialMapping)
import Ecluse.Core.Registry.RubyGems.Credential (rubyReadCredential)
import Ecluse.Core.Registry.RubyGems.Route (rubyGemsRouter)
import Ecluse.Core.Rules (prepare)
import Ecluse.Core.Rules.Types qualified as Rules
import Ecluse.Core.Security (Limits (maxMetadataBytes), defaultLimits)
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Context (MountBinding (bindingRouter), MountRouter, PackumentDeps (pdLimits, pdMountBaseUrl, pdRules), ResponseAction (RunPipeline), RouteAction (RouteAction), ServeRuntime (srMetadataCache))
import Ecluse.Core.Server.Pipeline (servePackument)
import Ecluse.Core.Server.Pipeline.Shared (hRetryAfter)
import Ecluse.Core.Server.Pipeline.Support
import Ecluse.Core.Server.Upstream (MirrorServePlan (NoMirrorWrite))
import Ecluse.Core.Telemetry.Metrics (Decision (Deny, Unavailable))
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpCacheRequest))
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Log (captureJsonLog, lineField, lineMessage)
import Ecluse.Test.Package (hexSha1Of, leftpadName)
import Ecluse.Test.Port (noopMetricsPort, recordingDenials, recordingMetricsPort)
import Ecluse.Test.Registry.Cargo.Fixtures qualified as Cargo
import Ecluse.Test.Registry.Npm (VersionSpec (vsExtraPairs, vsHasInstallScript, vsIntegrity, vsShasum, vsVersion), packumentValue)
import Ecluse.Test.Registry.PyPI (simpleFile, simpleIndex)
import Ecluse.Test.Rules (atDefaultPrecedence, inertRuleDeps)
import Ecluse.Test.Server.Cache (newRetainingMetadataCache)
import Ecluse.Test.Server.Handler (captureServeWithLog, responseBytes, testServeRuntime)
import Ecluse.Test.Server.Mount (requiredAdapter, serveDepsFor, withPrivateBaseUrl)
import Ecluse.Test.Wai (selfBaseUrl)

spec :: Spec
spec = describe "listing and artifact refusals over a ServeRuntime" $ do
    absentNameSpec
    unconfiguredPrivateSpec
    privateAdmitsNothingSpec
    malformedListingSpec
    emptyListingSpec
    deniedListingSpec
    integrityDenialLogSpec
    refusedListingLogSpec

-- Both origins answering 404 settle the name as absent on every ecosystem. A failed public read beside a
-- private 404 does not, so its own cause answers: 503 with the public delay, or 502 for a reply Écluse cannot use.
absentNameSpec :: Spec
absentNameSpec = do
    describe "a name the private origin answers 404 for, through ecosystem routes" $
        for_ absentNameRoutes $ \(ecosystem, router, credential, listing, artifacts) -> do
            let named = toString (ecosystemName ecosystem) <> " "
                capturedAfter publicStatus metrics path =
                    withAbsentPrivate ecosystem router credential publicStatus metrics $ \rt binding ->
                        traverse (\method -> captureRouted rt binding method path) [methodGet, methodHead]
            for_ [(status404, 404), (status503, 503)] $ \(publicStatus, expectedStatus) ->
                for_ (listing : artifacts) $ \(route, path) ->
                    it (named <> route <> " answers " <> show expectedStatus <> " for GET and HEAD when the public origin answers " <> show (statusCode publicStatus)) $ do
                        responses <- capturedAfter publicStatus noopMetricsPort path
                        map (statusCode . responseStatus) responses `shouldBe` [expectedStatus, expectedStatus]
            it (named <> fst listing <> " records a not-found decision and its denial for GET and HEAD when neither origin holds the name") $ do
                (recording, decisions) <- recordingMetricsPort
                (metrics, denials) <- recordingDenials recording
                void (capturedAfter status404 metrics (snd listing))
                decisions `shouldReturn` [Metric.Absent, Metric.Absent]
                denials `shouldReturn` replicate 2 (Nothing, Metric.ReasonAbsent)
            it (named <> fst listing <> " answers 503 with the public Retry-After for GET and HEAD when the public origin answers 500 with one") $ do
                responses <-
                    withPrivateOrigin (Just notFoundOrigin) $ \privatePort ->
                        withPublicReply ecosystem router credential privatePort (responseLBS status500 [(hRetryAfter, "120")] "") id noopMetricsPort $ \rt binding ->
                            traverse (\method -> captureRouted rt binding method (snd listing)) [methodGet, methodHead]
                map (\response -> (statusCode (responseStatus response), lookup hRetryAfter (responseHeaders response))) responses
                    `shouldBe` replicate 2 (503, Just "120")
    for_ [entry | entry@(RubyGems, _, _, _, _) <- absentNameRoutes] $ \(ecosystem, router, credential, _, artifacts) ->
        for_ artifacts $ \(route, path) ->
            it ("rubygems " <> route <> " records a not-found decision and its denial for GET and HEAD when neither origin holds the gem") $ do
                (recording, decisions) <- recordingMetricsPort
                (metrics, denials) <- recordingDenials recording
                void (withAbsentPrivate ecosystem router credential status404 metrics $ \rt binding -> traverse (\method -> captureRouted rt binding method path) [methodGet, methodHead])
                decisions `shouldReturn` [Metric.Absent, Metric.Absent]
                denials `shouldReturn` replicate 2 (Nothing, Metric.ReasonAbsent)
    describe "a public reply Écluse cannot use beside a private 404, through ecosystem routes" $
        invalidPublicReplyRoutes (Just (const notFoundOrigin))
    it "answers the npm packument 502 for GET and HEAD beside a private 404 when the public document names another package" $
        listingOver notFoundOrigin (\_ respond -> respond (responseLBS status200 [(hContentType, "application/json")] (encode misnamedPackument))) id 502 Nothing Unavailable

-- A GET and a HEAD recorded alike: a 404 as an absence, and any other refusal here as unavailable.
recordedAs :: Int -> IO [Metric.Decision] -> IO [(Maybe Text, Metric.ReasonClass)] -> Expectation
recordedAs status decisions denials = do
    decisions `shouldReturn` replicate 2 decision
    denials `shouldReturn` replicate 2 (Nothing, reason)
  where
    (decision, reason)
        | status == 404 = (Metric.Absent, Metric.ReasonAbsent)
        | otherwise = (Metric.Unavailable, Metric.ReasonUnavailable)

-- An origin that answers 404 for every path.
notFoundOrigin :: Application
notFoundOrigin _ respond = respond (responseLBS status404 [] "")

-- Run with this private origin listening and its port, or with none.
withPrivateOrigin :: Maybe Application -> (Maybe Int -> IO a) -> IO a
withPrivateOrigin = \case
    Nothing -> ($ Nothing)
    Just origin -> \use -> testWithApplication (pure origin) (use . Just)

-- Each ecosystem's router, credential, listing route and artifact routes for a request naming leftpad 1.0.0.
absentNameRoutes :: [(Ecosystem, MountRouter, CredentialMapping, (String, [Text]), [(String, [Text])])]
absentNameRoutes =
    [ (Npm, npmRouter, npmCredential, ("packument", ["leftpad"]), [("tarball", ["leftpad", "-", "leftpad-1.0.0.tgz"])])
    , (PyPI, pypiRouter, pypiCredential, ("index", ["simple", "leftpad"]), [("distribution", ["simple", "leftpad", "leftpad-1.0.0.tar.gz"]), ("companion", ["simple", "leftpad", "leftpad-1.0.0.tar.gz.metadata"])])
    , (Cargo, cargoRouter, cargoCredential, ("sparse index", ["le", "ft", "leftpad"]), [("archive", ["crates", "leftpad", "1.0.0", "leftpad-1.0.0.crate"])])
    , (RubyGems, rubyGemsRouter, rubyReadCredential, ("info", ["info", "leftpad"]), [("compact specification", ["quick", "Marshal.4.8", "leftpad-1.0.0.gemspec.rz"]), ("archive", ["gems", "leftpad-1.0.0.gem"])])
    ]

-- A mount of the ecosystem whose private origin answers 404 and whose public origin answers the given status.
withAbsentPrivate :: Ecosystem -> MountRouter -> CredentialMapping -> Status -> MetricsPort -> (ServeRuntime -> MountBinding -> IO a) -> IO a
withAbsentPrivate ecosystem router credential publicStatus metrics action =
    testWithApplication (pure (\_ respond -> respond (responseLBS status404 [] ""))) $ \privatePort ->
        withAbsentPublic ecosystem router credential (Just privatePort) publicStatus metrics action

-- A mount of the ecosystem, with the given private origin or none, whose public origin answers the given status.
withAbsentPublic :: Ecosystem -> MountRouter -> CredentialMapping -> Maybe Int -> Status -> MetricsPort -> (ServeRuntime -> MountBinding -> IO a) -> IO a
withAbsentPublic ecosystem router credential privatePort publicStatus =
    withPublicReply ecosystem router credential privatePort (responseLBS publicStatus [] "") id

-- A mount of the ecosystem, with the given private origin or none and the given change, whose public origin gives one fixed reply.
withPublicReply :: Ecosystem -> MountRouter -> CredentialMapping -> Maybe Int -> Response -> (PackumentDeps -> PackumentDeps) -> MetricsPort -> (ServeRuntime -> MountBinding -> IO a) -> IO a
withPublicReply ecosystem router credential privatePort reply = withPublicOrigin ecosystem router credential privatePort (\_ respond -> respond reply)

-- A mount of the ecosystem, with the given private origin or none and the given change, over this public origin.
withPublicOrigin :: Ecosystem -> MountRouter -> CredentialMapping -> Maybe Int -> Application -> (PackumentDeps -> PackumentDeps) -> MetricsPort -> (ServeRuntime -> MountBinding -> IO a) -> IO a
withPublicOrigin ecosystem router credential privatePort public change metrics action =
    testWithApplication (pure public) $ \publicPort -> withSweeper $ \deadlines -> do
        rt <- testServeRuntime deadlines metrics
        adapter <- requiredAdapter ecosystem
        let origin port = loopbackRegistryUrl ("http://localhost:" <> show port)
            deps = (serveDepsFor adapter (origin <$> privatePort) (origin publicPort) NoMirrorWrite [] (pure fixedNow)){pdMountBaseUrl = "http://proxy.test"}
        action rt (mountUnder credential (change deps)){bindingRouter = router}

-- With no private origin the public one decides alone, on every ecosystem: its 404 settles the name, and
-- a failed read refuses as a private one does, 503 when it was unavailable and 502 for a reply Écluse cannot use.
unconfiguredPrivateSpec :: Spec
unconfiguredPrivateSpec = do
    describe "a name the public origin answers 404 for on a mount with no private origin, through ecosystem routes" $ do
        publicOnlyRoutes status404 404
        it "names only the configured origins in the npm refusal" $ do
            let request rt binding = captureRouted rt binding methodGet ["leftpad"] >>= responseBytes
            publicOnly <- withAbsentPublic Npm npmRouter npmCredential Nothing status404 noopMetricsPort request
            eitherDecode publicOnly `shouldBe` Right (object ["error" .= ("the public upstream does not have the requested package" :: Text)])
            both <- withAbsentPrivate Npm npmRouter npmCredential status404 noopMetricsPort request
            eitherDecode both `shouldBe` Right (object ["error" .= ("neither the private nor the public upstream has the requested package" :: Text)])
    describe "a name the public origin answers 503 for on a mount with no private origin, through ecosystem routes" $ do
        publicOnlyRoutes status503 503
        -- A PyPI refusal body carries only the configured help message.
        for_ [entry | entry@(ecosystem, _, _, _, _) <- absentNameRoutes, ecosystem /= PyPI] $ \(ecosystem, router, credential, (route, path), _) ->
            it (toString (ecosystemName ecosystem) <> " " <> route <> " names the outage in its body") $ do
                body <- withAbsentPublic ecosystem router credential Nothing status503 noopMetricsPort $ \rt binding ->
                    captureRouted rt binding methodGet path >>= responseBytes
                LBS.toStrict body `shouldSatisfy` BS.isInfixOf "a needed upstream was unavailable"
    describe "a public reply Écluse cannot use on a mount with no private origin, through ecosystem routes" $
        invalidPublicReplyRoutes Nothing
  where
    -- Every route answers this status for GET and HEAD, and the listing records an unavailable decision and its denial.
    publicOnlyRoutes :: Status -> Int -> Spec
    publicOnlyRoutes publicStatus expectedStatus =
        for_ absentNameRoutes $ \(ecosystem, router, credential, listing, artifacts) -> do
            let named = toString (ecosystemName ecosystem) <> " "
                captured metrics path =
                    withAbsentPublic ecosystem router credential Nothing publicStatus metrics $ \rt binding ->
                        traverse (\method -> captureRouted rt binding method path) [methodGet, methodHead]
            for_ (listing : artifacts) $ \(route, path) ->
                it (named <> route <> " answers " <> show expectedStatus <> " for GET and HEAD") $ do
                    responses <- captured noopMetricsPort path
                    map (statusCode . responseStatus) responses `shouldBe` [expectedStatus, expectedStatus]
            it (named <> fst listing <> " records the decision and the denial of that answer for GET and HEAD") $ do
                (recording, decisions) <- recordingMetricsPort
                (metrics, denials) <- recordingDenials recording
                void (captured metrics (snd listing))
                recordedAs expectedStatus decisions denials

-- Every listing route answers each public reply Écluse cannot use with 502, an unavailable decision and its
-- denial, and, unless the read budget refused first, a body naming the public upstream.
invalidPublicReplyRoutes :: Maybe (Ecosystem -> Application) -> Spec
invalidPublicReplyRoutes privateOrigin =
    for_ invalidPublicReplies $ \(cause, reply, change, budgeted) ->
        for_ absentNameRoutes $ \(ecosystem, router, credential, (route, path), _) -> do
            let named = toString (ecosystemName ecosystem) <> " " <> route
                withReply metrics action =
                    withPrivateOrigin (($ ecosystem) <$> privateOrigin) $ \privatePort ->
                        withPublicReply ecosystem router credential privatePort reply change metrics action
            it (named <> " answers 502 for GET and HEAD after " <> cause <> ", recording an unavailable decision and its denial") $ do
                (recording, decisions) <- recordingMetricsPort
                (metrics, denials) <- recordingDenials recording
                responses <- withReply metrics $ \rt binding -> traverse (\method -> captureRouted rt binding method path) [methodGet, methodHead]
                map (statusCode . responseStatus) responses `shouldBe` [502, 502]
                decisions `shouldReturn` [Unavailable, Unavailable]
                denials `shouldReturn` replicate 2 (Nothing, Metric.ReasonUnavailable)
            -- A PyPI refusal body carries only the configured help message.
            when (ecosystem `notElem` budgeted && ecosystem /= PyPI) $
                it (named <> " names the public upstream in its body after " <> cause) $ do
                    body <- withReply noopMetricsPort $ \rt binding -> captureRouted rt binding methodGet path >>= responseBytes
                    LBS.toStrict body `shouldSatisfy` BS.isInfixOf "the public upstream returned an invalid or unusable reply"

-- Public replies Écluse cannot use, with the mount change that makes each one, and the ecosystems whose read
-- budget refuses it first in its own words: RubyGems /info, budgeted at one document bound beside an empty private one.
invalidPublicReplies :: [(String, Response, PackumentDeps -> PackumentDeps, [Ecosystem])]
invalidPublicReplies =
    [ ("an unfollowed redirect", responseLBS status302 [(hLocation, "http://elsewhere.test/leftpad")] "", id, [])
    , ("an unexpected status", responseLBS status400 [] "", id, [])
    , ("an undecodable document", responseLBS status200 [] "\255 not a registry document", id, [])
    , ("a success without a body", responseLBS status200 [] "", id, [])
    , ("a document past its bound", responseLBS status200 [] (LBS.replicate 256 0x20), \deps -> deps{pdLimits = defaultLimits{maxMetadataBytes = 128}}, [RubyGems])
    , ("an access refusal with HTTP 401", responseLBS status401 [] "", id, [])
    , ("an access refusal with HTTP 403", responseLBS status403 [] "", id, [])
    ]

-- A private document that admits nothing leaves the listing to the public origin. Its failed read never
-- reached the gate, so it refuses the listing as an outage, and a public document the gate refuses in full answers 404.
privateAdmitsNothingSpec :: Spec
privateAdmitsNothingSpec = do
    describe "an npm packument whose private document admits nothing" $
        for_ [("every version below the trusted floor", belowFloorApp), ("no version", emptyDocument Npm)] $ \(label, privateApp) -> do
            for_ [("is unavailable", status503, 503), ("answers HTTP 400", status400, 502), ("answers HTTP 401", status401, 502), ("answers HTTP 403", status403, 502)] $ \(failure, publicStatus, expected) ->
                it ("answers " <> show expected <> " for GET and HEAD when the private document has " <> label <> " and the public origin " <> failure) $
                    listingOver privateApp (\_ respond -> respond (responseLBS publicStatus [] "")) id expected Nothing Unavailable
            it ("answers 404 for GET and HEAD when the private document has " <> label <> " and the gate refuses every public version") $ do
                denyAll <- prepare inertRuleDeps []
                listingOver privateApp upstreamApp (\deps -> deps{pdRules = denyAll}) 404 Nothing Deny
    describe "a public reply Écluse cannot use beside a private document that admits nothing, through ecosystem routes" $
        invalidPublicReplyRoutes (Just emptyDocument)

-- Each ecosystem's leftpad document that names no version.
emptyDocument :: Ecosystem -> Application
emptyDocument = leftpadDocument $ \case
    Npm -> encode (object ["name" .= ("leftpad" :: Text), "dist-tags" .= object [], "versions" .= object []])
    PyPI -> encode (simpleIndex "leftpad" [])
    Cargo -> "\n"
    RubyGems -> "---\n"

-- Each ecosystem's leftpad document whose only version row is malformed, so the read drops it.
malformedDocument :: Ecosystem -> Application
malformedDocument = leftpadDocument $ \case
    Npm -> encode (packumentValue "leftpad" "1.0.0" [("1.0.0", object ["name" .= ("leftpad" :: Text), "version" .= ("1.0.0" :: Text)])] [] [])
    PyPI -> encode (simpleIndex "leftpad" [object ["filename" .= ("leftpad-1.0.0.tar.gz" :: Text)]])
    Cargo -> "{\"name\":\"leftpad\",\"vers\":\"1.0.0\",\"deps\":[],\"cksum\":\"\",\"features\":{},\"yanked\":false}\n"
    RubyGems -> "---\n1.0.0 |checksum:invalid\n"

-- Each ecosystem's leftpad document of one valid version, which a mount with no allow rule denies.
deniedDocument :: Ecosystem -> Application
deniedDocument = \case
    Npm -> upstreamApp
    PyPI -> document PyPI (encode (simpleIndex "leftpad" [simpleFile "leftpad-1.0.0.tar.gz"]))
    Cargo -> document Cargo ("{\"name\":\"leftpad\",\"vers\":\"1.0.0\",\"deps\":[],\"cksum\":\"" <> validDigest <> "\",\"features\":{},\"yanked\":false}\n")
    RubyGems -> document RubyGems deniedGemInfo
  where
    document ecosystem body = leftpadDocument (const body) ecosystem

deniedGemInfo :: LByteString
deniedGemInfo = "---\n1.0.0 |checksum:" <> validDigest <> "\n"

validDigest :: LByteString
validDigest = LBS.replicate 64 0x61

-- Each ecosystem's leftpad document with this body, Cargo's discovery, and 404 for any other path.
leftpadDocument :: (Ecosystem -> LByteString) -> Ecosystem -> Application
leftpadDocument body ecosystem request respond
    | rawPathInfo request == path = respond (responseLBS status200 [(hContentType, contentType)] (body ecosystem))
    | ecosystem == Cargo && rawPathInfo request == "/config.json" =
        respond (responseLBS status200 [(hContentType, "application/json")] (LBS.fromStrict (Cargo.cargoViewDiscovery (selfBaseUrl request) Nothing False)))
    | otherwise = respond (responseLBS status404 [] "")
  where
    (path, contentType) = case ecosystem of
        Npm -> ("/leftpad", "application/json")
        PyPI -> ("/simple/leftpad/", "application/vnd.pypi.simple.v1+json")
        Cargo -> ("/le/ft/leftpad", "text/plain")
        RubyGems -> ("/info/leftpad", "text/plain")

-- A listing whose every upstream version row is malformed answers 502 wherever the rows sit, and versions the gate
-- denies beside malformed rows keep the policy 404. A read logs the dropped entries, and a refused request names its cause.
malformedListingSpec :: Spec
malformedListingSpec = do
    describe "a listing whose every upstream version row is malformed" $ do
        placedListingAnswers placements 502 [Npm, Cargo, RubyGems] "was malformed or unusable"
        it "keeps the npm packument 404 when the gate denies the valid version beside a malformed one" $ do
            denyAll <- prepare inertRuleDeps []
            listingOver notFoundOrigin (publicAppOver ["1.0.0", "2.0.0"] "1.0.0" withoutDistAt2) (\deps -> deps{pdRules = denyAll}) 404 Nothing Deny
        it "keeps the npm packument 404 when every private entry is malformed and the gate denies every public version" $ do
            denyAll <- prepare inertRuleDeps []
            listingOver (malformedDocument Npm) upstreamApp (\deps -> deps{pdRules = denyAll}) 404 Nothing Deny
        it "logs the dropped npm entries once for the shared read and the refusal for each request, including one that joined it" $ do
            completed <- timeout 5_000_000 $ withSweeper $ \deadlines -> do
                started <- newEmptyMVar
                release <- newEmptyMVar
                joined <- newEmptyMVar
                let metrics = noopMetricsPort{mpCacheRequest = \outcome -> when (outcome == Metric.Collapsed) (putMVar joined ())}
                    upstream req respond = putMVar started () >> takeMVar release >> malformedDocument Npm req respond
                rt <- testServeRuntime deadlines metrics
                testWithApplication (pure upstream) $ \publicPort -> do
                    deps <- depsFor publicPort
                    let serve logEnv = captureServeWithLog logEnv npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
                    ((responses, ()), logged) <-
                        captureJsonLog $ \logEnv ->
                            concurrently (mapConcurrently (const (serve logEnv)) [1, 2 :: Int]) (takeMVar started >> takeMVar joined >> putMVar release ())
                    map (statusCode . responseStatus) responses `shouldBe` [502, 502]
                    droppedLines logged `shouldBe` [versionlessLine]
                    refusalLines logged `shouldBe` replicate 2 "refused the request: the public upstream's packument kept no version after dropping 1 malformed entry"
            completed `shouldBe` Just ()
    -- The second request finds the public document retained, but a private read is never cached.
    describe "a packument whose every version entry is malformed beside served versions from the other upstream" $
        for_ [("private", malformedDocument Npm, upstreamApp, 2), ("public", upstreamApp, malformedDocument Npm, 1)] $ \(side, privateApp, publicApp, readCount) ->
            it ("logs the " <> side <> " document's dropped entries once for each read, naming no refusal") $
                withSweeper $ \deadlines -> do
                    cache <- newRetainingMetadataCache
                    rt <- (\runtime -> runtime{srMetadataCache = cache}) <$> testServeRuntime deadlines noopMetricsPort
                    testWithApplication (pure publicApp) $ \publicPort -> testWithApplication (pure privateApp) $ \privatePort -> do
                        base <- depsFor publicPort
                        let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base
                            serve logEnv = captureServeWithLog logEnv npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
                        (responses, logged) <- captureJsonLog $ \logEnv -> replicateM 2 (serve logEnv)
                        map (statusCode . responseStatus) responses `shouldBe` [200, 200]
                        droppedLines logged `shouldBe` replicate readCount versionlessLine
                        refusalLines logged `shouldBe` []
  where
    placements =
        [ ("the rows public and no private origin", Nothing, malformedDocument)
        , ("the rows public beside a private 404", Just (const notFoundOrigin), malformedDocument)
        , ("the rows private beside a public 404", Just malformedDocument, const notFoundOrigin)
        ]
    withoutDistAt2 entry = if vsVersion entry == "2.0.0" then entry{vsExtraPairs = ["dist" .= Null]} else entry
    droppedLines logged = [message | line <- lines logged, "droppedByKind" `T.isInfixOf` line, Just message <- [lineMessage line]]
    refusalLines logged = [message | Just message <- map lineMessage (lines logged), "refused the request" `T.isPrefixOf` message]
    versionlessLine = "dropped 1 malformed entry from an upstream packument (none of its versions remain)"

-- A listing whose upstream documents name the package but list no version answers 404, as an unheld name does.
-- A Cargo index 404 has no body. A public outage beside an empty private document keeps its cause (privateAdmitsNothingSpec).
emptyListingSpec :: Spec
emptyListingSpec =
    describe "a listing whose upstream documents list no version" $
        placedListingAnswers
            [ ("an empty public document and no private origin", Nothing, emptyDocument)
            , ("an empty public document beside a private 404", Just (const notFoundOrigin), emptyDocument)
            , ("an empty private document beside a public 404", Just emptyDocument, const notFoundOrigin)
            , ("empty private and public documents", Just emptyDocument, emptyDocument)
            ]
            404
            [Npm, RubyGems]
            "no upstream lists a version"

-- Each listing route over each placement of documents answers GET and HEAD with this status, recording an
-- unavailable decision and its denial, and on these ecosystems a body naming this cause. A PyPI body carries only the help message.
placedListingAnswers :: [(String, Maybe (Ecosystem -> Application), Ecosystem -> Application)] -> Int -> [Ecosystem] -> ByteString -> Spec
placedListingAnswers placements expected named cause =
    for_ absentNameRoutes $ \(ecosystem, router, credential, (route, path), _) ->
        for_ placements $ \(label, private, public) -> do
            let routed = toString (ecosystemName ecosystem) <> " " <> route
                withDocuments metrics action =
                    withPrivateOrigin (($ ecosystem) <$> private) $ \privatePort ->
                        withPublicOrigin ecosystem router credential privatePort (public ecosystem) id metrics action
            it (routed <> " answers " <> show expected <> " for GET and HEAD with " <> label <> ", recording the decision and the denial of that answer") $ do
                (recording, decisions) <- recordingMetricsPort
                (metrics, denials) <- recordingDenials recording
                responses <- withDocuments metrics $ \rt binding -> traverse (\method -> captureRouted rt binding method path) [methodGet, methodHead]
                map (statusCode . responseStatus) responses `shouldBe` [expected, expected]
                recordedAs expected decisions denials
            when (ecosystem `elem` named) $
                it (routed <> " names its cause in its body with " <> label) $ do
                    body <- withDocuments noopMetricsPort $ \rt binding -> captureRouted rt binding methodGet path >>= responseBytes
                    LBS.toStrict body `shouldSatisfy` BS.isInfixOf cause

-- A public listing the gate denies in full answers 404 beside a private 404 or with no private origin. The artifact keeps its 403.
deniedListingSpec :: Spec
deniedListingSpec = describe "a public listing the gate denies in full" $
    for_ [("a private 404", Just status404), ("no private origin", Nothing)] $ \(label, private) -> do
        let withDenied action = withSweeper $ \deadlines -> testWithApplication (pure upstreamApp) $ \publicPort ->
                testWithApplication (pure (\_ respond -> respond (responseLBS (fromMaybe status404 private) [] ""))) $ \privatePort -> do
                    (recording, decisions) <- recordingMetricsPort
                    (metrics, denials) <- recordingDenials recording
                    rt <- testServeRuntime deadlines metrics
                    prepared <- prepare inertRuleDeps []
                    base <- depsFor publicPort
                    let deps = (withPrivateBaseUrl (loopbackRegistryUrl ("http://localhost:" <> show privatePort) <$ private) base){pdRules = prepared}
                    action rt (mountWith deps) decisions denials
        it ("answers the npm packument 404 for GET and HEAD with " <> label <> ", naming the deciding rule and recording a denial") $
            withDenied $ \rt binding decisions denials -> do
                got <- captureRouted rt binding methodGet ["leftpad"]
                headed <- captureRouted rt binding methodHead ["leftpad"]
                map (statusCode . responseStatus) [got, headed] `shouldBe` [404, 404]
                body <- responseBytes got
                eitherDecode body `shouldBe` Right (object ["error" .= ("BlockedByDefault: no allow rule matched (rejection entries: 1)" :: Text)])
                decisions `shouldReturn` [Deny, Deny]
                denials `shouldReturn` replicate 2 (Just "BlockedByDefault", Metric.ReasonPolicy)
        it ("keeps the npm tarball 403 for GET and HEAD with " <> label) $
            withDenied $ \rt binding _ _ -> do
                responses <- traverse (\method -> captureRouted rt binding method ["leftpad", "-", "leftpad-1.0.0.tgz"]) [methodGet, methodHead]
                map (statusCode . responseStatus) responses `shouldBe` [403, 403]

-- An integrity refusal that empties a listing writes the denied line a policy denial writes, naming its
-- version and its own reason class: a digest too weak for the floor is not a missing one.
integrityDenialLogSpec :: Spec
integrityDenialLogSpec = describe "the denied lines of an npm listing an integrity floor empties"
    $ for_
        [ ("the public version below the public floor, with no private origin", Nothing, belowFloorApp, "ReasonBelowIntegrityFloor")
        , ("the private version below the trusted floor, beside a public 404", Just belowFloorApp, \_ respond -> respond (responseLBS status404 [] ""), "ReasonBelowIntegrityFloor")
        , ("the public version with no digest, with no private origin", Nothing, publicAppOver ["1.0.0"] "1.0.0" (\v -> v{vsIntegrity = Nothing, vsShasum = Nothing}), "ReasonMissingIntegrity")
        ]
    $ \(label, private, public, reasonClass) ->
        it ("names " <> label) $ withSweeper $ \deadlines -> do
            rt <- testServeRuntime deadlines noopMetricsPort
            testWithApplication (pure public) $ \publicPort ->
                testWithApplication (pure (fromMaybe public private)) $ \privatePort -> do
                    base <- depsFor publicPort
                    let deps = withPrivateBaseUrl (loopbackRegistryUrl ("http://localhost:" <> show privatePort) <$ private) base
                    (response, logged) <- captureJsonLog $ \logEnv ->
                        captureServeWithLog logEnv npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
                    statusCode (responseStatus response) `shouldBe` 404
                    [(lineField ["data", "version"] line, lineField ["data", "reason_class"] line) | line <- lines logged, lineMessage line == Just "denied"]
                        `shouldBe` [(Just "1.0.0", Just reasonClass)]

-- A PyPI refusal reaches the client as a bare status, so by default this line is the only record of its rule.
refusedListingLogSpec :: Spec
refusedListingLogSpec = describe "the default-level line for a listing policy refused in full" $ do
    for_ absentNameRoutes $ \(ecosystem, router, credential, (route, path), _) ->
        it ("names the deciding rule once per request on the " <> toString (ecosystemName ecosystem) <> " " <> route) $
            refusalOver ecosystem router credential (deniedDocument ecosystem) path
                `shouldReturn` (404, [(Just "Info", Just "leftpad", "refused the request: no version was admitted. BlockedByDefault: no allow rule matched (rejection entries: 1)")])
    for_
        [ ("a listing that still serves a version", publicAppOver ["1.0.0", "2.0.0"] "1.0.0" (\v -> v{vsHasInstallScript = vsVersion v == "2.0.0"}), 200)
        , ("a public outage", \_ respond -> respond (responseLBS status503 [] ""), 503)
        , ("a name no registry holds", notFoundOrigin, 404)
        ]
        $ \(label, public, expected) ->
            it ("stays silent for " <> label) $ do
                partial <- prepare inertRuleDeps (atDefaultPrecedence Rules.DenyInstallTimeExecution : allowPolicy)
                refusalWith (\deps -> deps{pdRules = partial}) Npm npmRouter npmCredential public ["leftpad"] `shouldReturn` (expected, [])
    -- The malformed row sends the coordinate lookup down the listing's own refusal path.
    it "stays silent for a gem archive, which is no listing" $
        refusalOver RubyGems rubyGemsRouter rubyReadCredential (leftpadDocument (const (deniedGemInfo <> "2.0.0 |checksum:invalid\n")) RubyGems) ["gems", "leftpad-1.0.0.gem"]
            `shouldReturn` (403, [])
  where
    refusalOver = refusalWith id
    refusalWith change ecosystem router credential public path = do
        (response, logged) <- captureJsonLog $ \logEnv ->
            withPublicOrigin ecosystem router credential Nothing public change noopMetricsPort $ \rt binding ->
                case bindingRouter binding methodGet [] path of
                    RouteAction contract (RunPipeline _ action) -> captureServeWithLog logEnv contract rt binding (action defaultRequest)
                    _ -> fail "the listing route ran no pipeline"
        pure
            ( statusCode (responseStatus response)
            , [(lineField ["sev"] line, lineField ["data", "package"] line, message) | line <- lines logged, Just message <- [lineMessage line], "refused the request" `T.isPrefixOf` message]
            )

-- An origin serving leftpad 1.0.0 with only a SHA-1 digest, below the public and the default trusted floor.
belowFloorApp :: Application
belowFloorApp = publicAppOver ["1.0.0"] "1.0.0" (\v -> v{vsIntegrity = Nothing, vsShasum = Just (hexSha1Of artifactBytes)})
