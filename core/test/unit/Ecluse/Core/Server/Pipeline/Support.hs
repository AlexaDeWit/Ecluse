-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Mounts, upstream applications and packument fixtures shared by the pipeline specs.
module Ecluse.Core.Server.Pipeline.Support (
    publicAppOver,
    captureRouted,
    listingOver,
    misnamedPackument,
    mountWith,
    mountUnder,
    depsFor,
    allowPolicy,
    fixedNow,
    upstreamApp,
    artifactBytes,
    privatePackumentOver,
    sha512Integrity,
    pypiBinding,
    requestWith,
    pypiPublicApp,
    pypiPublicAppWith,
    fetchPypiArtifact,
    fetchPypiPath,
    fetchPypiPathLogging,
    misnamedPypiApp,
) where

import Data.Aeson (KeyValue ((.=)), Value (Bool, String), encode, object)
import Data.Aeson.Key qualified as Key
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (lookup)
import Data.Time (UTCTime (UTCTime), fromGregorian, nominalDay)
import Katip (LogEnv)
import Network.HTTP.Types (Method, Status (statusCode), hContentType, status200, status404)
import Network.HTTP.Types.Header (RequestHeaders, hContentRange, hHost)
import Network.Wai (Application, Request (rawPathInfo, requestHeaders, requestMethod), defaultRequest, responseHeaders, responseLBS, responseStatus)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Internal (Response)
import Network.Wai.Test (SResponse (..), runSession)
import Network.Wai.Test qualified as WaiTest
import Test.Hspec
import UnliftIO.Exception (throwIO)

import Ecluse.Core.Registry.Npm.Credential (npmCredential)
import Ecluse.Core.Registry.Npm.Route (npmRouter)
import Ecluse.Core.Registry.Npm.Route.Internal (npmPackumentContract, npmPackumentReplies)
import Ecluse.Core.Registry.PyPI.Credential (pypiCredential)
import Ecluse.Core.Registry.PyPI.Route (pypiRouter)
import Ecluse.Core.Registry.Request (CredentialMapping)
import Ecluse.Core.Rules (prepare)
import Ecluse.Core.Rules.Types (PrecededRule, Rule (AllowIfOlderThan))
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Context (MountBinding (..), PackumentDeps (pdEgressUrl, pdMountBaseUrl), RequestCtx (RequestCtx), ResponseAction (RunPipeline), RouteAction (RouteAction), ServeRuntime, runHandler)
import Ecluse.Core.Server.Contract (responseToWai)
import Ecluse.Core.Server.Pipeline (headPackument, servePackument)
import Ecluse.Core.Server.Pipeline.Shared (hRetryAfter)
import Ecluse.Core.Server.Upstream (MirrorServePlan (MirrorOnAdmit))
import Ecluse.Core.Telemetry.Metrics (Decision)
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Log (newTestLogEnv)
import Ecluse.Test.Package (leftpadName, sriSha512Of)
import Ecluse.Test.Port (recordingMetricsPort)
import Ecluse.Test.Registry.Npm (VersionSpec (..), packumentValue, versionSpec, versionValue)
import Ecluse.Test.Registry.PyPI (simpleFile, simpleIndex, withFileKeys)
import Ecluse.Test.Rules (atDefaultPrecedence, inertRuleDeps)
import Ecluse.Test.Server.Handler (MissingFixtureResponse (MissingFixtureResponse), captureServe, testServeRuntime)
import Ecluse.Test.Server.Mount (npmServeDeps, withPrivateBaseUrl)
import Ecluse.Test.Wai (selfBaseUrl)

publicAppOver :: [Text] -> Text -> (VersionSpec -> VersionSpec) -> Application
publicAppOver versions latest change req respond =
    respond (responseLBS status200 [(hContentType, "application/json")] (encode document))
  where
    host = maybe "localhost" snd (find ((== hHost) . fst) (requestHeaders req))
    entry ver = versionValue (change ((versionSpec "leftpad" ver ("http://" <> decodeUtf8 host <> "/leftpad/-/leftpad-" <> ver <> ".tgz")){vsIntegrity = Just (sha512Integrity artifactBytes)}))
    document = packumentValue "leftpad" latest [(ver, entry ver) | ver <- versions] [Key.fromText ver .= oldPublishTime | ver <- versions] []

-- A request through the binding's own router, carrying the method so a HEAD takes the bodiless contract.
captureRouted :: ServeRuntime -> MountBinding -> Method -> [Text] -> IO Response
captureRouted rt binding method path =
    case bindingRouter binding method [] path of
        RouteAction contract (RunPipeline _ action) -> captureServe contract rt binding (action defaultRequest{requestMethod = method})
        _ -> throwIO MissingFixtureResponse

-- The leftpad listing over these origins and this mount change for GET and HEAD, with each answer's status, Retry-After and serve decision.
listingOver :: Application -> Application -> (PackumentDeps -> PackumentDeps) -> Int -> Maybe ByteString -> Decision -> Expectation
listingOver private public change expectedStatus expectedRetry expectedDecision = withSweeper $ \deadlines -> do
    (metricsPort, decisions) <- recordingMetricsPort
    rt <- testServeRuntime deadlines metricsPort
    testWithApplication (pure public) $ \publicPort ->
        testWithApplication (pure private) $ \privatePort -> do
            base <- depsFor publicPort
            let deps = change (withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base)
            for_ [servePackument, headPackument] $ \serve -> do
                response <- captureServe npmPackumentContract rt (mountWith deps) (serve npmPackumentReplies leftpadName defaultRequest)
                statusCode (responseStatus response) `shouldBe` expectedStatus
                lookup hRetryAfter (responseHeaders response) `shouldBe` expectedRetry
            decisions `shouldReturn` [expectedDecision, expectedDecision]

-- A well-formed packument that names another package.
misnamedPackument :: Value
misnamedPackument =
    packumentValue
        "other"
        "1.0.0"
        [("1.0.0", versionValue (versionSpec "other" "1.0.0" "http://localhost/other/-/other-1.0.0.tgz"){vsIntegrity = Just (sha512Integrity artifactBytes)})]
        ["1.0.0" .= oldPublishTime]
        []

mountWith :: PackumentDeps -> MountBinding
mountWith = mountUnder npmCredential

mountUnder :: CredentialMapping -> PackumentDeps -> MountBinding
mountUnder mapping deps =
    MountBinding
        { bindingPrefix = "npm" :| []
        , bindingRouter = npmRouter
        , bindingCredential = mapping
        , bindingPackumentDeps = deps
        , bindingPublishDeps = Nothing
        }

-- A public-only mount. A case that reads a private origin configures one.
depsFor :: Int -> IO PackumentDeps
depsFor publicPort = do
    prepared <- prepare inertRuleDeps allowPolicy
    pure
        ( npmServeDeps
            Nothing
            (loopbackRegistryUrl ("http://localhost:" <> show publicPort))
            (MirrorOnAdmit (loopbackRegistryUrl "http://mirror.test"))
            prepared
            (pure fixedNow)
        )
            { pdMountBaseUrl = "http://proxy.test"
            , pdEgressUrl = Right . loopbackRegistryUrl
            }

allowPolicy :: [PrecededRule]
allowPolicy = [atDefaultPrecedence (AllowIfOlderThan (7 * nominalDay))]

fixedNow :: UTCTime
fixedNow = UTCTime (fromGregorian 2020 1 1) 0

upstreamApp :: Application
upstreamApp req respond =
    case rawPathInfo req of
        "/leftpad" ->
            respond (responseLBS status200 [(hContentType, "application/json")] (encode (packumentFor host)))
        "/leftpad/-/leftpad-1.0.0.tgz" ->
            respond (responseLBS status200 [(hContentType, "application/octet-stream")] (LBS.fromStrict artifactBytes))
        _ -> respond (responseLBS status404 [] "")
  where
    host = maybe "localhost" snd (find ((== hHost) . fst) (requestHeaders req))

artifactBytes :: ByteString
artifactBytes = "leftpad artifact bytes"

packumentWithIntegrity :: ByteString -> Text -> Value
packumentWithIntegrity host integrity = privatePackumentOver host integrity ["1.0.0"] "1.0.0"

privatePackumentOver :: ByteString -> Text -> [Text] -> Text -> Value
privatePackumentOver host integrity versions latest =
    packumentValue
        "leftpad"
        latest
        [(ver, entry ver) | ver <- versions]
        [Key.fromText ver .= oldPublishTime | ver <- versions]
        []
  where
    entry ver =
        versionValue
            ( (versionSpec "leftpad" ver ("http://" <> decodeUtf8 host <> "/leftpad/-/leftpad-" <> ver <> ".tgz"))
                { vsIntegrity = Just integrity
                , vsExtraPairs = ["dependencies" .= object ["private-marker" .= ("^1.0.0" :: Text)], "_retained" .= ("private field" :: Text)]
                }
            )

oldPublishTime :: Text
oldPublishTime = "2019-01-01T00:00:00.000Z"

packumentFor :: ByteString -> Value
packumentFor host = packumentWithIntegrity host (sha512Integrity artifactBytes)

sha512Integrity :: ByteString -> Text
sha512Integrity = sriSha512Of

pypiBinding :: PackumentDeps -> MountBinding
pypiBinding deps = (mountUnder pypiCredential deps){bindingPrefix = "pypi" :| [], bindingRouter = pypiRouter}

requestWith :: RequestHeaders -> Request
requestWith headers = defaultRequest{requestHeaders = headers}

-- A public PyPI origin whose one distribution answers with the given status. A 206 carries a partial body.
pypiPublicApp :: Status -> Application
pypiPublicApp = pypiPublicAppWith False

pypiPublicAppWith :: Bool -> Status -> Application
pypiPublicAppWith companion artifactStatus req respond
    | rawPathInfo req == "/simple/requests/" = respond (responseLBS status200 [(hContentType, "application/vnd.pypi.simple.v1+json")] (encode index))
    | companion && rawPathInfo req == "/files/requests-1.0.0.tar.gz.metadata" = respond (responseLBS artifactStatus [(hRetryAfter, "60")] "metadata")
    | rawPathInfo req == "/files/requests-1.0.0.tar.gz" = respond (responseLBS artifactStatus ((hContentType, "application/octet-stream") : range) (LBS.fromStrict body))
    | otherwise = respond (responseLBS status404 [] "")
  where
    index = simpleIndex "requests" [withFileKeys ([("url", String (selfBaseUrl req <> "/files/requests-1.0.0.tar.gz"))] <> [("core-metadata", Bool True) | companion]) (simpleFile "requests-1.0.0.tar.gz")]
    partial = statusCode artifactStatus == 206
    body = if partial then BS.take 7 artifactBytes else artifactBytes
    range = [(hContentRange, "bytes 0-6/22") | partial]

-- A PyPI distribution request through the mount's router, so a HEAD takes the bodiless contract.
fetchPypiArtifact :: ServeRuntime -> PackumentDeps -> Method -> RequestHeaders -> IO SResponse
fetchPypiArtifact rt deps method = fetchPypiPath rt deps method "requests-1.0.0.tar.gz"

fetchPypiPath :: ServeRuntime -> PackumentDeps -> Method -> Text -> RequestHeaders -> IO SResponse
fetchPypiPath rt deps method file headers = newTestLogEnv >>= \logEnv -> fetchPypiPathLogging logEnv rt deps method file headers

fetchPypiPathLogging :: LogEnv -> ServeRuntime -> PackumentDeps -> Method -> Text -> RequestHeaders -> IO SResponse
fetchPypiPathLogging logEnv rt deps method file headers =
    case pypiRouter method headers ["simple", "requests", file] of
        RouteAction contract (RunPipeline _ action) ->
            runSession (WaiTest.request defaultRequest{requestMethod = method, requestHeaders = headers}) $ \req respond ->
                runHandler logEnv mempty (RequestCtx rt (pypiBinding deps)) (action req (respond . responseToWai contract))
        _ -> throwIO MissingFixtureResponse

-- A PyPI index whose document names another project.
misnamedPypiApp :: Application
misnamedPypiApp req respond =
    respond (responseLBS status200 [(hContentType, "application/vnd.pypi.simple.v1+json")] (encode (simpleIndex "other-project" [withFileKeys [("url", String (selfBaseUrl req <> "/files/requests-1.0.0.tar.gz"))] (simpleFile "requests-1.0.0.tar.gz")])))
