-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Relay classification and private refusal preserve response commitment.
module Ecluse.Core.Server.Pipeline.Tarball.RelaySpec (spec) where

import Data.Text qualified as T
import Ecluse.Core.Server.Stream (RelayResponder (..), UpstreamResult (..))
import Network.HTTP.Client (parseRequest)
import Network.HTTP.Types (hContentLength, hContentType, status200, status304, status401, status403, status404, status429, status500, status503)
import Test.Hspec

import Ecluse.Core.Fault (RetryAfter (RetryAfter), TransportCause (TransportTimeout, TransportUnreachable), transportFault)
import Ecluse.Core.Server.Pipeline.Tarball.Relay (RelayVerdict (RelayedArtifact, RelayedNonSuccess, RelayedOddShape), acceptPrivateArtifact, observeRelayAnomaly, observeRelayFailure, privateArtifactResponder, relayUnjudged, relayVerdict)
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpUpstreamFetchError))
import Ecluse.Test.Log (lineField, lineMessage, moduleOfLineWhere, runJsonLog)
import Ecluse.Test.Package (npmVersion, thingName)
import Ecluse.Test.Port (noopMetricsPort)

spec :: Spec
spec = do
    privateResponderSpec
    publicVerdictSpec
    anomalyLogSpec
    failureLogSpec
    forwardedHeadersSpec

privateResponderSpec :: Spec
privateResponderSpec = describe "private artifact relay" $ do
    it "accepts only artifacts, validators, and access refusals" $
        map acceptPrivateArtifact [status200, status304, status401, status403, status404, status503]
            `shouldBe` [True, True, True, True, False, False]

    for_ [status401, status403] $ \status ->
        it ("replaces " <> show status <> " without touching upstream responders or body") $ do
            let upstream :: RelayResponder Text
                upstream = RelayResponder (\_ _ _ -> fail "stream responder called") (\_ _ -> fail "empty responder called")
                responder = privateArtifactResponder (pure . Left) Right upstream
            relayStreamResponse responder status [] (\_ _ -> fail "body read") `shouldReturn` Left status
            relayEmptyResponse responder status [] `shouldReturn` Left status

    it "retains admitted status and validators for stream and empty responses" $ do
        let headers = [("ETag", "version-one")]
            upstream = RelayResponder (\status hs _ -> pure (status, hs)) (curry pure)
            responder = privateArtifactResponder (\_ -> fail "refusal called") id upstream
        relayStreamResponse responder status200 headers (\_ _ -> pure ()) `shouldReturn` (status200, headers)
        relayEmptyResponse responder status304 headers `shouldReturn` (status304, headers)

publicVerdictSpec :: Spec
publicVerdictSpec = describe "relayVerdict (the public relay judged from status and headers alone)" $ do
    it "a success with a binary content type is the artifact" $
        relayVerdict status200 [(hContentType, "application/octet-stream")] `shouldBe` RelayedArtifact

    it "a success with no content type is taken as the artifact (a tripwire, not a validator)" $
        relayVerdict status200 [] `shouldBe` RelayedArtifact

    it "a 304 is a clean pass-through (the relayed validators matched)" $
        relayVerdict status304 [(hContentType, "text/html")] `shouldBe` RelayedArtifact

    it "a success with a textual content type is the odd shape, its reason carrying the type" $ do
        case relayVerdict status200 [(hContentType, "text/html; charset=utf-8")] of
            RelayedOddShape reason -> reason `shouldSatisfy` T.isInfixOf "text/html"
            other -> expectationFailure ("expected the odd shape, got " <> show other)
        case relayVerdict status200 [(hContentType, "application/json")] of
            RelayedOddShape _ -> pass
            other -> expectationFailure ("expected the odd shape, got " <> show other)

    it "a non-success is the relayed non-success carrying its status" $ do
        relayVerdict status404 [] `shouldBe` RelayedNonSuccess status404
        relayVerdict status503 [(hContentType, "application/octet-stream")] `shouldBe` RelayedNonSuccess status503

    it "the declared length never enters the judgement (npm's declared size is the unpacked tree, not the transfer)" $
        relayVerdict status200 [(hContentLength, "12345"), (hContentType, "application/octet-stream")] `shouldBe` RelayedArtifact

anomalyLogSpec :: Spec
anomalyLogSpec = describe "observeRelayAnomaly" $
    it "logs each anomaly under the pipeline's module filter key" $ do
        logged <- runJsonLog $ for_ [RelayedNonSuccess status503, RelayedOddShape "text/html"] (observeRelayAnomaly noopMetricsPort thingName (npmVersion "1.0.0"))
        moduleOfLineWhere ["msg"] "the public upstream answered a non-success: HTTP 503" logged `shouldBe` Just "Ecluse.Server.Pipeline"
        moduleOfLineWhere ["msg"] "the public upstream answered a success that does not look like the admitted artifact: text/html" logged
            `shouldBe` Just "Ecluse.Server.Pipeline"

failureLogSpec :: Spec
failureLogSpec = describe "observeRelayFailure" $ do
    for_
        [ ("a refused read", UpstreamRejected status500 Nothing, Metric.UpstreamStatus, "the upstream refused a file read, so the download failed")
        , ("a read that timed out", UpstreamTransportFailure (transportFault TransportTimeout "no answer in time"), Metric.Timeout, "a file read could not reach the upstream, so the download failed")
        ]
        $ \(label, result, cause, message) ->
            it ("counts " <> label <> " and warns with the host it went to") $ do
                (counted, logged) <- observing result
                counted `shouldBe` [(Metric.Private, cause)]
                moduleOfLineWhere ["msg"] message logged `shouldBe` Just "Ecluse.Server.Pipeline"
                lineMessage logged `shouldBe` Just message
                lineField ["data", "upstream"] logged `shouldBe` Just "registry.example:8443"

    for_
        [ ("status", UpstreamStoreRejected status500 Nothing, Metric.UpstreamStatus)
        , ("outage", UpstreamStoreUnreachable (transportFault TransportUnreachable "refused"), Metric.Connection)
        ]
        $ \(label, result, cause) ->
            it ("counts a file store's " <> label <> " without a second line, since the store's own report names it") $
                observing result `shouldReturn` ([(Metric.Private, cause)], "")

    it "counts a public 429 without a second line, since the cooldown it starts is logged" $
        observingFrom Metric.Public (UpstreamRejected status429 Nothing) `shouldReturn` ([(Metric.Public, Metric.UpstreamStatus)], "")

    for_ [("an absent file", UpstreamRejected status404 Nothing), ("a cooling host", UpstreamCooling (RetryAfter 5)), ("a relayed answer", UpstreamRelayed ())] $ \(label, result) ->
        it ("says nothing of " <> label) $
            observing result `shouldReturn` ([], "")
  where
    observing :: UpstreamResult () -> IO ([(Metric.Upstream, Metric.Cause)], Text)
    observing = observingFrom Metric.Private

    observingFrom :: Metric.Upstream -> UpstreamResult () -> IO ([(Metric.Upstream, Metric.Cause)], Text)
    observingFrom origin result = do
        counted <- newIORef []
        request <- parseRequest "https://registry.example:8443/files/thing-1.0.0.tgz"
        let metrics = noopMetricsPort{mpUpstreamFetchError = \upstream cause -> modifyIORef' counted (<> [(upstream, cause)])}
        logged <- runJsonLog (observeRelayFailure metrics origin thingName (npmVersion "1.0.0") request result)
        (,logged) <$> readIORef counted

forwardedHeadersSpec :: Spec
forwardedHeadersSpec = describe "relayed upstream headers" $
    it "leave hop-by-hop headers and the upstream's Server name behind and keep the rest in order" $ do
        let upstream =
                [ ("Server", "AmazonS3")
                , (hContentType, "application/octet-stream")
                , ("Connection", "close")
                , ("ETag", "version-one")
                , ("Transfer-Encoding", "chunked")
                ]
        relayUnjudged status200 upstream
            `shouldReturn` (status200, [(hContentType, "application/octet-stream"), ("ETag", "version-one")], ())
