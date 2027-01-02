-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Connection reuse for admission refusals, the response headers and the client address, through
the production listener.
-}
module Ecluse.Runtime.Server.InternalSpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B8
import Data.ByteString.Lazy qualified as LBS
import Data.Char (toLower)
import Data.List (lookup)
import Network.HPACK qualified as HPACK
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Semantics (tokenFoldedKey)
import Network.HTTP.Types (HeaderName, Method, ResponseHeaders, hContentLength, methodGet, methodHead, status200, status500)
import Network.HTTP2.Client qualified as H2
import Network.HTTP2.Frame qualified as Frame
import Network.Socket qualified as Socket
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai (Application, defaultRequest, getRequestBodyChunk, rawPathInfo, remoteHost, responseLBS, responseStream)
import Network.Wai.Handler.Warp qualified as Warp
import Test.Hspec
import UnliftIO (timeout)
import UnliftIO.Async (link, withAsync)
import UnliftIO.Concurrent (threadDelay)
import UnliftIO.Exception (bracket, throwIO, tryAny)

import Ecluse.Core.Security (BodyLimit (MetadataBodyLimit), boundedRead)
import Ecluse.Core.Server.Admission (newServeAdmissionTuned, withOverflow, withServeAdmission)
import Ecluse.Core.Server.Admission.Overflow (newOverflowTuned)
import Ecluse.Core.Server.Context (ServeRuntime)
import Ecluse.Core.Server.Pipeline.Shared (shedMessage, shedStatus, withMetadataAdmission)
import Ecluse.Runtime.Server.Internal (listenerSettings, logOverrun, mkServerConfig, servedLimits, serverMiddleware)
import Ecluse.Runtime.Server.Middleware (Overrun (Overrun), RequestLimits (rlDownload, rlRequest))
import Ecluse.Runtime.Telemetry (telemetryDisabled)
import Ecluse.Runtime.Telemetry.Scrape.Internal (ScrapeListener (ScrapeListener), scrapeSettings)
import Ecluse.Runtime.Test.Server (withProductionListener)
import Ecluse.Runtime.Test.Support (newTestEnvLogging)
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Log (captureJsonLog, lineField, lineMessage)
import Ecluse.Test.Port (noopMetricsPort)
import Ecluse.Test.Queue (newTestMemoryQueue)
import Ecluse.Test.Server.Handler (testServeRuntimeWith)
import Ecluse.Test.Support (TestContractEscape (TestContractEscape))

spec :: Spec
spec = around_ (timeout 5_000_000 >=> (`shouldBe` Just ())) $ describe "runWarp connection lifetime" $ do
    it "serves a download under the longer limit, and every other request under the shorter" $
        (rlRequest servedLimits, rlDownload servedLimits) `shouldBe` (60, 300)

    for_ ["HTTP/1.0", "HTTP/1.1"] $ \version ->
        for_ [methodGet, methodHead] $ \method ->
            it ("reuses one connection for two complete past-cap 503 responses with " <> B8.unpack version <> " " <> B8.unpack method) $
                withSaturatedAdmission $ \runtime -> do
                    wire <- pipelined version method (pastCapApplication runtime)
                    let (firstHeaders, firstRest) = BS.breakSubstring "\r\n\r\n" wire
                        firstBody = if method == methodHead then "" else encodeUtf8 shedMessage
                        (body, followingResponse) = BS.splitAt (BS.length firstBody) (BS.drop 4 firstRest)
                        (secondHeaders, secondRest) = BS.breakSubstring "\r\n\r\n" followingResponse
                    assertShedHeaders version firstHeaders
                    body `shouldBe` firstBody
                    assertShedHeaders version secondHeaders
                    BS.drop 4 secondRest `shouldBe` encodeUtf8 shedMessage
                    countResponses wire `shouldBe` 2

    it "keeps one HTTP/2 connection open for two complete past-cap 503 streams while admission stays full" $
        withSaturatedAdmission $ \runtime -> do
            withRealWarp (pastCapApplication runtime) $ \port ->
                withLoopbackSocket port $ \client ->
                    bracket (H2.allocSimpleConfig client 4096) H2.freeSimpleConfig $ \config ->
                        H2.run H2.defaultClientConfig config $ \sendRequest _aux ->
                            replicateM_ 2 $
                                sendRequest (H2.requestNoBody methodGet "/" []) $ \response -> do
                                    H2.responseStatus response `shouldBe` Just shedStatus
                                    let headers = [(tokenFoldedKey token, value) | (token, value) <- fst (H2.responseHeaders response)]
                                    lookup "retry-after" headers `shouldBe` Just "1"
                                    lookup "connection" headers `shouldBe` Nothing
                                    body <- boundedRead (MetadataBodyLimit 1024) (H2.getResponseBodyChunk response)
                                    body `shouldBe` Right (BS.length (encodeUtf8 shedMessage), encodeUtf8 shedMessage)

    it "finishes every HTTP/2 response asked for while the client's SETTINGS take effect" $
        -- http2 before 5.5.1 could open a stream without the window that those SETTINGS grant, and then
        -- its body never came. That takes a race, so one connection proves little and the test uses 100.
        withRealWarp (\_ respond -> respond (responseLBS status200 [] "body")) $ \port ->
            replicateM_ 100 $
                withLoopbackSocket port $ \client -> do
                    let streams = [1, 3 .. 79]
                    sendAll client (requestsAroundSettings streams)
                    ended <- replicateM (length streams) (nextEndedStream client)
                    sort ended `shouldBe` streams

    for_ [("proxy", listenerSettings (mkServerConfig [])), ("metrics", scrapeSettings (ScrapeListener "127.0.0.1" 0))] $ \(name, shipped) ->
        it ("keeps an HTTP/1.1 connection to the " <> name <> " listener open past the idle limit while small requests use it") $ do
            let settings = Warp.setTimeout 2 (Warp.setInstallShutdownHandler (const pass) shipped)
            Warp.testWithApplicationSettings settings (pure (\_ respond -> respond (responseLBS status200 [] "ok"))) $ \port ->
                withLoopbackSocket port $ \client ->
                    replicateM_ 30 $ do
                        sendAll client "GET / HTTP/1.1\r\nHost: e\r\n\r\n"
                        answer <- recv client 4096
                        answer `shouldSatisfy` BS.isPrefixOf "HTTP/1.1 200"
                        threadDelay 100_000

    it "finishes two streamed refusals on one reusable connection" $
        withPastCapResponse $ \headers -> do
            let app _ respond = respond (responseStream shedStatus headers (\write _ -> write "busy"))
            wire <- pipelined "HTTP/1.1" methodGet app
            countResponses wire `shouldBe` 2
            wire `shouldSatisfy` BS.isInfixOf "4\r\nbusy\r\n0\r\n\r\nHTTP/1.1 503 "
            wire `shouldSatisfy` BS.isSuffixOf "4\r\nbusy\r\n0\r\n\r\n"
            B8.map toLower wire `shouldSatisfy` (not . BS.isInfixOf "\r\nconnection:")

    it "processes the second ordinary request on the same connection" $ do
        wire <- pipelined "HTTP/1.1" methodGet (\_ respond -> respond (responseLBS status200 [] "ok"))
        countResponses wire `shouldBe` 2

    it "closes the connection after a malformed chunked body, and never reads the rest as a request" $ do
        paths <- newIORef []
        -- A handler fault is answered by Écluse's own perimeter, so warp does not see it escape.
        let app request respond = do
                atomicModifyIORef'_ paths (rawPathInfo request :)
                outcome <- tryAny (boundedRead (MetadataBodyLimit 1024) (getRequestBodyChunk request))
                respond (responseLBS (either (const status500) (const status200) outcome) [] "")
        wire <- withRealWarp app $ \port ->
            withLoopbackSocket port $ \client -> do
                sendAll client "PUT /first HTTP/1.1\r\nHost: localhost\r\nTransfer-Encoding: chunked\r\n\r\nzz\r\n0\r\n\r\nGET /second HTTP/1.1\r\nHost: localhost\r\n\r\n"
                -- Warp that keeps the connection open then answers the second request and ends, so this fails fast.
                Socket.shutdown client Socket.ShutdownSend
                receiveAll client
        readIORef paths `shouldReturn` ["/first"]
        wire `shouldSatisfy` BS.isPrefixOf "HTTP/1.1 500 "
        B8.map toLower wire `shouldSatisfy` BS.isInfixOf "\r\nconnection: close\r\n"
        countResponses wire `shouldBe` 1

    describe "response headers and client address" $ do
        it "sends no Server header over HTTP/1.1, so a response does not name the warp version" $ do
            wire <- pipelined "HTTP/1.1" methodGet (\_ respond -> respond (responseLBS status200 [] "ok"))
            countResponses wire `shouldBe` 2
            B8.map toLower wire `shouldSatisfy` (not . BS.isInfixOf "\r\nserver:")

        it "keeps the socket peer as the client address when X-Forwarded-For names another" $
            withSweeper $ \deadlines -> do
                let echoPeer request respond = respond (responseLBS status200 [] (show (remoteHost request)))
                wire <-
                    withRealWarp (serverMiddleware deadlines (\_ _ -> pass) echoPeer) $ \port ->
                        withLoopbackSocket port $ \client -> do
                            sendAll client "GET / HTTP/1.1\r\nHost: localhost\r\nX-Forwarded-For: 203.0.113.7\r\nX-Real-IP: 203.0.113.7\r\nConnection: close\r\n\r\n"
                            receiveAll client
                let body = BS.drop 4 (snd (BS.breakSubstring "\r\n\r\n" wire))
                body `shouldSatisfy` BS.isInfixOf "127.0.0.1:"
                body `shouldSatisfy` (not . BS.isInfixOf "203.0.113.7")

    it "names the limit, the path and what the client got when a limit ends a request" $ do
        (_, logged) <- captureJsonLog $ \logEnv ->
            withSweeper $ \deadlines -> do
                queue <- newTestMemoryQueue
                manager <- newManager defaultManagerSettings
                env <- newTestEnvLogging deadlines logEnv queue (manager, manager) telemetryDisabled
                for_ [Overrun 60 False, Overrun 300 True] $
                    logOverrun env defaultRequest{rawPathInfo = "/npm/left-pad/-/left-pad-1.3.0.tgz"}
        [(lineMessage line, lineField ["sev"] line, lineField ["data", "module"] line, lineField ["data", "path"] line) | line <- lines logged]
            `shouldBe` [ (Just message, Just "Warning", Just "Ecluse.Runtime.Server", Just "/npm/left-pad/-/left-pad-1.3.0.tgz")
                       | message <-
                            [ "a request reached the 60-second limit, so it got an empty 503"
                            , "a request reached the 300-second limit, so its response was cut short"
                            ]
                       ]

    it "enforces decoded header bounds and reuses the HTTP/2 connection after a refusal" $ do
        entered <- newIORef (0 :: Int)
        let app _ respond = do
                atomicModifyIORef'_ entered (+ 1)
                respond (responseLBS status200 [] "ok")
        withRealWarp app $ \port ->
            withLoopbackSocket port $ \client ->
                bracket (H2.allocSimpleConfig client 4096) H2.freeSimpleConfig $ \config ->
                    H2.run H2.defaultClientConfig config $ \sendRequest _aux -> do
                        let request size = H2.requestNoBody methodGet "/" (replicate 80 ("x-padding", BS.replicate size 97))
                            accept response = do
                                H2.responseStatus response `shouldBe` Just status200
                                boundedRead (MetadataBodyLimit 1024) (H2.getResponseBodyChunk response)
                                    `shouldReturn` Right (2, "ok")
                        sendRequest (request 700) accept
                        sendRequest (request 800) accept `shouldThrow` \case
                            H2.StreamResetIsReceived H2.ProtocolError _ -> True
                            _ -> False
                        sendRequest (H2.requestNoBody methodGet "/" []) accept
        readIORef entered `shouldReturn` 2

    describe "decoded HTTP/2 header bounds" $ do
        it "uses a finite default header limit" $
            H2.maxHeaderListSize H2.defaultSettings `shouldBe` Just 65536

        it "accepts fields exactly at the decoded limit" $
            decodeBoundedHeaders (Just 72) [("x-a", "1"), ("x-b", "2")]
                `shouldReturn` [("x-a", "1"), ("x-b", "2")]

        it "refuses fields one octet above the decoded limit" $
            decodeBoundedHeaders (Just 71) [("x-a", "1"), ("x-b", "2")]
                `shouldThrow` (== HPACK.TooLargeHeader)

        it "counts pseudo-header names and field overhead" $
            decodeBoundedHeaders (Just 37) [(":path", "/")]
                `shouldThrow` (== HPACK.TooLargeHeader)

        it "refuses a non-empty block at a zero limit" $
            decodeBoundedHeaders (Just 0) [("x-a", "1")]
                `shouldThrow` (== HPACK.TooLargeHeader)

        it "accepts empty trailers at a zero limit" $
            decodeBoundedHeaders (Just 0) [] `shouldReturn` []

        it "joins ordinary repeated Cookie fields within the limit" $
            decodeBoundedHeaders (Just 82) [("cookie", "a=1"), ("cookie", "b=2")]
                `shouldReturn` [("cookie", "a=1; b=2")]

        it "retains ordinary repeated fields in order" $
            decodeBoundedHeaders (Just 72) [("x-a", "1"), ("x-a", "2")]
                `shouldReturn` [("x-a", "1"), ("x-a", "2")]

        it "retains the existing field-count bound" $
            decodeBoundedHeaders Nothing (replicate 203 ("x-a", "1"))
                `shouldThrow` (== HPACK.TooLargeHeader)

        it "keeps the decoder table current after a bound refusal" $
            HPACK.withDynamicTableForEncoding 4096 $ \encoder ->
                HPACK.withDynamicTableForDecoding 4096 4096 $ \decoder -> do
                    HPACK.setHeaderListSizeLimit (Just 36) decoder
                    initialBlock <- HPACK.encodeHeader HPACK.defaultEncodeStrategy 4096 encoder [("x-a", "1"), ("x-b", "2")]
                    HPACK.decodeTokenHeader decoder initialBlock `shouldThrow` (== HPACK.TooLargeHeader)
                    followingBlock <- HPACK.encodeHeader HPACK.defaultEncodeStrategy 4096 encoder [("x-b", "2")]
                    (fields, _) <- HPACK.decodeTokenHeader decoder followingBlock
                    [(tokenFoldedKey token, value) | (token, value) <- fields] `shouldBe` [("x-b", "2")]

decodeBoundedHeaders :: Maybe Int -> [(HeaderName, ByteString)] -> IO [(ByteString, ByteString)]
decodeBoundedHeaders limit fields =
    HPACK.withDynamicTableForEncoding 4096 $ \encoder ->
        HPACK.withDynamicTableForDecoding 4096 4096 $ \decoder -> do
            HPACK.setHeaderListSizeLimit limit decoder
            block <- HPACK.encodeHeader HPACK.defaultEncodeStrategy 4096 encoder fields
            (decoded, _) <- HPACK.decodeTokenHeader decoder block
            pure [(tokenFoldedKey token, value) | (token, value) <- decoded]

pastCapApplication :: ServeRuntime -> Application
pastCapApplication runtime request respond =
    withMetadataAdmission
        runtime
        (\headers -> bufferedShed headers request respond)
        -- An unexpected admission invalidates this refusal fixture.
        (const (throwIO (TestContractEscape "past-cap request entered")))
        pure

bufferedShed :: ResponseHeaders -> Application
bufferedShed headers _ respond =
    respond (responseLBS shedStatus ((hContentLength, show (BS.length body)) : headers) (LBS.fromStrict body))
  where
    body = encodeUtf8 shedMessage

assertShedHeaders :: ByteString -> ByteString -> Expectation
assertShedHeaders version wire = do
    wire `shouldSatisfy` BS.isPrefixOf (version <> " 503 ")
    let folded = B8.map toLower (wire <> "\r\n")
    folded `shouldSatisfy` BS.isInfixOf "\r\nretry-after: 1\r\n"
    folded `shouldSatisfy` (not . BS.isInfixOf "\r\nconnection:")

withPastCapResponse :: (ResponseHeaders -> IO ()) -> IO ()
withPastCapResponse action = withSaturatedAdmission $ \runtime ->
    withMetadataAdmission runtime action (const (expectationFailure "past-cap request entered")) pure

withSaturatedAdmission :: (ServeRuntime -> IO ()) -> IO ()
withSaturatedAdmission action = withSweeper $ \deadlines -> do
    overflow <- newOverflowTuned deadlines 0 500_000
    admission <- (`withOverflow` overflow) <$> newServeAdmissionTuned deadlines 1 0 0
    runtime <- testServeRuntimeWith deadlines admission noopMetricsPort
    entered <- newEmptyMVar
    blocked <- newEmptyMVar :: IO (MVar ())
    let hold = withServeAdmission noopMetricsPort admission (putMVar entered () >> takeMVar blocked)
    withAsync hold $ \holder -> do
        link holder
        takeMVar entered
        action runtime

-- A write half-close ends the fixture without asking either response to close the connection.
pipelined :: ByteString -> Method -> Application -> IO ByteString
pipelined version method app =
    withRealWarp app $ \port ->
        withLoopbackSocket port $ \client -> do
            sendAll client (method <> " / " <> version <> "\r\nHost: localhost\r\nConnection: keep-alive\r\n\r\nGET / " <> version <> "\r\nHost: localhost\r\nConnection: keep-alive\r\n\r\n")
            Socket.shutdown client Socket.ShutdownSend
            receiveAll client

{- | A new HTTP/2 connection's bytes: a stream window of zero, then one GET per stream with the window
that replaces the zero halfway through them.
-}
requestsAroundSettings :: [Frame.StreamId] -> ByteString
requestsAroundSettings streams =
    Frame.connectionPreface <> mconcat (streamWindow 0 : map rootRequest early <> [streamWindow 65535] <> map rootRequest late)
  where
    (early, late) = splitAt (length streams `div` 2) streams
    streamWindow size = Frame.encodeFrame (Frame.encodeInfo id 0) (Frame.SettingsFrame [(Frame.SettingsInitialWindowSize, size)])
    rootRequest = flip Frame.encodeFrame (Frame.HeadersFrame Nothing getRoot) . Frame.encodeInfo (Frame.setEndStream . Frame.setEndHeader)
    -- HPACK: ":method: GET", ":path: /" and ":scheme: http" from the static table, then ":authority: e".
    getRoot = "\x82\x84\x86\x41\x01\&e"

-- | Read frames until one ends a stream, and name that stream.
nextEndedStream :: Socket.Socket -> IO Frame.StreamId
nextEndedStream client = do
    (kind, header) <- Frame.decodeFrameHeader <$> receiveExactly Frame.frameHeaderLength
    void (receiveExactly (Frame.payloadLength header))
    if kind `elem` [Frame.FrameHeaders, Frame.FrameData] && Frame.testEndStream (Frame.flags header)
        then pure (Frame.streamId header)
        else nextEndedStream client
  where
    receiveExactly size
        | size <= 0 = pure ""
        | otherwise = do
            chunk <- recv client size
            when (BS.null chunk) (expectationFailure "the server closed the connection early")
            (chunk <>) <$> receiveExactly (size - BS.length chunk)

withLoopbackSocket :: Int -> (Socket.Socket -> IO a) -> IO a
withLoopbackSocket port action =
    bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \client -> do
        Socket.connect client (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
        action client

withRealWarp :: Application -> (Int -> IO a) -> IO a
withRealWarp app action = withProductionListener "transport-test" (mkServerConfig []) (const (pure app)) (const . action)

receiveAll :: Socket.Socket -> IO ByteString
receiveAll client = do
    chunk <- recv client 4096
    if BS.null chunk then pure "" else (chunk <>) <$> receiveAll client

countResponses :: ByteString -> Int
countResponses bytes =
    case BS.breakSubstring "HTTP/1." bytes of
        (_, rest) | BS.null rest -> 0
        (_, rest) -> 1 + countResponses (BS.drop 7 rest)
