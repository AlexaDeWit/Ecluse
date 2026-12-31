-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Relay outcomes, response lifetimes, and bounded streaming.
module Ecluse.Core.Server.StreamSpec (spec) where

import Prelude hiding (get)

import Control.Exception (AsyncException (ThreadKilled))
import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString, toLazyByteString)
import Data.Text qualified as T
import GHC.Clock (getMonotonicTime)
import GHC.Conc (BlockReason (BlockedOnException), ThreadStatus (ThreadBlocked), threadStatus, throwTo)
import Network.HTTP.Client (
    defaultManagerSettings,
    httpLbs,
    newManager,
    parseRequest,
    responseBody,
 )
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (Method, Status, methodGet, methodHead, status200, status206, status304, status307, status403, status404, status502, status503, statusCode, statusIsSuccessful)
import Network.HTTP.Types.Header (HeaderName, hAuthorization, hContentType, hCookie, hETag, hLocation)
import Network.HTTP2.Client qualified as H2
import Network.Socket qualified as Socket
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai (Application, Request (requestHeaderHost, requestHeaders), Response, ResponseReceived, responseLBS, responseRaw, responseStream)
import Network.Wai.Handler.Warp (defaultSettings, setOnOpen, testWithApplication, testWithApplicationSettings)
import System.Timeout qualified as Timeout
import Test.Hspec
import UnliftIO (concurrently)
import UnliftIO.Async (async, asyncThreadId, waitCatch, withAsync)
import UnliftIO.Concurrent (threadDelay, yield)
import UnliftIO.Exception (bracket, mask, tryAny, withException)

import Ecluse.Core.Fault (RetryAfter (RetryAfter), TransportCause (TransportUnreachable), TransportFault (tfCause), renderTransportFault)
import Ecluse.Core.Registry.Exchange.Types (ExchangeClient (ecManager, ecTrace))
import Ecluse.Core.Registry.FileStore (StoreFailure (..), fileStore)
import Ecluse.Core.Registry.Public (ReadControl (Uncontrolled))
import Ecluse.Core.Security (Limits (progressFloor), ProgressFloor, defaultLimits, ecosystemArtifactAuthorities, mkProgressFloor)
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Conditional (isNotModified)
import Ecluse.Core.Server.Pipeline.Tarball.Relay (relayUnjudged)
import Ecluse.Core.Server.Stream (RelayResponder (RelayResponder), UpstreamBody (NoBody, StreamBody), UpstreamBodyFailed (UpstreamBodyFailed), UpstreamResult (..), pumpBody, withStoredResult, withUpstreamResultUsing)
import Ecluse.Test.Deadline (withExchangeClient)
import Ecluse.Test.Registry.JsonStream (sliceChunks)
import Ecluse.Test.Stub (requestSecrets, signedRequest)
import Ecluse.Test.Stub.Socket (awaitRequestHead, resetAfterPartialBody, trustingTlsManager, withRawServer, withTlsServer)
import Ecluse.Test.Wai (pacedBody)

spec :: Spec
spec = do
    describe "pumpBody, constant memory and backpressure" $ do
        it "holds at most one send's bytes while the client is slow, whatever the body size (constant memory)" $ do
            let chunks = replicate 257 (BS.replicate 4096 0x61)
                total = sum (map BS.length chunks)
            sink <- newEmptyMVar -- producer -> consumer handoff
            ack <- newEmptyMVar -- consumer -> producer acknowledgement
            src <- newSource chunks
            let write builder = do
                    putMVar sink (builtBytes builder)
                    takeMVar ack -- block until the consumer takes it
                flush = pure ()
                consume acc n
                    | n >= total = pure (reverse acc)
                    | otherwise = do
                        c <- takeMVar sink
                        modifyIORef' (srcOutstanding src) (subtract (BS.length c))
                        putMVar ack () -- release the producer's write
                        consume (c : acc) (n + BS.length c)
            (_, collected) <- concurrently (pumpBody (srcNext src) write flush) (consume [] 0)
            mconcat collected `shouldBe` mconcat chunks -- all bytes, in order
            readIORef (srcHighWater src) `shouldReturn` 32768 -- one send's bytes, never more
        it "joins chunks into sends of at least 32 KiB, and writes a short one only at the end of the body" $ do
            -- A CDN's 16 KiB TLS records, then S3's, which alternate with 1 KiB ones.
            pieceSizes ([1369] <> replicate 5 16384 <> [700]) `shouldReturn` [1369, 32768, 32768, 17084]
            pieceSizes [16384, 1024, 16384, 1024, 16384] `shouldReturn` [16384, 34816]
        it "holds at most 64 chunks, however small the upstream sends them" $
            pieceSizes (replicate 150 1) `shouldReturn` [1, 64, 64, 21]
        it "writes every chunk in order and stops at the empty terminator" $ do
            let chunks = ["alpha", "beta", "gamma"]
            src <- newSource chunks
            out <- newIORef []
            pumpBody (srcNext src) (\b -> modifyIORef' out (builtBytes b :)) (pure ())
            (reverse <$> readIORef out) `shouldReturn` ["alpha", "betagamma"]
            readIORef (srcProduced src) `shouldReturn` 3 -- the terminator pull produces nothing
        it "writes nothing and flushes nothing for an empty body" $ do
            src <- newSource []
            writes <- newIORef (0 :: Int)
            flushes <- newIORef (0 :: Int)
            pumpBody (srcNext src) (const (modifyIORef' writes (+ 1))) (modifyIORef' flushes (+ 1))
            readIORef writes `shouldReturn` 0
            readIORef flushes `shouldReturn` 0
        it "flushes the first chunk only" $ do
            -- One explicit flush pushes the status, headers, and opening bytes out promptly (time
            -- to first byte). Flushing every chunk would pay a socket send per upstream read.
            src <- newSource ["alpha", "beta", "gamma"]
            flushes <- newIORef (0 :: Int)
            pumpBody (srcNext src) (const (pure ())) (modifyIORef' flushes (+ 1))
            readIORef flushes `shouldReturn` 1

    describe "withUpstreamResultUsing, response acquisition cancellation" $
        it "closes an acquired response before propagating cancellation during trace bookkeeping" $ do
            reached <- newEmptyMVar
            released <- newIORef False
            closed <- newEmptyMVar
            retained <- newIORef Nothing
            let peer connection = do
                    awaitRequestHead connection ""
                    sendAll connection "HTTP/1.1 200 OK\r\nContent-Length: 100\r\n\r\nx"
                    recv connection 1 >>= putMVar closed
                traced request open = do
                    response <- mask $ \restore -> do
                        acquired <- restore (open request)
                        writeIORef retained (Just acquired)
                        putMVar reached ()
                        let spin = readIORef released >>= \done -> unless done (yield >> spin)
                        spin
                        pure acquired
                    -- Offer a scheduling point after bookkeeping, before ownership returns.
                    yield
                    pure response
                unused = RelayResponder (\_ _ _ -> expectationFailure "cancelled relay reached responder") (\_ _ -> expectationFailure "cancelled relay reached responder")
            withRawServer peer $ \port ->
                withExchangeClient (newManager defaultManagerSettings) $ \client -> do
                    request <- parseRequest ("http://127.0.0.1:" <> show port <> "/")
                    withAsync (withUpstreamResultUsing Uncontrolled client{ecTrace = traced} (progressFloor defaultLimits) request StreamBody statusIsSuccessful relayUnjudged unused) $ \relay -> do
                        takeMVar reached
                        withAsync (throwTo (asyncThreadId relay) ThreadKilled) $ \thrower -> do
                            let awaitPending =
                                    threadStatus (asyncThreadId thrower) >>= \case
                                        ThreadBlocked BlockedOnException -> pure ()
                                        _ -> threadDelay 1000 >> awaitPending
                            queuedException <- Timeout.timeout 5_000_000 awaitPending
                            writeIORef released True
                            queuedException `shouldBe` Just ()
                            outcome <- waitCatch relay
                            either fromException (const Nothing) outcome `shouldBe` Just ThreadKilled
                            Timeout.timeout 5_000_000 (takeMVar closed) `shouldReturn` Just ""
                            isJust <$> readIORef retained `shouldReturn` True

    describe "withUpstreamResultUsing, a large body end to end over an in-process upstream" $ do
        it "relays a large body through with the upstream status" $ do
            let bigBody = BS.replicate (4 * 1024 * 1024) 0x7a
            resp <- throughProxy (upstreamApp bigBody) conditionalProxy
            statusCode (HTTP.responseStatus resp) `shouldBe` 206
            toStrict (responseBody resp) `shouldBe` bigBody

        it "completes over HTTP/2, whose frames are smaller than a send" $ do
            let bigBody = BS.replicate 200_000 0x7a
            withExchangeClient (newManager defaultManagerSettings) $ \client ->
                testWithApplication (pure (upstreamApp bigBody)) $ \upstreamPort ->
                    testWithApplication (pure (conditionalProxy client upstreamPort)) $ \proxyPort ->
                        (fmap (== bigBody) <$> Timeout.timeout 10_000_000 (fetchHttp2 proxyPort)) `shouldReturn` Just True

    describe "withUpstreamResultUsing, a refused relay" $ do
        it "closes a connection whose pump still reads, as HTTP/2 leaves one for a client that reset its stream" $ do
            returned <- newEmptyMVar
            closed <- newEmptyMVar
            let peer connection = do
                    awaitRequestHead connection ""
                    sendAll connection "HTTP/1.1 503 Service Unavailable\r\nContent-Length: 10\r\n\r\nfirst"
                    takeMVar returned
                    -- The rest arrives inside the drain's one second, so a drain would finish the body.
                    threadDelay 300_000
                    void (tryAny (sendAll connection "later"))
                    tryAny (recv connection 1) >>= putMVar closed . fromRight ""
            withRawServer peer $ \port ->
                withExchangeClient (newManager defaultManagerSettings) $ \client -> do
                    request <- parseRequest ("http://127.0.0.1:" <> show port <> "/")
                    pumping <- newEmptyMVar
                    let detached =
                            RelayResponder
                                ( \_ _ body -> do
                                    started <- newEmptyMVar
                                    async (body (const pass) (putMVar started ())) >>= putMVar pumping
                                    takeMVar started
                                    putMVar returned ()
                                )
                                (\_ _ -> pass)
                    void $ withUpstreamResultUsing Uncontrolled client (progressFloor defaultLimits) request StreamBody (const True) relayUnjudged detached
                    Timeout.timeout 5_000_000 (takeMVar closed) `shouldReturn` Just ""
                    void (takeMVar pumping >>= waitCatch)
        for_ [("reports to its caller", statusIsSuccessful), ("answers itself", const True)] $ \(way, accept) ->
            it ("keeps the upstream's connection for the next read when the refusal is one it " <> way) $ do
                opened <- newIORef (0 :: Int)
                testWithApplicationSettings (setOnOpen (\_ -> True <$ atomicModifyIORef' opened (\count -> (count + 1, ()))) defaultSettings) (pure missingUpstream) $ \port ->
                    withExchangeClient (newManager defaultManagerSettings) $ \client -> do
                        request <- parseRequest ("http://127.0.0.1:" <> show port <> "/")
                        -- A responder that never pumps, as the private relay answers a 401 or 403.
                        let unread = RelayResponder (\_ _ _ -> pass) (\_ _ -> pass)
                        replicateM_ 3 $
                            withUpstreamResultUsing Uncontrolled client (progressFloor defaultLimits) request StreamBody accept relayUnjudged unread
                        readIORef opened `shouldReturn` 1

    describe "withUpstreamResultUsing, a conditional relay (hit, miss, open failure)" $ do
        it "relays the body AND the upstream content headers when the status passes accept" $ do
            resp <- throughProxy headeredUpstream conditionalProxy
            toStrict (responseBody resp) `shouldBe` "the-bytes"
            headerOf hContentType resp `shouldBe` Just "application/octet-stream"

        it "retains the rejected upstream status without relaying its body" $ do
            resp <- throughProxy missingUpstream conditionalProxy
            statusCode (HTTP.responseStatus resp) `shouldBe` 404
            responseBody resp `shouldBe` "REJECTED"

        it "distinguishes a failed connection from an upstream rejection" $ do
            resp <- throughDeadUpstream conditionalProxy
            statusCode (HTTP.responseStatus resp) `shouldBe` 502
            responseBody resp `shouldBe` "TRANSPORT-FAILURE"

        it "relays an upstream 304 as a bodiless 304, forwarding its validator (the pass-through conditional relay)" $ do
            resp <- throughProxy notModifiedUpstream notModifiedProxy
            statusCode (HTTP.responseStatus resp) `shouldBe` 304
            responseBody resp `shouldBe` ""
            headerOf hETag resp `shouldBe` Just "\"v1\""

    describe "withUpstreamResultUsing, the progress floor with no cap" $
        it "aborts a relay whose upstream stops mid-body within about one window" $ do
            progress <- either (fail . show) pure (mkProgressFloor 30 0.5 1024)
            started <- getMonotonicTime
            outcome <- tryAny (throughProxy (pacedBody [(0, "partial"), (20_000_000, "rest")]) (relayProxy progress StreamBody statusIsSuccessful methodGet))
            finished <- getMonotonicTime
            outcome `shouldSatisfy` isLeft
            (finished - started) `shouldSatisfy` (\seconds -> seconds >= 0.5 && seconds < 10)

    describe "withUpstreamResultUsing, an upstream body that breaks after the commit" $ do
        it "raises a typed fault that never carries the upstream request" $ do
            escaped <- newIORef Nothing
            void (tryAny (throughProxy truncatedUpstream (recordingSignedRelay id escaped)))
            readIORef escaped >>= \case
                Just err -> do
                    fromException err `shouldSatisfy` \case
                        Just (UpstreamBodyFailed _) -> True
                        Nothing -> False
                    for_ requestSecrets $ \secret -> toText (displayException err) `shouldSatisfy` (not . T.isInfixOf secret)
                Nothing -> expectationFailure "no fault escaped the committed relay"

        it "raises a typed unreachable fault when a TLS upstream resets mid-body" $ do
            escaped <- newIORef Nothing
            withExchangeClient trustingTlsManager $ \client -> do
                void (tryAny (withTlsServer resetAfterPartialBody (askProxy (ecManager client) . recordingSignedRelay overTls escaped client)))
                readIORef escaped >>= \case
                    Just err -> do
                        fmap (\(UpstreamBodyFailed fault) -> tfCause fault) (fromException err) `shouldBe` Just TransportUnreachable
                        for_ requestSecrets $ \secret -> toText (displayException err) `shouldSatisfy` (not . T.isInfixOf secret)
                    Nothing -> expectationFailure "no fault escaped the committed relay"

    describe "withUpstreamResultUsing, a bodiless relay (HEAD, no pump)" $
        it "relays the upstream status and content headers with no body on a hit" $ do
            resp <- throughProxy headLengthUpstream probeProxy
            responseBody resp `shouldBe` ""
            headerOf hContentType resp `shouldBe` Just "application/octet-stream"

    describe "withStoredResult, a private read its registry sends on to its file store" $ do
        it "relays the store's file, sends the store no login, and keeps the registry's connection for the next read" $ do
            opened <- newIORef (0 :: Int)
            seen <- newIORef []
            withStore (\request respond -> modifyIORef' seen (requestHeaders request :) >> respond (responseLBS status200 [] "the-bytes")) $ \storePort reported askAt ->
                testWithApplicationSettings (setOnOpen (\_ -> True <$ atomicModifyIORef' opened (\count -> (count + 1, ()))) defaultSettings) (pure (redirecting storePort)) $ \registryPort -> do
                    replicateM_ 3 $ do
                        resp <- askAt registryPort
                        (HTTP.responseStatus resp, responseBody resp) `shouldBe` (status200, "the-bytes")
                    readIORef opened `shouldReturn` 1
                    readIORef reported `shouldReturn` []
            readIORef seen >>= \requests -> [name | headers <- requests, (name, _) <- headers, name `elem` [hAuthorization, hCookie]] `shouldBe` []
        it "asks the store once, and reports a redirect of its own, a refusal and a dead store by host and port alone" $ do
            for_ [status307, status403, status404, status503] $ \status -> do
                asked <- newIORef (0 :: Int)
                withStore (\request respond -> modifyIORef' asked (+ 1) >> respond (responseLBS status [(hLocation, "http://" <> fromMaybe "" (requestHeaderHost request) <> "/again")] "")) $ \storePort reported askAt ->
                    testWithApplication (pure (redirecting storePort)) $ \registryPort -> do
                        resp <- askAt registryPort
                        (HTTP.responseStatus resp, responseBody resp) `shouldBe` (status, "STORE-REJECTED")
                        readIORef asked `shouldReturn` 1
                        readIORef reported `shouldReturn` [("localhost:" <> show storePort, StoreAnswered (statusCode status))]
            deadPort <- testWithApplication (pure missingUpstream) pure
            withStoreAt deadPort $ \reported askAt ->
                testWithApplication (pure (redirecting deadPort)) $ \registryPort -> do
                    resp <- askAt registryPort
                    responseBody resp `shouldBe` "STORE-UNREACHABLE"
                    readIORef reported >>= \case
                        [(host, StoreUnreachable fault)] -> do
                            (host, tfCause fault) `shouldBe` ("localhost:" <> show deadPort, TransportUnreachable)
                            renderTransportFault fault `shouldSatisfy` (not . T.isInfixOf "signature")
                        other -> expectationFailure (show other)
        it "follows nothing for a relay that names no store" $
            testWithApplication (pure (redirecting 1)) $ \registryPort -> do
                resp <- withExchangeClient (newManager defaultManagerSettings) (\client -> askProxy (ecManager client) (conditionalProxy client registryPort))
                (HTTP.responseStatus resp, responseBody resp) `shouldBe` (status307, "REJECTED")

-- A registry that sends every read on to a signed address at this port.
redirecting :: Int -> Application
redirecting storePort _ respond = respond (responseLBS status307 [(hLocation, "http://localhost:" <> show storePort <> "/file?signature=secret")] "see the bucket")

withStore :: Application -> (Int -> IORef [(Text, StoreFailure)] -> (Int -> IO (HTTP.Response LByteString)) -> IO a) -> IO a
withStore store action = testWithApplication (pure store) $ \port -> withStoreAt port (action port)

-- Read a registry's port through a relay that knows the store at this port, with what it reports.
withStoreAt :: Int -> (IORef [(Text, StoreFailure)] -> (Int -> IO (HTTP.Response LByteString)) -> IO a) -> IO a
withStoreAt storePort action = do
    reported <- newIORef []
    withExchangeClient (newManager defaultManagerSettings) $ \client -> do
        let known = fileStore (Right . loopbackRegistryUrl) (Just (ecosystemArtifactAuthorities ["http://localhost:" <> show storePort])) (\host failure -> modifyIORef' reported ((host, failure) :)) []
            proxy registryPort _ respond = do
                upstream <- parseRequest ("http://127.0.0.1:" <> show registryPort <> "/")
                withStoredResult known client (progressFloor defaultLimits) upstream{HTTP.redirectCount = 0, HTTP.requestHeaders = [(hAuthorization, "Bearer login"), (hCookie, "session")]} StreamBody statusIsSuccessful relayUnjudged (waiRelayResponder respond) >>= answerOutcome respond
        action reported (askProxy (ecManager client) . proxy)

-- The proxy under test, over the client it relays with and the upstream's port.
type ProxyApp = ExchangeClient -> Int -> Application

-- Each uncommitted outcome gets a distinct response so the tests retain its cause.
relayProxy :: ProgressFloor -> UpstreamBody -> (Status -> Bool) -> Method -> ProxyApp
relayProxy progress body accept method client upPort _req respond = do
    upstream <- parseRequest ("http://127.0.0.1:" <> show upPort <> "/")
    outcome <-
        withUpstreamResultUsing
            Uncontrolled
            client
            progress
            upstream{HTTP.method = method, HTTP.redirectCount = 0}
            body
            accept
            relayUnjudged
            (waiRelayResponder respond)
    answerOutcome respond outcome

-- A relay of a signed upstream URL that records whatever escapes it, so a case reads what a committed failure carries.
recordingSignedRelay :: (HTTP.Request -> HTTP.Request) -> IORef (Maybe SomeException) -> ProxyApp
recordingSignedRelay scheme escaped client upPort _req respond = do
    upstream <- (\request -> scheme request{HTTP.port = upPort}) <$> signedRequest
    outcome <-
        withUpstreamResultUsing Uncontrolled client (progressFloor defaultLimits) upstream StreamBody statusIsSuccessful relayUnjudged (waiRelayResponder respond)
            `withException` record
    answerOutcome respond outcome
  where
    -- A socket error renders lazily. An async exception that interrupts that render stays in the error and raises at every later read.
    -- Rendering here runs before the proxy rethrows the failure, so the case's teardown of the proxy cannot interrupt it.
    record err = evaluateNF_ (displayException err) >> writeIORef escaped (Just err)

overTls :: HTTP.Request -> HTTP.Request
overTls request = request{HTTP.secure = True}

-- An upstream that promises twenty bytes, sends five, and closes, so the relay fails after it commits.
truncatedUpstream :: Application
truncatedUpstream _req respond =
    respond (responseRaw (\_ send -> send "HTTP/1.1 200 OK\r\nContent-Length: 20\r\nConnection: close\r\n\r\nshort") (responseLBS status404 [] ""))

conditionalProxy :: ProxyApp
conditionalProxy = relayProxy (progressFloor defaultLimits) StreamBody statusIsSuccessful methodGet

-- The artifact relay's own accept predicate: a 2xx or a 304.
notModifiedProxy :: ProxyApp
notModifiedProxy = relayProxy (progressFloor defaultLimits) StreamBody (\status -> statusIsSuccessful status || isNotModified status) methodGet

-- The probe: a HEAD upstream, answered with no body, so a hit is observable as the headers alone.
probeProxy :: ProxyApp
probeProxy = relayProxy (progressFloor defaultLimits) NoBody statusIsSuccessful methodHead

-- One request through the proxy under test, standing in front of this upstream.
throughProxy :: Application -> ProxyApp -> IO (HTTP.Response LByteString)
throughProxy upstream proxy = do
    withExchangeClient (newManager defaultManagerSettings) $ \client -> do
        testWithApplication (pure upstream) (askProxy (ecManager client) . proxy client)

-- 'throughProxy' against a port bound only long enough to learn a free one, then released, so
-- the proxy's open fails.
throughDeadUpstream :: ProxyApp -> IO (HTTP.Response LByteString)
throughDeadUpstream proxy = do
    withExchangeClient (newManager defaultManagerSettings) $ \client -> do
        deadPort <- testWithApplication (pure missingUpstream) pure
        askProxy (ecManager client) (proxy client deadPort)

-- One request at the proxy's root, over the manager the proxy itself relays with.
askProxy :: HTTP.Manager -> Application -> IO (HTTP.Response LByteString)
askProxy manager app =
    testWithApplication (pure app) $ \proxyPort -> do
        request <- parseRequest ("http://127.0.0.1:" <> show proxyPort <> "/")
        httpLbs request manager

-- The relayed value of one response header, which the client must receive unchanged.
headerOf :: HeaderName -> HTTP.Response body -> Maybe ByteString
headerOf name = fmap snd . find ((== name) . fst) . HTTP.responseHeaders

-- An upstream that streams a fixed body back in 64 KiB chunks, under a 2xx the proxy never
-- answers itself, so a relay that committed its own status rather than upstream's would fail.
upstreamApp :: ByteString -> Application
upstreamApp body _req respond =
    respond (responseStream status206 [] (\write flush -> writeChunks write flush (sliceChunks 65536 body)))

headeredUpstream :: Application
headeredUpstream _req respond =
    respond (responseLBS status200 [(hContentType, "application/octet-stream")] "the-bytes")

missingUpstream :: Application
missingUpstream _req respond = respond (responseLBS status404 [] "not found")

notModifiedUpstream :: Application
notModifiedUpstream _req respond =
    respond (responseLBS status304 [(hETag, "\"v1\"")] "")

headLengthUpstream :: Application
headLengthUpstream _req respond =
    respond (responseLBS status200 [(hContentType, "application/octet-stream")] "")

answerOutcome :: (Response -> IO ResponseReceived) -> UpstreamResult ((), ResponseReceived) -> IO ResponseReceived
answerOutcome respond = \case
    UpstreamRelayed (_, received) -> pure received
    UpstreamRejected status _ -> respond (responseLBS status [] "REJECTED")
    UpstreamStoreRejected status _ -> respond (responseLBS status [] "STORE-REJECTED")
    UpstreamTransportFailure _ -> respond (responseLBS status502 [] "TRANSPORT-FAILURE")
    UpstreamStoreUnreachable _ -> respond (responseLBS status502 [] "STORE-UNREACHABLE")
    UpstreamCooling (RetryAfter seconds) -> respond (responseLBS status503 [("Retry-After", show seconds)] "COOLDOWN")

writeChunks :: (Builder -> IO ()) -> IO () -> [ByteString] -> IO ()
writeChunks _ _ [] = pure ()
writeChunks write flush (c : cs) = write (byteString c) >> flush >> writeChunks write flush cs

waiRelayResponder :: (Response -> IO ResponseReceived) -> RelayResponder ResponseReceived
waiRelayResponder respond =
    RelayResponder
        (\status headers body -> respond (responseStream status headers body))
        (\status headers -> respond (responseLBS status headers ""))

-- A chunk source on the http-client BodyReader contract: the next chunk on each pull, then an
-- empty ByteString once exhausted. It counts the chunks pulled, and the most bytes outstanding at once.
data Source = Source
    { srcNext :: IO ByteString
    , srcProduced :: IORef Int
    , srcOutstanding :: IORef Int
    , srcHighWater :: IORef Int
    }

newSource :: [ByteString] -> IO Source
newSource chunks = do
    remaining <- newIORef chunks
    produced <- newIORef 0
    outstanding <- newIORef 0
    highWater <- newIORef 0
    let next = do
            cs <- readIORef remaining
            case cs of
                [] -> pure BS.empty
                (c : rest) -> do
                    writeIORef remaining rest
                    modifyIORef' produced (+ 1)
                    n <- atomicModifyIORef' outstanding (\o -> let held = o + BS.length c in (held, held))
                    modifyIORef' highWater (max n)
                    pure c
    pure Source{srcNext = next, srcProduced = produced, srcOutstanding = outstanding, srcHighWater = highWater}

-- The length of each write the pump makes for chunks of these lengths.
pieceSizes :: [Int] -> IO [Int]
pieceSizes sizes = do
    src <- newSource [BS.replicate size 0x61 | size <- sizes]
    out <- newIORef []
    pumpBody (srcNext src) (\builder -> modifyIORef' out (BS.length (builtBytes builder) :)) pass
    reverse <$> readIORef out

-- The body one HTTP/2 request to the proxy's root answers.
fetchHttp2 :: Int -> IO ByteString
fetchHttp2 port =
    bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \connection -> do
        Socket.connect connection (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
        bracket (H2.allocSimpleConfig connection 4096) H2.freeSimpleConfig $ \config ->
            H2.run H2.defaultClientConfig config $ \sendRequest _aux ->
                sendRequest (H2.requestNoBody methodGet "/" []) (drained [])
  where
    drained held response =
        H2.getResponseBodyChunk response >>= \chunk ->
            if BS.null chunk then pure (BS.concat (reverse held)) else drained (chunk : held) response

builtBytes :: Builder -> ByteString
builtBytes = toStrict . toLazyByteString
