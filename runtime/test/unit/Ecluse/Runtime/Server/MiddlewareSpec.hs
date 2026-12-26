-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The request limits over real connections: a request with no response yet gets an empty 503, a
download outlives the request limit, and a response cut part way is never followed by another.
-}
module Ecluse.Runtime.Server.MiddlewareSpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B8
import GHC.Clock (getMonotonicTime)
import Network.HTTP.Types (methodGet, status200)
import Network.HTTP2.Client qualified as H2
import Network.Socket qualified as Socket
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai (Application, rawPathInfo, responseLBS, responseStream)
import Network.Wai.Handler.Warp (testWithApplication)
import Test.Hspec
import UnliftIO (timeout)
import UnliftIO.Concurrent (threadDelay)
import UnliftIO.Exception (bracket, tryIO)

import Ecluse.Runtime.Server.Middleware (Overrun (Overrun), RequestLimits (RequestLimits, rlDownload, rlRequest), requestTimeout)
import Ecluse.Test.Deadline (withSweeper)

spec :: Spec
spec = around_ (timeout 30_000_000 >=> (`shouldBe` Just ())) $ describe "requestTimeout" $ do
    it "answers an empty 503 to a request with no response at the request limit" $
        limited stalling $ \port overruns -> do
            (wire, elapsed) <- timed (fetched port)
            responseHeads wire `shouldBe` ["HTTP/1.1 503 Service Unavailable"]
            wire `shouldSatisfy` BS.isSuffixOf "\r\n\r\n"
            elapsed `shouldSatisfy` \seconds -> seconds >= 1 && seconds < 4
            overruns `shouldReturn` [("/", Overrun 1 False)]

    it "passes a request that finishes in time through unchanged" $
        limited prompt $ \port overruns -> do
            wire <- fetched port
            responseHeads wire `shouldBe` ["HTTP/1.1 200 OK"]
            wire `shouldSatisfy` BS.isSuffixOf "\r\nok\r\n0\r\n\r\n"
            overruns `shouldReturn` []

    it "lets a download run past the request limit and finish whole" $
        limited (dripping 7) $ \port overruns -> do
            (wire, elapsed) <- timed (fetched port)
            BS.count dripByte (bodyOf wire) `shouldBe` 7
            wire `shouldSatisfy` BS.isSuffixOf "0\r\n\r\n"
            elapsed `shouldSatisfy` (> 1.3)
            overruns `shouldReturn` []

    it "closes the connection at the download limit, with nothing after the bytes already sent" $
        limited (dripping 50) $ \port overruns -> do
            (wire, elapsed) <- timed (fetched port)
            responseHeads wire `shouldBe` ["HTTP/1.1 200 OK"]
            wire `shouldSatisfy` (not . BS.isSuffixOf "0\r\n\r\n")
            elapsed `shouldSatisfy` \seconds -> seconds >= 4 && seconds < 8
            overruns `shouldReturn` [("/", Overrun 4 True)]

    it "ends a download whose client stops reading at the download limit" $
        limited endless $ \port overruns ->
            withClient port $ \client -> do
                ((), elapsed) <- timed (sendAll client getRequest >> untilOverrun overruns)
                elapsed `shouldSatisfy` \seconds -> seconds >= 4 && seconds < 8
                overruns `shouldReturn` [("/", Overrun 4 True)]

    it "keeps a built response at the request limit while its client stops reading" $
        limited large $ \port overruns ->
            withClient port $ \client -> do
                sendAll client getRequest
                untilOverrun overruns
                overruns `shouldReturn` [("/", Overrun 1 True)]
                wire <- receiveAll client
                responseHeads wire `shouldBe` ["HTTP/1.1 200 OK"]
                BS.length wire `shouldSatisfy` (< largeBytes)

    it "resets only the cut stream over HTTP/2, and serves the next request on the connection" $
        limited (\request -> if rawPathInfo request == "/next" then prompt request else dripping 50 request) $ \port overruns ->
            overHttp2 port $ \fetch -> do
                fetch "/" drained `shouldThrow` resetByServer
                overruns `shouldReturn` [("/", Overrun 4 True)]
                fetch "/next" drained `shouldReturn` "ok"

    it "ends an HTTP/2 download whose client stops reading, and serves the next request on the connection" $
        limited (\request -> if rawPathInfo request == "/next" then prompt request else endless request) $ \port overruns ->
            overHttp2 port $ \fetch -> do
                -- The client reads again only once the limit has fired, so the reset is the server's.
                fetch "/" (\response -> untilOverrun overruns >> drained response) `shouldThrow` resetByServer
                overruns `shouldReturn` [("/", Overrun 4 True)]
                fetch "/next" drained `shouldReturn` "ok"

-- The application behind limits of one second for a request and four for a download, with the overruns reported so far and their paths.
limited :: Application -> (Int -> IO [(ByteString, Overrun)] -> IO a) -> IO a
limited app action =
    withSweeper $ \deadlines -> do
        reported <- newIORef []
        let report request overrun = modifyIORef' reported (<> [(rawPathInfo request, overrun)])
        testWithApplication (pure (requestTimeout deadlines RequestLimits{rlRequest = 1, rlDownload = 4} report app)) $ \port ->
            action port (readIORef reported)

untilOverrun :: IO [(ByteString, Overrun)] -> IO ()
untilOverrun overruns = overruns >>= \seen -> when (null seen) (threadDelay 20_000 >> untilOverrun overruns)

timed :: IO a -> IO (a, Double)
timed action = do
    started <- getMonotonicTime
    result <- action
    finished <- getMonotonicTime
    pure (result, finished - started)

-- Everything one connection carries for one request, until the server closes it. A 503 asks to keep it open, so the client ends its side.
fetched :: Int -> IO ByteString
fetched port = withClient port $ \client -> do
    sendAll client getRequest
    Socket.shutdown client Socket.ShutdownSend
    receiveAll client

getRequest :: ByteString
getRequest = "GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"

withClient :: Int -> (Socket.Socket -> IO a) -> IO a
withClient port action =
    bracket (Socket.socket Socket.AF_INET Socket.Stream Socket.defaultProtocol) Socket.close $ \client -> do
        Socket.connect client (Socket.SockAddrInet (fromIntegral port) (Socket.tupleToHostAddress (127, 0, 0, 1)))
        action client

-- One HTTP/2 connection, given a way to send a request for a path and handle its response.
overHttp2 :: Int -> ((forall r. ByteString -> (H2.Response -> IO r) -> IO r) -> IO a) -> IO a
overHttp2 port action =
    withClient port $ \client ->
        bracket (H2.allocSimpleConfig client 4096) H2.freeSimpleConfig $ \config ->
            H2.run H2.defaultClientConfig config $ \sendRequest _aux ->
                action (\path -> sendRequest (H2.requestNoBody methodGet path []))

resetByServer :: H2.HTTP2Error -> Bool
resetByServer = \case
    H2.StreamResetIsReceived H2.InternalError _ -> True
    _ -> False

-- A server that closes on unread bytes can reset the connection, which ends the read as a close does.
receiveAll :: Socket.Socket -> IO ByteString
receiveAll client = BS.concat <$> go
  where
    go =
        tryIO (recv client 65536) >>= \case
            Right chunk | not (BS.null chunk) -> (chunk :) <$> go
            _ -> pure []

responseHeads :: ByteString -> [ByteString]
responseHeads wire = case BS.breakSubstring "HTTP/1.1 " wire of
    (_, rest) | BS.null rest -> []
    (_, rest) -> B8.takeWhile (/= '\r') rest : responseHeads (BS.drop 9 rest)

bodyOf :: ByteString -> ByteString
bodyOf = BS.drop 4 . snd . BS.breakSubstring "\r\n\r\n"

drained :: H2.Response -> IO ByteString
drained response = H2.getResponseBodyChunk response >>= \chunk -> if BS.null chunk then pure "" else (chunk <>) <$> drained response

stalling, prompt, endless, large :: Application
stalling _ respond = threadDelay 20_000_000 >> respond (responseLBS status200 [] "late")
prompt _ respond = respond (responseLBS status200 [] "ok")
endless _ respond = respond (responseStream status200 [] (\write _ -> forever (write (fromString (replicate 65536 'x')))))
large _ respond = respond (responseLBS status200 [] (fromStrict (BS.replicate largeBytes 120)))

-- Past what the loopback socket buffers hold, so the write blocks on the client.
largeBytes :: Int
largeBytes = 64 * 1024 * 1024

-- One byte every 200 ms.
dripping :: Int -> Application
dripping count _ respond = respond (responseStream status200 [] (\write flush -> replicateM_ count (write "z" >> flush >> threadDelay 200_000)))

dripByte :: Word8
dripByte = 122
