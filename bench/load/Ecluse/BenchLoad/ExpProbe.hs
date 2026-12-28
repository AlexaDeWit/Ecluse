-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Experiment only: what one pump holds for a stalled client, and how late a slow upstream's bytes reach the client.
module Ecluse.BenchLoad.ExpProbe (runExpProbe, runExpSizes) where

import Control.Concurrent (forkIO, threadDelay)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (sortOn)
import Data.Map.Strict qualified as Map
import Data.Streaming.Network (bindRandomPortTCP)
import GHC.Clock (getMonotonicTime)
import GHC.Stats (GCDetails (gcdetails_large_objects_bytes, gcdetails_live_bytes, gcdetails_mem_in_use_bytes), RTSStats (gc), getRTSStats)
import Network.HTTP.Client (Manager, brRead, defaultManagerSettings, managerConnCount, managerRawConnection, managerResponseTimeout, newManager, parseRequest, rawConnectionModifySocketSize, responseBody, responseHeaders, responseStatus, responseTimeoutNone, withResponse)
import Network.HTTP.Types (hContentLength, status200, statusCode)
import Network.Socket (Family (AF_INET), SockAddr (SockAddrInet), Socket, SocketOption (RecvBuffer), SocketType (Stream), accept, close, connect, defaultProtocol, setSocketOption, socket, tupleToHostAddress)
import Network.Socket.ByteString (recv, sendAll)
import Network.Wai (Application, responseLBS, responseStream)
import Network.Wai.Handler.Warp (testWithApplication)
import System.Mem (performMajorGC)
import UnliftIO (bracket, tryAny)

import Ecluse.Core.Fault.Http (typedTlsManagerSettings)
import Ecluse.Core.Server.Stream (pumpBody)

type Script = (ByteString -> IO ()) -> IO ()

runExpProbe :: IO ()
runExpProbe = do
    memory 500
    for_ [1400, 4096, 16384] $ \piece -> drip piece 40 0.1
    burst
    cut

-- A raw upstream that promises a length, then runs its script on every connection.
withUpstream :: Int -> Script -> (Int -> IO a) -> IO a
withUpstream promised script use = do
    (port, listener) <- bindRandomPortTCP "127.0.0.1"
    void . forkIO . forever $ do
        (conn, _) <- accept listener
        forkIO $ void (tryAny (recv conn 4096 >> sendAll conn ("HTTP/1.1 200 OK\r\nContent-Length: " <> show promised <> "\r\n\r\n") >> script (sendAll conn))) >> close conn
    use port <* close listener

relay :: Int -> Int -> IO Application
relay promised upstream = do
    -- Reads of 16 KiB, the largest piece a TLS record gives.
    manager <- newManager defaultManagerSettings{managerConnCount = 5000, managerResponseTimeout = responseTimeoutNone, managerRawConnection = ($ 16384) <$> rawConnectionModifySocketSize (const pass)}
    request <- parseRequest ("http://127.0.0.1:" <> show upstream <> "/")
    pure $ \_ respond -> withResponse request manager $ \response ->
        respond (responseStream status200 [(hContentLength, show promised)] (pumpBody (brRead (responseBody response))))

withClient :: Int -> (Socket -> IO a) -> IO a
withClient port = bracket (dial port Nothing) close

dial :: Int -> Maybe Int -> IO Socket
dial port buffer = do
    sock <- socket AF_INET Stream defaultProtocol
    for_ buffer (setSocketOption sock RecvBuffer)
    connect sock (SockAddrInet (fromIntegral port) (tupleToHostAddress (127, 0, 0, 1)))
    sendAll sock "GET / HTTP/1.1\r\nHost: x\r\n\r\n" $> sock

memory :: Int -> IO ()
memory clients = withUpstream promised (\send -> forever (send block)) $ \upstream ->
    testWithApplication (relay promised upstream) $ \port -> do
        before <- reading
        socks <- replicateM clients (dial port (Just 4096))
        threadDelay 8_000_000
        after <- reading
        let per f = show (fromIntegral (f after - f before) / fromIntegral clients / 1024 :: Double)
        say ("MEM clients " <> show clients <> " live_kib_each " <> per live <> " large_kib_each " <> per large <> " rts_kib_each " <> per held)
        traverse_ close socks
  where
    promised = 64 * 1024 * 1024
    block = BS.replicate 65536 0x61
    reading = performMajorGC >> gc <$> getRTSStats
    live, large, held :: GCDetails -> Integer
    live = fromIntegral . gcdetails_live_bytes
    large = fromIntegral . gcdetails_large_objects_bytes
    held = fromIntegral . gcdetails_mem_in_use_bytes

-- Pieces at a steady interval: how long each piece's last byte takes to reach the client.
drip :: Int -> Int -> Double -> IO ()
drip piece count gap = do
    sent <- newIORef []
    let script send = for_ [1 .. count] $ \n -> do
            now <- getMonotonicTime
            modifyIORef' sent ((n * piece, now) :)
            send (BS.replicate piece 0x61)
            threadDelay (round (gap * 1_000_000))
    withUpstream (piece * count) script $ \upstream -> testWithApplication (relay (piece * count) upstream) $ \port -> do
        arrivals <- withClient port (received (piece * count))
        departures <- reverse <$> readIORef sent
        let first' upTo = listToMaybe [at | (total, at) <- arrivals, total >= upTo]
            lags = [at - left | (upTo, left) <- departures, Just at <- [first' upTo]]
            longest = highest (zipWith (-) (drop 1 (map snd arrivals)) (map snd arrivals))
        say ("DRIP piece " <> show piece <> " every_ms " <> show (round (gap * 1000) :: Int) <> " mean_lag_ms " <> ms (sum lags / fromIntegral (max 1 (length lags))) <> " max_lag_ms " <> ms (highest (lags)) <> " longest_silence_ms " <> ms longest <> " first_lag_ms " <> ms (fromMaybe 0 (listToMaybe lags)))

-- 100 kB at once, three seconds of nothing, then the rest: what the client holds during the silence.
burst :: IO ()
burst = withUpstream 200_000 (\send -> send (BS.replicate 100_000 0x61) >> threadDelay 3_000_000 >> send (BS.replicate 100_000 0x61)) $ \upstream ->
    testWithApplication (relay 200_000 upstream) $ \port -> do
        started <- getMonotonicTime
        arrivals <- withClient port (received 200_000)
        say ("BURST sent 100000 client_had " <> show (highest ([total | (total, at) <- arrivals, at - started < 2.5])))

-- An upstream that ends short: what the client got before the relay cut it off.
cut :: IO ()
cut = withUpstream 200_000 (\send -> send (BS.replicate 100_000 0x61) >> threadDelay 500_000) $ \upstream ->
    testWithApplication (relay 200_000 upstream) $ \port -> do
        arrivals <- withClient port (received 200_000)
        say ("CUT sent 100000 client_got " <> show (highest (map fst arrivals)))

-- Body bytes so far with their arrival times, oldest first, to the promised length or the peer's close.
received :: Int -> Socket -> IO [(Int, Double)]
received wanted sock = opening ""
  where
    opening held = do
        chunk <- recv sock 65536
        let (_, rest) = BS.breakSubstring "\r\n\r\n" (held <> chunk)
        if BS.null chunk then pure [] else if BS.null rest then opening (held <> chunk) else body (BS.length rest - 4) []
    body total seen = do
        now <- getMonotonicTime
        let seen' = (total, now) : seen
        if total >= wanted
            then pure (reverse seen')
            else
                tryAny (recv sock 65536) >>= \case
                    Right chunk | not (BS.null chunk) -> body (total + BS.length chunk) seen'
                    _ -> pure (reverse seen')

ms :: Double -> Text
ms seconds = show (round (seconds * 1000) :: Int)

say :: Text -> IO ()
say line = do
    pump <- lookupEnv "EXP_PUMP"
    putTextLn ("@@PROBE " <> maybe "shipped" toText pump <> " | " <> line)

-- The largest of these, or zero with none.
highest :: (Ord a, Num a) => [a] -> a
highest = foldl' max 0

-- The body pieces the production client hands the pump, from real registries. Each address is read twice over one connection.
runExpSizes :: [String] -> IO ()
runExpSizes urls = do
    manager <- newManager typedTlsManagerSettings
    -- The load test's own artifact stub, plain, as the nightly runs dial it.
    testWithApplication (pure (\_ respond -> respond (responseLBS status200 [] (LBS.replicate 363520 0x61)))) $ \port ->
        readSizes manager ["http://127.0.0.1:" <> show port <> "/"]
    readSizes manager urls

readSizes :: Manager -> [String] -> IO ()
readSizes manager urls =
    for_ urls $ \url -> for_ ["fresh", "reused" :: Text] $ \connection -> do
        request <- parseRequest url
        outcome <- tryAny $ withResponse request manager $ \response -> do
            let pull seen = brRead (responseBody response) >>= \piece -> if BS.null piece then pure (reverse seen) else pull (BS.length piece : seen)
            pieces <- pull []
            let common = take 4 (sortOn (Down . snd) (Map.toList (Map.fromListWith (+) (map (,1 :: Int) pieces))))
            putTextLn ("@@SIZES " <> toText url <> " | " <> connection <> " | status " <> show (statusCode (responseStatus response)) <> " length " <> show (isJust (find ((== hContentLength) . fst) (responseHeaders response))) <> " bytes " <> show (sum pieces) <> " pieces " <> show (length pieces) <> " sends_shipped " <> show (sends pieces) <> " sends_copy " <> show (joined 16384 pieces) <> " sends_64k " <> show (joined 65536 pieces) <> " common " <> show common)
        either (\err -> putTextLn ("@@SIZES " <> toText url <> " failed " <> show err)) pure outcome
  where
    sends = \case
        [] -> 0
        _ : rest -> 1 + go 0 rest
    go :: Int -> [Int] -> Int
    go held = \case
        [] -> if held > 0 then 1 else 0
        size : rest
            | size > 8160 -> (if held > 0 then 2 else 1) + go 0 rest
            | held + size > 16384 -> 1 + go (held + size - 16384) rest
            | otherwise -> go (held + size) rest
    joined :: Int -> [Int] -> Int
    joined size pieces = 1 + (sum (drop 1 pieces) + size - 1) `div` size
