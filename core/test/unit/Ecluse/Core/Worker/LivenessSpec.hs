-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Core.Worker.LivenessSpec (spec) where

import Data.Time (addUTCTime, getCurrentTime)
import Test.Hspec
import UnliftIO (timeout)

import Ecluse.Core.Queue (MirrorQueue (ack))
import Ecluse.Core.Worker (
    Liveness (Liveness, liveHealthy, liveLastPoll),
    alwaysLive,
    heartbeatHealthy,
    heartbeatLimit,
    heartbeatLivenessNow,
    lastPoll,
    newWorkerHeartbeat,
    processBatch,
    recordPoll,
    workerHeartbeatSpread,
    workerHeartbeatStaleAfter,
    workerJobStepAllowance,
    workerLoop,
    wrHeartbeat,
 )
import Ecluse.Core.Worker.Liveness (newWorkerHeartbeatWith)
import Ecluse.Test.Port (noopWorkerMetricsPort)
import Ecluse.Test.Queue (newTestMemoryQueue)
import Ecluse.Test.Support (newTestClock)
import Ecluse.Worker.Support

spec :: Spec
spec = do
    describe "heartbeat" $ do
        it "advances the last-successful-poll once the loop has polled the queue" $
            withRuntime (Right ()) $ \runtime _queue _logRef -> do
                pollBefore <- lastPoll (wrHeartbeat runtime)
                pollBefore `shouldBe` Nothing
                _ <- timeout 200000 (runWM runtime (workerLoop testSupervision))
                pollAfter <- lastPoll (wrHeartbeat runtime)
                pollAfter `shouldSatisfy` isJust

        it "advances the heartbeat after each job in a batch, so a long batch cannot starve /livez" $
            withUpstream $ \url -> do
                heartbeat <- newWorkerHeartbeat
                seen <- newIORef []
                logRef <- newIORef emptyPublishLog
                baseQueue <- newTestMemoryQueue
                let queue =
                        baseQueue
                            { ack = \receipt -> do
                                lastPoll heartbeat >>= \snap -> modifyIORef' seen (snap :)
                                ack baseQueue receipt
                            }
                    publish = recordingPublish logRef (Right ())
                withWiredRuntimeHeartbeat heartbeat queue (withPublish publish admitPolicies) noopWorkerMetricsPort $ \runtime -> do
                    traverse_ (enqueue_ queue) (replicate 3 sampleMirrorJob)
                    messages <- receive_ queue
                    length messages `shouldBe` 3
                    runWM (sourceAt url runtime) (processBatch messages)
                    snapshots <- reverse <$> readIORef seen
                    length snapshots `shouldBe` 3
                    drop 1 snapshots `shouldSatisfy` all isJust
                    let advanced = catMaybes snapshots
                    length advanced `shouldSatisfy` (>= 2)
                    and (zipWith (<) advanced (drop 1 advanced)) `shouldBe` True
                    finished <- lastPoll heartbeat
                    finished `shouldSatisfy` (\latest -> all (< latest) snapshots)
                    length . plDocuments <$> readIORef logRef `shouldReturn` 1
    describe "heartbeatHealthy (the /livez staleness rule)" $ do
        it "is healthy at the startup deadline before the first poll" $
            heartbeatHealthy workerHeartbeatStaleAfter (addUTCTime workerHeartbeatStaleAfter epoch) epoch Nothing `shouldBe` True

        it "is unhealthy after the startup deadline before the first poll" $
            heartbeatHealthy workerHeartbeatStaleAfter (addUTCTime (workerHeartbeatStaleAfter + 1) epoch) epoch Nothing `shouldBe` False

        it "is healthy for a poll within the staleness window" $
            heartbeatHealthy workerHeartbeatStaleAfter (addUTCTime 10 epoch) epoch (Just epoch) `shouldBe` True

        it "is unhealthy once the last poll is staler than the threshold" $
            heartbeatHealthy workerHeartbeatStaleAfter (addUTCTime (workerHeartbeatStaleAfter + 1) epoch) epoch (Just epoch)
                `shouldBe` False
    describe "heartbeatLivenessNow (the verdict a running loop's probe renders)" $ do
        it "expires startup after failed receives without inventing successful progress" $ do
            (clock, setClock) <- newTestClock epoch
            heartbeat <- newWorkerHeartbeatWith clock 0
            calls <- newIORef (0 :: Int)
            queue <- faultingReceiveQueue calls
            withWiredRuntimeHeartbeat heartbeat queue admitPolicies noopWorkerMetricsPort $ \runtime -> do
                _ <- timeout 200000 (runWM runtime (workerLoop testSupervision))
                readIORef calls >>= (`shouldSatisfy` (> 0))
            let deadline = addUTCTime workerHeartbeatStaleAfter epoch
            setClock deadline
            heartbeatLivenessNow heartbeat `shouldReturn` alwaysLive
            setClock (addUTCTime 1 deadline)
            heartbeatLivenessNow heartbeat `shouldReturn` Liveness False Nothing
            lastPoll heartbeat `shouldReturn` Nothing

        it "recovers after expired startup and measures later stalls from successful progress" $ do
            (clock, setClock) <- newTestClock epoch
            heartbeat <- newWorkerHeartbeatWith clock 0
            let recoveredAt = addUTCTime (workerHeartbeatStaleAfter + 1) epoch
            setClock recoveredAt
            heartbeatLivenessNow heartbeat `shouldReturn` Liveness False Nothing
            clock >>= recordPoll heartbeat
            heartbeatLivenessNow heartbeat `shouldReturn` Liveness True (Just recoveredAt)
            setClock (addUTCTime workerHeartbeatStaleAfter recoveredAt)
            heartbeatLivenessNow heartbeat `shouldReturn` Liveness True (Just recoveredAt)
            setClock (addUTCTime (workerHeartbeatStaleAfter + 1) recoveredAt)
            heartbeatLivenessNow heartbeat `shouldReturn` Liveness False (Just recoveredAt)

        it "gives a process its own spread on top of the shared allowance" $ do
            (clock, setClock) <- newTestClock epoch
            heartbeat <- newWorkerHeartbeatWith clock 120
            let deadline = addUTCTime (workerHeartbeatStaleAfter + 120) epoch
            setClock deadline
            liveHealthy <$> heartbeatLivenessNow heartbeat `shouldReturn` True
            setClock (addUTCTime 1 deadline)
            liveHealthy <$> heartbeatLivenessNow heartbeat `shouldReturn` False

        it "draws each spread within its bound, and not the same one every time" $ do
            limits <- replicateM 50 (heartbeatLimit <$> newWorkerHeartbeat)
            limits `shouldSatisfy` all (\limit -> limit >= 660 && limit <= 960)
            length (ordNub limits) `shouldSatisfy` (> 10)

        it "reports the poll instant beside the verdict, so a probe can show staleness" $ do
            heartbeat <- newWorkerHeartbeat
            now <- getCurrentTime
            recordPoll heartbeat now
            liveness <- heartbeatLivenessNow heartbeat
            liveness `shouldBe` Liveness{liveHealthy = True, liveLastPoll = Just now}

        it "is healthy with no poll recorded, reporting no instant" $ do
            liveness <- newWorkerHeartbeat >>= heartbeatLivenessNow
            liveness `shouldBe` alwaysLive

        it "is unhealthy once the recorded poll is staler than the threshold" $ do
            heartbeat <- newWorkerHeartbeat
            now <- getCurrentTime
            let stale = addUTCTime (negate (workerHeartbeatStaleAfter + workerHeartbeatSpread + 60)) now
            recordPoll heartbeat stale
            liveness <- heartbeatLivenessNow heartbeat
            liveness `shouldBe` Liveness{liveHealthy = False, liveLastPoll = Just stale}

    describe "alwaysLive (the verdict of a process running no loop)" $
        it "is live with no poll to report, so a serve-only pod is never killed for a worker" $
            alwaysLive `shouldBe` Liveness{liveHealthy = True, liveLastPoll = Nothing}

    describe "workerHeartbeatStaleAfter -- the staleness budget covers one job's worst case" $ do
        it "exceeds a fetch and a publish of the maximum artifact (each one job-step allowance)" $
            workerHeartbeatStaleAfter `shouldSatisfy` (> 2 * workerJobStepAllowance)

        it "is the shipped eleven minutes, which renewing a receipt's visibility never extends" $
            -- Renewal holds the queue's receipt, never the liveness budget: a worker that stops
            -- making progress still restarts on the same allowance it always had.
            workerHeartbeatStaleAfter `shouldBe` 660
