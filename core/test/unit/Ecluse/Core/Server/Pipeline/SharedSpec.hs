-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Metadata admission queues full-room requests and preserves refusal headers without closing connections.
module Ecluse.Core.Server.Pipeline.SharedSpec (spec) where

import GHC.Clock (getMonotonicTime)
import GHC.Conc (BlockReason (BlockedOnSTM), ThreadStatus (ThreadBlocked), threadStatus)
import Network.HTTP.Types (ResponseHeaders)
import Test.Hspec
import UnliftIO (async, asyncThreadId, cancel, timeout, wait, withAsync)
import UnliftIO.Concurrent (threadDelay)

import Ecluse.Core.Deadline (Deadlines, newDeadlines)
import Ecluse.Core.Server.Admission (ServeAdmission, newServeAdmissionTuned, serveAdmissionLine, withOverflow, withServeAdmission)
import Ecluse.Core.Server.Admission.Meter (MeterSettings (..), meterLine, meterSnapshot, newMemoryMeter, withMemoryEntry)
import Ecluse.Core.Server.Admission.Overflow (Attempt (Entered), Overflow, Waited (Placed, QueueFull), awaitPlace, newOverflowTuned, overflowWaiting, signalLine)
import Ecluse.Core.Server.Admission.Types (MeterSnapshot (snChargedBytes, snWaiting))
import Ecluse.Core.Server.Context (ServeRuntime (srMemoryMeter))
import Ecluse.Core.Server.Pipeline.Shared (hRetryAfter, withListingAdmission, withMetadataAdmission)
import Ecluse.Core.Telemetry.Record (MetricsPort (..))
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Poll (awaitUntil)
import Ecluse.Test.Port (noopMetricsPort)
import Ecluse.Test.Server.Handler (testServeRuntimeWith)

-- One slot and no waiting room, so a second request finds the room full at once.
oneSlot :: Deadlines -> IO ServeAdmission
oneSlot deadlines = newServeAdmissionTuned deadlines 1 0 0

-- A request through metadata admission: the headers its shed got, or what its answer saw.
request :: ServeRuntime -> IO Text -> IO (Either ResponseHeaders Text)
request runtime work = withMetadataAdmission runtime (pure . Left) (const work) (pure . Right)

-- Start a request that holds the one slot until the returned action lets it finish.
holdSlot :: ServeRuntime -> IO (IO (Either ResponseHeaders Text))
holdSlot runtime = do
    entered <- newEmptyMVar
    release <- newEmptyMVar
    holder <- async (request runtime (putMVar entered () >> takeMVar release $> "holder"))
    takeMVar entered
    pure (putMVar release () >> wait holder)

awaitQueued :: Overflow -> IO ()
awaitQueued overflow = overflowWaiting overflow >>= \waiting -> when (waiting < 1) (threadDelay 1_000 >> awaitQueued overflow)

spec :: Spec
spec = around_ (timeout 10_000_000 >=> (`shouldBe` Just ())) $ describe "withMetadataAdmission" $ do
    it "queues without a charge or slot and wakes on a freed slot without a sweeper" $ do
        deadlines <- newDeadlines
        overflow <- newOverflowTuned deadlines 8 5_000_000
        admission <- (`withOverflow` overflow) <$> oneSlot deadlines
        runtime <- testServeRuntimeWith deadlines admission noopMetricsPort
        finishHolder <- holdSlot runtime
        holderCharge <- snChargedBytes <$> meterSnapshot (srMemoryMeter runtime)
        queued <- async (request runtime (pure "queued"))
        awaitQueued overflow
        -- The queued request holds no entry step, so the meter still holds the holder's alone.
        snChargedBytes <$> meterSnapshot (srMemoryMeter runtime) `shouldReturn` holderCharge
        finishHolder `shouldReturn` Right "holder"
        wait queued `shouldReturn` Right "queued"
        overflowWaiting overflow `shouldReturn` 0

    it "refuses at once with Retry-After alone past the queue's cap" $
        withSweeper $ \deadlines -> do
            overflow <- newOverflowTuned deadlines 0 5_000_000
            admission <- (`withOverflow` overflow) <$> oneSlot deadlines
            runtime <- testServeRuntimeWith deadlines admission noopMetricsPort
            finishHolder <- holdSlot runtime
            started <- getMonotonicTime
            refused <- request runtime (pure "never")
            elapsed <- subtract started <$> getMonotonicTime
            refused `shouldBe` Left [(hRetryAfter, "1")]
            elapsed `shouldSatisfy` (< 0.1)
            finishHolder `shouldReturn` Right "holder"

    it "refuses with Retry-After alone once the queue's wait runs out" $
        withSweeper $ \deadlines -> do
            overflow <- newOverflowTuned deadlines 8 200_000
            admission <- (`withOverflow` overflow) <$> oneSlot deadlines
            runtime <- testServeRuntimeWith deadlines admission noopMetricsPort
            finishHolder <- holdSlot runtime
            started <- getMonotonicTime
            refused <- request runtime (pure "never")
            elapsed <- subtract started <$> getMonotonicTime
            refused `shouldBe` Left [(hRetryAfter, "1")]
            elapsed `shouldSatisfy` (>= 0.2)
            finishHolder `shouldReturn` Right "holder"

    it "refuses a full room at once with Retry-After alone when no queue is on" $
        withSweeper $ \deadlines -> do
            runtime <- (\admission -> testServeRuntimeWith deadlines admission noopMetricsPort) =<< oneSlot deadlines
            finishHolder <- holdSlot runtime
            started <- getMonotonicTime
            refused <- request runtime (pure "never")
            elapsed <- subtract started <$> getMonotonicTime
            refused `shouldBe` Left [(hRetryAfter, "1")]
            elapsed `shouldSatisfy` (< 0.1)
            finishHolder `shouldReturn` Right "holder"

    it "records no memory shed after recovery on a sweeper tick" $
        withSweeper $ \deadlines -> do
            overflow <- newOverflowTuned deadlines 8 5_000_000
            admission <- (`withOverflow` overflow) <$> oneSlot deadlines
            memoryShed <- newIORef (0 :: Int)
            let metrics = noopMetricsPort{mpMemoryAdmissionShed = modifyIORef' memoryShed (+ 1)}
            original <- testServeRuntimeWith deadlines admission metrics
            meter <- newMemoryMeter deadlines (MeterSettings 1 1 0 1_000_000)
            let runtime = original{srMemoryMeter = meter}
            finishHolder <- holdSlot runtime
            queued <- async (request runtime (pure "queued"))
            awaitQueued overflow
            snChargedBytes <$> meterSnapshot meter `shouldReturn` 1
            readIORef memoryShed `shouldReturn` 0
            finishHolder `shouldReturn` Right "holder"
            wait queued `shouldReturn` Right "queued"
            readIORef memoryShed `shouldReturn` 0
            overflowWaiting overflow `shouldReturn` 0

    it "counts a memory room expiry once without a sweeper" $ do
        deadlines <- newDeadlines
        overflow <- newOverflowTuned deadlines 8 5_000_000
        admission <- (`withOverflow` overflow) <$> oneSlot deadlines
        memoryShed <- newIORef (0 :: Int)
        let metrics = noopMetricsPort{mpMemoryAdmissionShed = modifyIORef' memoryShed (+ 1)}
        original <- testServeRuntimeWith deadlines admission metrics
        meter <- newMemoryMeter deadlines (MeterSettings 1 1 1 0)
        let runtime = original{srMemoryMeter = meter}
        finishHolder <- holdSlot runtime
        -- Zero wait pins a room expiry and its final memory refusal without a sweep.
        request runtime (pure "never") `shouldReturn` Left [(hRetryAfter, "1")]
        readIORef memoryShed `shouldReturn` 1
        finishHolder `shouldReturn` Right "holder"

    it "records one final memory shed after repeated overflow retries" $
        withSweeper $ \deadlines -> do
            overflow <- newOverflowTuned deadlines 8 250_000
            admission <- (`withOverflow` overflow) <$> oneSlot deadlines
            memoryShed <- newIORef (0 :: Int)
            let metrics = noopMetricsPort{mpMemoryAdmissionShed = modifyIORef' memoryShed (+ 1)}
            original <- testServeRuntimeWith deadlines admission metrics
            meter <- newMemoryMeter deadlines (MeterSettings 1 1 0 0)
            let runtime = original{srMemoryMeter = meter}
            finishHolder <- holdSlot runtime
            request runtime (pure "never") `shouldReturn` Left [(hRetryAfter, "1")]
            readIORef memoryShed `shouldReturn` 1
            finishHolder `shouldReturn` Right "holder"

    it "wakes the memory line when a room waiter cancels without a sweeper" $ do
        deadlines <- newDeadlines
        overflow <- newOverflowTuned deadlines 8 5_000_000
        meter <- newMemoryMeter deadlines (MeterSettings 1 1 1 5_000_000)
        release <- newEmptyMVar
        entered <- newEmptyMVar
        withAsync (withMemoryEntry noopMetricsPort meter (\_ -> putMVar entered () >> takeMVar release)) $ \_ -> do
            takeMVar entered
            withAsync (withMemoryEntry noopMetricsPort meter (\_ -> pure ())) $ \room -> do
                awaitUntil 1_000_000 1_000 ((== 1) . snWaiting <$> meterSnapshot meter) `shouldReturn` True
                withAsync (awaitPlace noopMetricsPort overflow (meterLine meter) (pure (Entered ()))) $ \queued -> do
                    awaitQueued overflow
                    cancel room
                    wait queued >>= \case
                        Placed () -> pass
                        _ -> expectationFailure "memory room departure did not wake overflow"

    it "wakes the serve line when a room waiter cancels without a sweeper" $ do
        deadlines <- newDeadlines
        overflow <- newOverflowTuned deadlines 8 5_000_000
        admission <- newServeAdmissionTuned deadlines 1 1 5_000_000
        runtime <- testServeRuntimeWith deadlines admission noopMetricsPort
        finishHolder <- holdSlot runtime
        room <- async (withServeAdmission noopMetricsPort admission (pure ()))
        awaitUntil 1_000_000 1_000 ((== ThreadBlocked BlockedOnSTM) <$> threadStatus (asyncThreadId room)) `shouldReturn` True
        withAsync (awaitPlace noopMetricsPort overflow (serveAdmissionLine admission) (pure (Entered ()))) $ \queued -> do
            awaitQueued overflow
            cancel room
            wait queued >>= \case
                Placed () -> pass
                _ -> expectationFailure "serve room departure did not wake overflow"
        finishHolder `shouldReturn` Right "holder"

    it "counts a serve-slot shed, and no memory shed, when the slot room's wait runs out" $ do
        deadlines <- newDeadlines
        admission <- newServeAdmissionTuned deadlines 1 1 0
        memoryShed <- newIORef (0 :: Int)
        serveShed <- newIORef (0 :: Int)
        let metrics = noopMetricsPort{mpMemoryAdmissionShed = modifyIORef' memoryShed (+ 1), mpServeAdmissionShed = modifyIORef' serveShed (+ 1)}
        runtime <- testServeRuntimeWith deadlines admission metrics
        finishHolder <- holdSlot runtime
        request runtime (pure "never") `shouldReturn` Left [(hRetryAfter, "1")]
        readIORef serveShed `shouldReturn` 1
        readIORef memoryShed `shouldReturn` 0
        finishHolder `shouldReturn` Right "holder"

    it "counts a serve-slot shed, not a memory shed, when a retry later finds the serve gate full" $
        withSweeper $ \deadlines -> do
            overflow <- newOverflowTuned deadlines 8 350_000
            admission <- (`withOverflow` overflow) <$> oneSlot deadlines
            memoryShed <- newIORef (0 :: Int)
            serveShed <- newIORef (0 :: Int)
            let metrics = noopMetricsPort{mpMemoryAdmissionShed = modifyIORef' memoryShed (+ 1), mpServeAdmissionShed = modifyIORef' serveShed (+ 1)}
            original <- testServeRuntimeWith deadlines admission metrics
            meter <- newMemoryMeter deadlines (MeterSettings 1 1 0 0)
            let runtime = original{srMemoryMeter = meter}
            memoryEntered <- newEmptyMVar
            memoryRelease <- newEmptyMVar
            serveEntered <- newEmptyMVar
            serveRelease <- newEmptyMVar
            withAsync (withMemoryEntry noopMetricsPort meter (\_ -> putMVar memoryEntered () >> takeMVar memoryRelease)) $ \memoryHolder -> do
                takeMVar memoryEntered
                withAsync (withServeAdmission noopMetricsPort admission (putMVar serveEntered () >> takeMVar serveRelease)) $ \_ -> do
                    takeMVar serveEntered
                    queued <- async (request runtime (pure "never"))
                    awaitQueued overflow
                    putMVar memoryRelease ()
                    wait memoryHolder `shouldReturn` Right ()
                    wait queued `shouldReturn` Left [(hRetryAfter, "1")]
                    readIORef memoryShed `shouldReturn` 0
                    readIORef serveShed `shouldReturn` 1

    for_ [("completes", False), ("is cancelled", True)] $ \(ending, cancelled) ->
        it ("keeps a queued listing's charge and reservation until its write " <> ending) $ do
            deadlines <- newDeadlines
            overflow <- newOverflowTuned deadlines 1 5_000_000
            admission <- (`withOverflow` overflow) <$> oneSlot deadlines
            runtime <- testServeRuntimeWith deadlines admission noopMetricsPort
            finishHolder <- holdSlot runtime
            writing <- newEmptyMVar
            releaseWrite <- newEmptyMVar
            let line = serveAdmissionLine admission
                write body = putMVar writing () >> takeMVar releaseWrite $> Right body
            withAsync (withListingAdmission runtime (pure . Left) (const (pure ("listing" :: Text))) write) $ \listing -> do
                awaitQueued overflow
                finishHolder `shouldReturn` Right "holder"
                takeMVar writing
                overflowWaiting overflow `shouldReturn` 0
                meterSnapshot (srMemoryMeter runtime) >>= (`shouldSatisfy` (> 0)) . snChargedBytes
                withServeAdmission noopMetricsPort admission (pure ()) `shouldReturn` Right ()
                awaitPlace noopMetricsPort overflow line (pure (Entered ())) >>= \case
                    QueueFull _ -> pass
                    _ -> expectationFailure "the listing released its overflow reservation during the write"
                if cancelled
                    then cancel listing
                    else do
                        putMVar releaseWrite ()
                        wait listing `shouldReturn` Right "listing"
            snChargedBytes <$> meterSnapshot (srMemoryMeter runtime) `shouldReturn` 0
            withAsync (awaitPlace noopMetricsPort overflow line (pure (Entered ()))) $ \queued -> do
                awaitQueued overflow
                atomically (signalLine line)
                wait queued >>= \case
                    Placed () -> pass
                    _ -> expectationFailure "the listing did not release its overflow reservation"
