-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Cover for the realisation half of the worker ("Ecluse.Core.Worker.Realise"): which queue
operation each decided 'Ecluse.Core.Worker.JobOutcome' turns into, and the redelivery budget
that retires a message no dead-letter terminus captures. The decision half's cover lives in
"Ecluse.Core.Worker.JobSpec".
-}
module Ecluse.Core.Worker.RealiseSpec (spec) where

import Data.Text qualified as T
import Test.Hspec

import Ecluse.Core.Package (HashAlg (SRI), PackageName)
import Ecluse.Core.Queue (DeliveryBudget (DeliveryBudget), MirrorQueue (deliveryBudget), QueueMessage (msgReceipt, msgReceiveCount), Seconds (Seconds))
import Ecluse.Core.Registry (PublishError (PublishError), PublishFault (PublishRejected))
import Ecluse.Core.Registry.Metadata (VersionEvaluation (VersionPresent))
import Ecluse.Core.Telemetry.Metrics (MirrorResult (Discarded, Failed, Published))
import Ecluse.Core.Telemetry.Upstream qualified as PublicRead
import Ecluse.Core.Version (Version)
import Ecluse.Core.Worker (processBatch)
import Ecluse.Core.Worker.Types (WorkerRuntime (wrPublicControl))
import Ecluse.Test.Log (captureJsonLog)
import Ecluse.Test.Package (unsafeHash)
import Ecluse.Test.Port (noopWorkerMetricsPort, recordingWorkerMetricsPort)
import Ecluse.Test.Registry.Public (PublicFixture (..), newPublicFixture)
import Ecluse.Test.Rules (admitRule, denyRule)
import Ecluse.Test.Snapshot (versionDocOf)
import Ecluse.Test.Stub (allCaptured, stubBaseUrl, withStubHeaders)
import Ecluse.Worker.Support
import Network.HTTP.Types.Status (status429)

spec :: Spec
spec = do
    describe "processBatch -- retiring a decided job at the queue handle" $ do
        it "acks a policy-denied job, retiring it from the queue" $ do
            (queue, ackedReceipts) <- recordingAckQueue
            withRuntimeQueue queue (`recordingPublish` Right ()) (npmPolicies presentResolver [denyRule]) noopWorkerMetricsPort $ \runtime logRef -> do
                enqueue_ queue sampleMirrorJob
                messages <- receive_ queue
                runWM (sourceAt unreachableUrl runtime) (processBatch messages)
                published <- plDocuments <$> readIORef logRef
                published `shouldBe` []
                acked <- ackedReceipts
                acked `shouldBe` map msgReceipt messages

        it "dead-letters an over-cap artifact on the memory backend: metered, never published, routed to deadLetter not ack (issue #846)" $
            withUpstream $ \url -> do
                (queue, deadReceipts) <- recordingDeadLetterQueue
                (metricsPort, recordedMetrics) <- recordingWorkerMetricsPort
                withRuntimeQueue queue (`recordingPublish` Right ()) (withArtifactCap 8 admitPolicies) metricsPort $ \runtime logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    runWM (sourceAt url runtime) (processBatch messages)
                    published <- plDocuments <$> readIORef logRef
                    published `shouldBe` []
                    dead <- deadReceipts
                    dead `shouldBe` map msgReceipt messages
                    metered <- recordedMetrics
                    metered `shouldBe` [Failed]

        it "acks the skipped duplicate, retiring it from the queue" $ do
            (queue, ackedReceipts) <- recordingAckQueue
            withRuntimeQueue queue (\logRef -> mirrorListingPublish logRef (Right ()) [ver]) admitPolicies noopWorkerMetricsPort $ \runtime logRef -> do
                enqueue_ queue sampleMirrorJob
                messages <- receive_ queue
                runWM (sourceAt unreachableUrl runtime) (processBatch messages)
                published <- plDocuments <$> readIORef logRef
                published `shouldBe` []
                acked <- ackedReceipts
                acked `shouldBe` map msgReceipt messages

    describe "processBatch -- ack decisions at the queue handle" $ do
        it "leaves a cooling host's job unacked without another public send or publish" $
            withStubHeaders status429 [("Retry-After", "60")] "busy" $ \upstream -> do
                fixture <- newPublicFixture
                (queue, ackedReceipts) <- recordingAckQueue
                withRuntimeQueue queue (`recordingPublish` Right ()) admitPolicies noopWorkerMetricsPort $ \runtime logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    let controlled = sourceAt (stubBaseUrl upstream) runtime{wrPublicControl = pfControl fixture}
                    replicateM_ 2 (runWM controlled (processBatch messages))
                    ackedReceipts `shouldReturn` []
                    plDocuments <$> readIORef logRef `shouldReturn` []
                    length <$> allCaptured upstream `shouldReturn` 1
                    pfRequests fixture `shouldReturn` [("127.0.0.1", PublicRead.WorkerArtifact, PublicRead.ResponseStatus 429)]

        -- The memory backend cannot prove redelivery. LoopIntegrationSpec covers it against SQS.
        it "acks a successfully-mirrored job, retiring it from the queue" $
            withUpstream $ \url -> do
                (queue, ackedReceipts) <- recordingAckQueue
                withRuntimeQueue queue (`recordingPublish` Right ()) admitPolicies noopWorkerMetricsPort $ \runtime _logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    runWM (sourceAt url runtime) (processBatch messages)
                    acked <- ackedReceipts
                    acked `shouldBe` map msgReceipt messages

        it "does not ack a transiently-failed job (left for the backend to redeliver)" $
            withUpstream $ \url -> do
                (queue, ackedReceipts) <- recordingAckQueue
                withRuntimeQueue queue (`recordingPublish` Left (PublishRejected (PublishError "503"))) admitPolicies noopWorkerMetricsPort $ \runtime _logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    runWM (sourceAt url runtime) (processBatch messages)
                    -- The registry rejection is retryable, so the worker must not ack: over a
                    -- redelivering backend the un-acked message comes back ("retry is don't ack").
                    acked <- ackedReceipts
                    acked `shouldBe` []

        -- The terminal outcomes beside this one, a dead-letter and a discard, are what
        -- keep the error level worth alerting on.
        it "warns rather than errors when a job is left for redelivery, the routine retry" $
            withUpstream $ \url -> do
                (queue, _ackedReceipts) <- recordingAckQueue
                withRuntimeQueue queue (`recordingPublish` Left (PublishRejected (PublishError "503"))) admitPolicies noopWorkerMetricsPort $ \runtime _logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    logged <- snd <$> captureJsonLog (\logEnv -> runWMWith logEnv (sourceAt url runtime) (processBatch messages))
                    logged `shouldSatisfy` T.isInfixOf "\"sev\":\"Warning\""
                    logged `shouldSatisfy` T.isInfixOf "leaving mirror job un-acked for retry"
                    logged `shouldSatisfy` (not . T.isInfixOf "\"sev\":\"Error\"")

        it "acks a DROPPED job, retiring a tampered artifact rather than retrying it" $
            -- An integrity mismatch is non-retryable, because redelivery could never make the bytes
            -- match, so the worker acks rather than leaving the job to redeliver indefinitely.
            withUpstream $ \url -> do
                (queue, ackedReceipts) <- recordingAckQueue
                withRuntimeQueue queue (`recordingPublish` Right ()) (admitPoliciesWithDigests [unsafeHash SRI falseSri]) noopWorkerMetricsPort $ \runtime logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    runWM (sourceAt url runtime) (processBatch messages)
                    -- The worker published nothing (the mismatch refused the publish)...
                    published <- plDocuments <$> readIORef logRef
                    published `shouldBe` []
                    -- ...and it acked the job: retired at the handle.
                    acked <- ackedReceipts
                    acked `shouldBe` map msgReceipt messages
        it "acks a SOURCE-UNAVAILABLE job, logging the refusal at Error with its identity and counting it failed" $
            -- No redelivery can supply a version object the resolver does not carry, so the job is
            -- retired like a drop, under its own line so an operator can tell it from a deny.
            withUpstream $ \url -> do
                (queue, ackedReceipts) <- recordingAckQueue
                (metricsPort, recordedMetrics) <- recordingWorkerMetricsPort
                withRuntimeQueue queue (`recordingPublish` Right ()) (npmPolicies rawlessResolver [admitRule]) metricsPort $ \runtime logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    logged <- snd <$> captureJsonLog (\logEnv -> runWMWith logEnv (sourceAt url runtime) (processBatch messages))
                    published <- plDocuments <$> readIORef logRef
                    published `shouldBe` []
                    acked <- ackedReceipts
                    acked `shouldBe` map msgReceipt messages
                    logged `shouldSatisfy` T.isInfixOf "\"sev\":\"Error\""
                    logged `shouldSatisfy` T.isInfixOf "refusing to mirror without the source version object"
                    logged `shouldSatisfy` T.isInfixOf "thing@1.0.0"
                    logged `shouldSatisfy` (not . T.isInfixOf "dropping unrecoverable mirror job")
                    metered <- recordedMetrics
                    metered `shouldBe` [Failed]

    describe "processBatch -- a mirror target whose credential cannot be obtained" $
        it "counts every job of the batch as failed, says why, and leaves each to its lease" $
            withUpstream $ \url -> do
                (queue, ackedReceipts) <- recordingAckQueue
                (metricsPort, recordedMetrics) <- recordingWorkerMetricsPort
                withRuntimeQueue queue (`probeUncredentialedPublish` Right ()) admitPolicies metricsPort $ \runtime logRef -> do
                    replicateM_ 2 (enqueue_ queue sampleMirrorJob)
                    messages <- receive_ queue
                    length messages `shouldBe` 2
                    logged <- snd <$> captureJsonLog (\logEnv -> runWMWith logEnv (sourceAt url runtime) (processBatch messages))
                    recordedMetrics `shouldReturn` [Failed, Failed]
                    ackedReceipts `shouldReturn` []
                    plDocuments <$> readIORef logRef `shouldReturn` []
                    logged `shouldSatisfy` T.isInfixOf "the mirror target's credential could not be obtained: the mint was refused"
                    logged `shouldSatisfy` (not . T.isInfixOf "\"sev\":\"Error\"")

    describe "processBatch -- which leg a retry releases the message's visibility for" $ do
        it "releases a transiently-rejected publish, so its redelivery does not wait out the lease" $
            -- The publish already moved the bytes, so an immediate retry costs the same work
            -- twice at most. This is the one leg that resets the window.
            withUpstream $ \url -> do
                (queue, visibilityResets) <- recordingVisibilityQueue
                withRuntimeQueue queue (`recordingPublish` Left (PublishRejected (PublishError "503"))) admitPolicies noopWorkerMetricsPort $ \runtime _logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    runWM (sourceAt url runtime) (processBatch messages)
                    resets <- visibilityResets
                    resets `shouldBe` map ((,Seconds 0) . msgReceipt) messages

        it "leaves a transient artifact fetch to wait out its lease, resetting nothing" $ do
            -- Releasing here would spend the queue's whole redelivery budget in seconds during a
            -- two-minute upstream outage, where the remaining window is the natural backoff.
            (queue, visibilityResets) <- recordingVisibilityQueue
            withRuntimeQueue queue (`recordingPublish` Right ()) admitPolicies noopWorkerMetricsPort $ \runtime logRef -> do
                enqueue_ queue sampleMirrorJob
                messages <- receive_ queue
                runWM (sourceAt unreachableUrl runtime) (processBatch messages)
                published <- plDocuments <$> readIORef logRef
                published `shouldBe` []
                visibilityResets >>= (`shouldBe` [])

    describe "processBatch -- the redelivery budget, the terminus a queue without a DLQ has (issue #935)" $ do
        it "retires a delivery that has spent the budget, without ever running the job" $
            withUpstream $ \url -> do
                (metricsPort, readResults) <- recordingWorkerMetricsPort
                (base, ackedReceipts) <- recordingAckQueue
                let queue = base{deliveryBudget = DeliveryBudget 3}
                withRuntimeQueue queue (`recordingPublish` Right ()) admitPolicies metricsPort $ \runtime logRef -> do
                    enqueue_ queue sampleMirrorJob
                    [message] <- receive_ queue
                    runWM (sourceAt url runtime) (processBatch [message{msgReceiveCount = 3}])
                    -- The worker checks the budget before it runs the job, so it never
                    -- re-fetches the artifact and spares that repeated cost.
                    published <- plDocuments <$> readIORef logRef
                    published `shouldBe` []
                    -- The ack retires the delivery rather than let it cycle until the queue's
                    -- retention window drops it unseen...
                    acked <- ackedReceipts
                    acked `shouldBe` [msgReceipt message]
                    -- ...and it counts the delivery as a discard: the signal an operator
                    -- alerts on, distinct from an ordinary failure.
                    readResults >>= (`shouldBe` [Discarded])

        it "still runs the job on the delivery one below the budget" $
            withUpstream $ \url -> do
                (metricsPort, readResults) <- recordingWorkerMetricsPort
                (base, ackedReceipts) <- recordingAckQueue
                let queue = base{deliveryBudget = DeliveryBudget 3}
                withRuntimeQueue queue (`recordingPublish` Right ()) admitPolicies metricsPort $ \runtime logRef -> do
                    enqueue_ queue sampleMirrorJob
                    [message] <- receive_ queue
                    runWM (sourceAt url runtime) (processBatch [message{msgReceiveCount = 2}])
                    -- The worker mirrors the job and acks it on success.
                    published <- plDocuments <$> readIORef logRef
                    length published `shouldBe` 1
                    acked <- ackedReceipts
                    acked `shouldBe` [msgReceipt message]
                    readResults >>= (`shouldBe` [Published])

    describe "the worker metrics port" $ do
        it "records a Published result for a successfully-mirrored job, through the port" $
            -- Asserts the worker classified the terminal outcome and recorded it through the
            -- recording 'WorkerMetricsPort', which proves the port is wired.
            withUpstream $ \url -> do
                (metricsPort, readResults) <- recordingWorkerMetricsPort
                withRuntimeWith metricsPort (Right ()) $ \runtime queue _logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    runWM (sourceAt url runtime) (processBatch messages)
                    readResults >>= (`shouldBe` [Published])

        it "records a Failed result for a tampered job, through the port" $
            withUpstream $ \url -> do
                (metricsPort, readResults) <- recordingWorkerMetricsPort
                withRuntimePolicies (admitPoliciesWithDigests [unsafeHash SRI falseSri]) metricsPort (Right ()) $ \runtime queue _logRef -> do
                    enqueue_ queue sampleMirrorJob
                    messages <- receive_ queue
                    runWM (sourceAt url runtime) (processBatch messages)
                    readResults >>= (`shouldBe` [Failed])

-- A resolver whose present verdict carries the details alone, with no source version object.
rawlessResolver :: PackageName -> Version -> IO VersionEvaluation
rawlessResolver name version = pure (VersionPresent (versionDocOf (sampleDetails name version)) Nothing)
