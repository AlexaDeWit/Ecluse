-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Shared worker fixture lifetimes, completion controls and measured job intervals.
module Ecluse.BenchLoad.Worker (
    NativeWorker (..),
    WorkerEnvironment (..),
    bootNativeWorker,
    runWorkerLoad,
) where

import Data.Map.Strict qualified as Map
import Data.Text.IO qualified as TIO
import Data.Time (nominalDay)
import GHC.Clock (getMonotonicTime)
import Katip (LogEnv)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.Wai (Application)
import Network.Wai.Handler.Warp (testWithApplication)

import Ecluse.BenchLoad.Error (benchFail)
import Ecluse.BenchLoad.Harness (Driver (DriveInProcess), LoadKnobs (lkDurationSeconds), Target (Target))
import Ecluse.Core.Ecosystem (ecosystemName)
import Ecluse.Core.Package (infoVersions, pkgArtifacts, pkgEcosystem)
import Ecluse.Core.Queue (MirrorJob (..), MirrorQueue (..), QueueMessage)
import Ecluse.Core.Queue.Memory (defaultMemoryQueueConfig, newBoundedInMemoryQueue)
import Ecluse.Core.Registry.Exchange.Types (ExchangeClient)
import Ecluse.Core.Registry.Origin (OriginFor, Public, anonymousOrigin, controlPublicOrigin)
import Ecluse.Core.Registry.Public (newPublicControl)
import Ecluse.Core.Registry.Publish (MirrorPublish (mpProbeInventory))
import Ecluse.Core.Registry.Request (mkBaseRequest)
import Ecluse.Core.Rules (PreparedRule)
import Ecluse.Core.Rules qualified as Rules
import Ecluse.Core.Rules.Types (Rule (AllowIfOlderThan))
import Ecluse.Core.Security (defaultLimits)
import Ecluse.Core.Security.Egress (RegistryUrl)
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Admission.Meter (MemoryMeter, charge, newChargeRegion, withMemoryEntry)
import Ecluse.Core.Telemetry.Metrics (MirrorResult (Published))
import Ecluse.Core.Telemetry.Record (WorkerMetricsPort (wmpMirrorJobProcessed))
import Ecluse.Core.Telemetry.Upstream (PublicReadKind (WorkerMetadata))
import Ecluse.Core.Version (renderVersion)
import Ecluse.Core.Worker (JobOutcome (Retried), WorkerPolicy (wpPublish), WorkerRuntime (..), newWorkerHeartbeat, processBatch, processJob, runWorkerM)
import Ecluse.Core.Worker.Types (WorkerAdmission (..), WorkerBudget (..))
import Ecluse.Test.Deadline (withExchangeClient)
import Ecluse.Test.Log (newTestLogEnv)
import Ecluse.Test.Port (noopMetricsPort, noopWorkerMetricsPort, passthroughWorkerTracingPort)
import Ecluse.Test.Rules (atDefaultPrecedence, inertRuleDeps)
import Ecluse.Test.Support (expectRight, testMemoryMeter)
import Ecluse.Test.Wai (localhost)

-- | Native providers retain their own archive expectations, upload roots and request assertions.
data NativeWorker = NativeWorker
    { nwSourceApp :: Application
    , nwTargetApp :: Application
    , nwPolicy :: WorkerEnvironment -> IO WorkerPolicy
    , nwJob :: MirrorJob
    , nwExpectedFiles :: Int
    -- ^ Independent whole-version membership, never derived from a production inventory.
    , nwReset :: IO ()
    , nwRejectUpload :: Bool -> IO ()
    , nwUploadAttempts :: IO Int
    , nwRemoveTrigger :: IO ()
    , nwMissingArtifact :: Text
    -- ^ Native artifact noun for the missing-trigger diagnostic.
    , nwVerifyCopy :: Int -> Int -> IO ()
    -- ^ Check exact native bytes and requests with the observed publication and acknowledgement counts.
    }

-- | The policy receives controlled source reads and admission under the active memory meter.
data WorkerEnvironment = WorkerEnvironment
    { weClient :: ExchangeClient
    , weSourceOrigin :: OriginFor Public
    , weTargetReadRoot :: RegistryUrl
    -- ^ The native provider chooses its upload root separately.
    , weAdmission :: WorkerAdmission
    , weRules :: [PreparedRule]
    }

-- | Own all fixture services and preflight controls before exposing the measured in-process driver.
bootNativeWorker :: LoadKnobs -> NativeWorker -> (Target -> IO a) -> IO a
bootNativeWorker knobs native use =
    testWithApplication (pure (nwSourceApp native)) $ \sourcePort ->
        testWithApplication (pure (nwTargetApp native)) $ \targetPort ->
            withExchangeClient (newManager defaultManagerSettings) $ \client -> do
                publicControl <- newPublicControl (\_ _ _ -> pass) (\_ _ -> pass)
                meter <- testMemoryMeter
                rules <- Rules.prepare inertRuleDeps [atDefaultPrecedence (AllowIfOlderThan (7 * nominalDay))]
                let sourceOrigin = controlPublicOrigin publicControl (Just WorkerMetadata) (anonymousOrigin defaultLimits client (mkBaseRequest (loopbackRegistryUrl (localhost sourcePort))))
                    environment = WorkerEnvironment client sourceOrigin (loopbackRegistryUrl (localhost targetPort)) (WorkerAdmission (admittedBy meter)) rules
                policy <- nwPolicy native environment
                successes <- newIORef (0 :: Int)
                acknowledgements <- newIORef (0 :: Int)
                queue <- newBoundedInMemoryQueue (defaultMemoryQueueConfig 16) (\n -> benchFail (workerLabel native <> " queue dropped a job: " <> show n))
                heartbeat <- newWorkerHeartbeat
                logEnv <- newTestLogEnv
                let recordingQueue = queue{ack = ack queue >=> traverse (\() -> modifyIORef' acknowledgements (+ 1))}
                    metrics = noopWorkerMetricsPort{wmpMirrorJobProcessed = \result -> when (result == Published) (modifyIORef' successes (+ 1))}
                    runtime =
                        WorkerRuntime
                            { wrQueue = recordingQueue
                            , wrClient = client
                            , wrPublicControl = publicControl
                            , wrHeartbeat = heartbeat
                            , wrMetrics = metrics
                            , wrTracing = passthroughWorkerTracingPort
                            , wrInjectTraceContext = id
                            , wrPolicies = Map.singleton (pkgEcosystem (jobPackage (nwJob native))) policy
                            }
                    prepareBatch = do
                        nwReset native
                        writeIORef successes 0
                        writeIORef acknowledgements 0
                        enqueue recordingQueue (nwJob native) >>= expectRight
                        messages <- receive recordingQueue >>= expectRight
                        unless (length messages == 1) (benchFail (workerLabel native <> " did not receive exactly one version trigger"))
                        pure messages
                    runBatch = runWorkerM logEnv mempty runtime . processBatch
                    verifyBatch _ = do
                        published <- readIORef successes
                        acked <- readIORef acknowledgements
                        nwVerifyCopy native published acked
                preflight native logEnv runtime (wpPublish policy) prepareBatch runBatch verifyBatch
                let measured = do
                        latencies <- runWorkerLoad knobs prepareBatch runBatch verifyBatch
                        TIO.hPutStrLn stderr (workerPrefix native <> "-completed-jobs " <> show (length latencies) <> " files-per-job " <> show (nwExpectedFiles native))
                        pure latencies
                use (Target Nothing (DriveInProcess measured))

workerLabel :: NativeWorker -> Text
workerLabel native = show (pkgEcosystem (jobPackage (nwJob native))) <> " worker"

workerPrefix :: NativeWorker -> Text
workerPrefix native = ecosystemName (pkgEcosystem (jobPackage (nwJob native))) <> "-worker"

preflight :: NativeWorker -> LogEnv -> WorkerRuntime -> MirrorPublish -> IO [QueueMessage] -> ([QueueMessage] -> IO ()) -> ([QueueMessage] -> IO ()) -> IO ()
preflight native logEnv runtime publish prepareBatch runBatch verifyBatch = do
    nwRejectUpload native True
    failed <- runWorkerM logEnv mempty runtime (processJob (nwJob native))
    case failed of
        Retried{} -> pass
        _ -> benchFail (workerLabel native <> " preflight accepted a rejected upload: " <> show failed)
    attempts <- nwUploadAttempts native
    unless (attempts > 0) (benchFail (workerLabel native <> " negative preflight never reached a native upload"))
    incomplete <- complete native publish
    when incomplete (benchFail (workerLabel native <> " completed a rejected upload"))
    nwRejectUpload native False
    messages <- prepareBatch
    runBatch messages
    verifyBatch messages
    copied <- complete native publish
    unless copied (benchFail (workerLabel native <> " preflight lacked a whole-version copy"))
    nwRemoveTrigger native
    missing <- complete native publish
    when missing (benchFail (workerLabel native <> " preflight accepted a missing " <> nwMissingArtifact native))
    TIO.hPutStrLn stderr (workerPrefix native <> "-preflight rejected-upload=incomplete full-copy=complete missing-" <> nwMissingArtifact native <> "=incomplete")

-- The target lists every file the fixture expects of the release.
complete :: NativeWorker -> MirrorPublish -> IO Bool
complete native publish = do
    let job = nwJob native
    target <- mpProbeInventory publish Nothing (jobPackage job) >>= expectRight
    pure (maybe 0 (length . pkgArtifacts) (Map.lookup (renderVersion (jobVersion job)) (infoVersions target)) == nwExpectedFiles native)

-- Fixture budgets retain independent charge regions.
admittedBy :: MemoryMeter -> (WorkerBudget -> IO a) -> IO (Maybe a)
admittedBy meter action = fmap rightToMaybe . withMemoryEntry noopMetricsPort meter $ \ticket -> do
    budget <- WorkerBudget <$> region ticket <*> region ticket <*> region ticket <*> region ticket
    action budget
  where
    region = newChargeRegion . charge

-- | Preparation and checks still consume the duration window, as enqueue and receive do for npm.
runWorkerLoad :: LoadKnobs -> IO a -> (a -> IO ()) -> (a -> IO ()) -> IO [Double]
runWorkerLoad knobs prepare work verify = do
    deadline <- (+ fromIntegral (lkDurationSeconds knobs)) <$> getMonotonicTime
    go deadline []
  where
    go deadline acc = do
        now <- getMonotonicTime
        if now >= deadline
            then pure (reverse acc)
            else do
                input <- prepare
                start <- getMonotonicTime
                work input
                end <- getMonotonicTime
                verify input
                go deadline ((end - start) : acc)
