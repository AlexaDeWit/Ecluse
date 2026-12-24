-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Runtime fixtures for worker unit tests.
Queue receipts, publications, and typed failures expose the worker's decisions.
-}
module Ecluse.Worker.Support.Runtime (
    -- * A recording publish capability
    PublishLog (..),
    emptyPublishLog,
    recordingPublish,
    mirrorListingPublish,
    probeUnreachablePublish,
    probeUncredentialedPublish,
    probeUnreadablePublish,
    probeRefusingPublish,
    probeOverboundPublish,

    -- * Building a worker runtime over doubles
    withRuntimeRegistry,
    withRuntimeQueue,
    withWiredRuntime,
    withWiredRuntimeHeartbeat,
    withRuntimePolicies,
    withRuntimeWith,
    withRuntime,
    withQueueRuntime,
    sourceAt,
    runWM,
    runWMWith,

    -- * Queues that fault, throw, or record
    faultingReceiveQueue,
    throwingReceiveQueue,
    recordingAckQueue,
    recordingDeadLetterQueue,
    recordingVisibilityQueue,
    enqueue_,
    receive_,
    enqueueAndReceive,

    -- * The stub upstream
    withUpstream,
) where

import Data.Map.Strict qualified as Map
import Katip (LogEnv)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (status200)
import UnliftIO.Exception (throwIO)

import Ecluse.Core.Fault (TransportCause (TransportUnreachable), transportFault)
import Ecluse.Core.Package (PackageDetails, PackageInfo (PackageInfo))
import Ecluse.Core.Queue (
    MirrorJob,
    MirrorQueue (ack, deadLetter, extendVisibility, receive),
    QueueMessage (msgJob),
    ReceiptHandle,
    Seconds,
    enqueue,
 )
import Ecluse.Core.Registry (
    FetchFault (FetchBoundExceeded, FetchCredential, FetchTransport),
    MirrorArtifact,
    PublishFault,
 )
import Ecluse.Core.Registry.Metadata (MetadataError (..))
import Ecluse.Core.Registry.MirrorUpload (expectedDescriptor, inventoryDetails, uploadBytes)
import Ecluse.Core.Registry.Npm.Publish (npmPublishCodec, npmPublishDocument, prepareNpmSource, prepareNpmUpload)
import Ecluse.Core.Registry.Public (newPublicControl)
import Ecluse.Core.Registry.Publish.Internal (MirrorPublish (..), PreparedMirrorUpload (..), PreparedMirrorVersion (..), PublishCodec (pcNativeComplete), PublishPlan)
import Ecluse.Core.Registry.Request (nativePresentation)
import Ecluse.Core.Security (BodyLimit (MetadataBodyLimit), LimitError (BodyTooLarge))
import Ecluse.Core.Telemetry.Record (WorkerMetricsPort)
import Ecluse.Core.Version (Version, renderVersion)
import Ecluse.Core.Worker (
    WorkerHeartbeat,
    WorkerM,
    WorkerPolicies,
    WorkerRuntime (WorkerRuntime, wrClient, wrHeartbeat, wrInjectTraceContext, wrMetrics, wrPolicies, wrPublicControl, wrQueue, wrTracing),
    newWorkerHeartbeat,
    runWorkerM,
 )
import Ecluse.Test.Deadline (withExchangeClient)
import Ecluse.Test.Log (newTestLogEnv)
import Ecluse.Test.Port (noopWorkerMetricsPort, passthroughWorkerTracingPort)
import Ecluse.Test.Queue (newTestMemoryQueue)
import Ecluse.Test.Stub (stubBaseUrl, withStub)
import Ecluse.Test.Support (TestContractEscape (TestContractEscape))
import Ecluse.Test.Worker (workerSourceAt)
import Ecluse.Worker.Support.Fixtures (admitPolicies, tarballBytes, withPublish)
import Ecluse.Worker.Support.Fixtures qualified as Fixtures

-- | Capture what publication was handed: the verified bytes, the descriptor, and the plan.
data PublishLog = PublishLog
    { plDocuments :: [ByteString]
    -- ^ The verified tarball bytes, not the assembled publish document the codec renders.
    , plArtifacts :: [MirrorArtifact]
    , plPublications :: [ByteString]
    , plTargets :: Map Text PackageDetails
    , plPlans :: [PublishPlan]
    -- ^ The release tag each write declared.
    }

-- | A log that has recorded nothing, so a new field never has to be spelled at every call site.
emptyPublishLog :: PublishLog
emptyPublishLog = PublishLog{plDocuments = [], plArtifacts = [], plPublications = [], plPlans = [], plTargets = mempty}

-- | Successful writes become visible in the next native inventory probe.
recordingPublish :: IORef PublishLog -> Either PublishFault () -> MirrorPublish
recordingPublish logRef outcome =
    MirrorPublish
        { mpMirrorCompanion = Nothing
        , mpNativeComplete = pcNativeComplete (npmPublishCodec nativePresentation)
        , mpBuildsFromSource = \_ _ _ -> False
        , mpProbeInventory = \_ name -> do
            targets <- plTargets <$> readIORef logRef
            pure (Right (PackageInfo name targets mempty []))
        , mpPrepareVersion = \name version doc -> do
            (inventory, metadata) <- prepareNpmSource name version doc
            pure $ PreparedMirrorVersion inventory $ \_ file verified -> pure $ do
                upload <- prepareNpmUpload inventory metadata file verified
                pure $ PreparedMirrorUpload $ \plan -> do
                    let document = uploadBytes upload
                        artifact = expectedDescriptor file
                    atomicModifyIORef' logRef (\l -> (l{plDocuments = document : plDocuments l, plArtifacts = artifact : plArtifacts l, plPublications = npmPublishDocument plan upload : plPublications l, plPlans = plan : plPlans l}, ()))
                    when (isRight outcome) $ atomicModifyIORef' logRef (\l -> (l{plTargets = Map.insert (renderVersion version) (inventoryDetails inventory) (plTargets l)}, ()))
                    pure outcome
        }

-- | 'recordingPublish' whose inventory probe __reports__ the given versions present at the mirror target, for the dedup and release-tag cases.
mirrorListingPublish :: IORef PublishLog -> Either PublishFault () -> [Version] -> MirrorPublish
mirrorListingPublish logRef outcome versions =
    (recordingPublish logRef outcome)
        { mpProbeInventory = \_ name -> do
            targets <- plTargets <$> readIORef logRef
            pure (Right (PackageInfo name (targets <> Map.fromList [(renderVersion version, Fixtures.sampleDetails name version) | version <- versions]) mempty []))
        }

-- | 'recordingPublish' whose inventory probe reports a mirror outage as the typed 'FetchTransport' value, for the unreadable-inventory cases.
probeUnreachablePublish :: IORef PublishLog -> Either PublishFault () -> MirrorPublish
probeUnreachablePublish logRef outcome =
    (recordingPublish logRef outcome)
        { mpProbeInventory = \_ -> const (pure (Left (MetadataFetch (FetchTransport (transportFault TransportUnreachable "simulated mirror outage")))))
        }

-- | 'recordingPublish' whose inventory probe could mint no credential, as after an expired token no mint replaces.
probeUncredentialedPublish :: IORef PublishLog -> Either PublishFault () -> MirrorPublish
probeUncredentialedPublish logRef outcome =
    (recordingPublish logRef outcome)
        { mpProbeInventory = \_ -> const (pure (Left (MetadataFetch (FetchCredential "the mint was refused"))))
        }

-- | 'recordingPublish' whose inventory probe answers a readable status with a body the version projection refuses.
probeUnreadablePublish :: IORef PublishLog -> Either PublishFault () -> MirrorPublish
probeUnreadablePublish logRef outcome =
    (recordingPublish logRef outcome)
        { mpProbeInventory = \_ -> const (pure (Left MetadataUndecodable))
        }

-- | 'recordingPublish' whose inventory probe answers a status that is neither success nor an absence.
probeRefusingPublish :: IORef PublishLog -> Either PublishFault () -> MirrorPublish
probeRefusingPublish logRef outcome =
    (recordingPublish logRef outcome)
        { mpProbeInventory = \_ -> const (pure (Left (MetadataHttpFailure 503 Nothing)))
        }

-- | 'recordingPublish' whose inventory probe overruns the response bound, the probe leg's terminal fault.
probeOverboundPublish :: IORef PublishLog -> Either PublishFault () -> MirrorPublish
probeOverboundPublish logRef outcome =
    (recordingPublish logRef outcome)
        { mpProbeInventory = \_ -> const (pure (Left (MetadataFetch (FetchBoundExceeded (BodyTooLarge (MetadataBodyLimit 1))))))
        }

-- | Expose the worker's queue and captured publications to the test callback.
withRuntimeRegistry :: (IORef PublishLog -> MirrorPublish) -> WorkerPolicies -> WorkerMetricsPort -> (WorkerRuntime -> MirrorQueue -> IORef PublishLog -> IO a) -> IO a
withRuntimeRegistry mkPublish policies metricsPort body = do
    queue <- newTestMemoryQueue
    withRuntimeQueue queue mkPublish policies metricsPort (`body` queue)

-- | Use a supplied queue to observe or perturb the worker's queue decisions.
withRuntimeQueue :: MirrorQueue -> (IORef PublishLog -> MirrorPublish) -> WorkerPolicies -> WorkerMetricsPort -> (WorkerRuntime -> IORef PublishLog -> IO a) -> IO a
withRuntimeQueue queue mkPublish policies metricsPort body = do
    logRef <- newIORef emptyPublishLog
    withWiredRuntime queue (withPublish (mkPublish logRef) policies) metricsPort (`body` logRef)

-- | Run the supplied worker policies without replacing their publish capabilities.
withWiredRuntime :: MirrorQueue -> WorkerPolicies -> WorkerMetricsPort -> (WorkerRuntime -> IO a) -> IO a
withWiredRuntime queue policies metricsPort body = do
    heartbeat <- newWorkerHeartbeat
    withWiredRuntimeHeartbeat heartbeat queue policies metricsPort body

-- | 'withWiredRuntime' over a __caller-supplied__ heartbeat, so a test observes the heartbeat a mid-batch step reads while the loop runs.
withWiredRuntimeHeartbeat :: WorkerHeartbeat -> MirrorQueue -> WorkerPolicies -> WorkerMetricsPort -> (WorkerRuntime -> IO a) -> IO a
withWiredRuntimeHeartbeat heartbeat queue policies metricsPort body = do
    withExchangeClient (newManager defaultManagerSettings) $ \exchanges -> do
        publicControl <- newPublicControl (\_ _ _ -> pass) (\_ _ -> pass)
        body
            WorkerRuntime
                { wrQueue = queue
                , wrClient = exchanges
                , wrPublicControl = publicControl
                , wrHeartbeat = heartbeat
                , wrMetrics = metricsPort
                , wrTracing = passthroughWorkerTracingPort
                , wrInjectTraceContext = id
                , wrPolicies = policies
                }

-- | 'withRuntimeRegistry' with the recording publish double answering the given publish outcome.
withRuntimePolicies :: WorkerPolicies -> WorkerMetricsPort -> Either PublishFault () -> (WorkerRuntime -> MirrorQueue -> IORef PublishLog -> IO a) -> IO a
withRuntimePolicies policies metricsPort outcome =
    withRuntimeRegistry (`recordingPublish` outcome) policies metricsPort

-- | 'withRuntimePolicies' with the default admitting policy ('admitPolicies'), so ingest re-evaluation always admits.
withRuntimeWith :: WorkerMetricsPort -> Either PublishFault () -> (WorkerRuntime -> MirrorQueue -> IORef PublishLog -> IO a) -> IO a
withRuntimeWith = withRuntimePolicies admitPolicies

-- | 'withRuntimeWith' with the inert worker metrics port: the common case.
withRuntime :: Either PublishFault () -> (WorkerRuntime -> MirrorQueue -> IORef PublishLog -> IO a) -> IO a
withRuntime = withRuntimeWith noopWorkerMetricsPort

-- | Build a 'WorkerRuntime' over a caller-supplied queue, so a test drives the supervised loop against a queue whose @receive@ misbehaves.
withQueueRuntime :: MirrorQueue -> (WorkerRuntime -> IO a) -> IO a
withQueueRuntime queue body =
    withRuntimeQueue queue (`recordingPublish` Right ()) admitPolicies noopWorkerMetricsPort (\runtime _logRef -> body runtime)

-- | Discharge a 'WorkerM' to 'IO' over the worker runtime. The @katip@ environment has no scribe, so log lines are discarded.
runWM :: WorkerRuntime -> WorkerM a -> IO a
runWM runtime action = newTestLogEnv >>= \logEnv -> runWMWith logEnv runtime action

-- | 'runWM' over a caller-supplied 'LogEnv', so a spec reads back what the worker logged.
runWMWith :: LogEnv -> WorkerRuntime -> WorkerM a -> IO a
runWMWith logEnv = runWorkerM logEnv mempty

-- | Count typed receive failures so tests can verify that polling continues.
faultingReceiveQueue :: IORef Int -> IO MirrorQueue
faultingReceiveQueue calls = do
    base <- newTestMemoryQueue
    pure
        base
            { receive = do
                atomicModifyIORef' calls (\n -> (n + 1, ()))
                pure (Left (transportFault TransportUnreachable "receive: simulated queue outage"))
            }

-- | Count exceptions from receive to exercise supervision outside the queue's value-error contract.
throwingReceiveQueue :: IORef Int -> IO MirrorQueue
throwingReceiveQueue calls = do
    base <- newTestMemoryQueue
    pure
        base
            { receive = do
                atomicModifyIORef' calls (\n -> (n + 1, ()))
                throwIO (TestContractEscape "receive: simulated queue outage")
            }

-- | Observe acknowledgements explicitly because the memory queue cannot demonstrate redelivery behaviour.
recordingAckQueue :: IO (MirrorQueue, IO [ReceiptHandle])
recordingAckQueue = do
    base <- newTestMemoryQueue
    acked <- newIORef []
    let recording = base{ack = \receipt -> atomicModifyIORef' acked (\rs -> (receipt : rs, ())) >> ack base receipt}
    pure (recording, reverse <$> readIORef acked)

-- | Record visibility resets to distinguish immediate redelivery from waiting for the current lease.
recordingVisibilityQueue :: IO (MirrorQueue, IO [(ReceiptHandle, Seconds)])
recordingVisibilityQueue = do
    base <- newTestMemoryQueue
    resets <- newIORef []
    let recording = base{extendVisibility = \receipt window -> atomicModifyIORef' resets (\rs -> ((receipt, window) : rs, ())) >> extendVisibility base receipt window}
    pure (recording, reverse <$> readIORef resets)

-- | Observe dead-lettering separately from acknowledgement.
recordingDeadLetterQueue :: IO (MirrorQueue, IO [ReceiptHandle])
recordingDeadLetterQueue = do
    base <- newTestMemoryQueue
    dead <- newIORef []
    let recording = base{deadLetter = \receipt -> atomicModifyIORef' dead (\rs -> (receipt : rs, ())) >> deadLetter base receipt}
    pure (recording, reverse <$> readIORef dead)

-- Enqueue a job on the test queue, unwrapping its never-faulting typed
-- channel: a 'Left' is a broken test premise, failed loudly.
enqueue_ :: MirrorQueue -> MirrorJob -> IO ()
enqueue_ queue job =
    enqueue queue job >>= \case
        Left fault -> fail ("enqueue faulted on the test queue: " <> show fault)
        Right () -> pass

-- Receive the currently-queued batch, unwrapping the never-faulting typed channel.
receive_ :: MirrorQueue -> IO [QueueMessage]
receive_ queue =
    receive queue >>= \case
        Left fault -> fail ("receive faulted on the test queue: " <> show fault)
        Right messages -> pure messages

-- Enqueue a job and take the single delivery back off the queue, so a test drives the
-- per-job processing with the job as the queue handed it over.
enqueueAndReceive :: MirrorQueue -> MirrorJob -> IO MirrorJob
enqueueAndReceive queue job = do
    enqueue_ queue job
    receive_ queue >>= \case
        [message] -> pure (msgJob message)
        other -> fail ("expected exactly one message, got " <> show other)

-- | Run a stub upstream that serves 'tarballBytes' and yields its base URL to the body.
withUpstream :: (Text -> IO a) -> IO a
withUpstream body = withStub status200 (toLazy tarballBytes) (body . stubBaseUrl)

-- | The current source read supplies fixture locations independently of the queued trigger.
sourceAt :: Text -> WorkerRuntime -> WorkerRuntime
sourceAt location runtime = runtime{wrPolicies = workerSourceAt location (wrPolicies runtime)}
