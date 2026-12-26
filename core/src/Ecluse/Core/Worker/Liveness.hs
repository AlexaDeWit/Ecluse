-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The mirror worker heartbeat behind @\/livez@, shared by embedded and dedicated workers.
Startup and later stalls use the same allowance. Roles without a worker use 'alwaysLive'.

A queue no worker can reach fails @\/livez@ on every process that runs one, so an outage shows even
where nothing alerts on the log. Each process adds its own random share to the allowance, so the
restarts that follow spread out.
-}
module Ecluse.Core.Worker.Liveness (
    WorkerHeartbeat,
    newWorkerHeartbeat,
    newWorkerHeartbeatWith,
    recordPoll,
    lastPoll,
    workerJobStepAllowance,
    workerHeartbeatStaleAfter,
    workerHeartbeatSpread,
    heartbeatLimit,
    heartbeatHealthy,
    Liveness (..),
    alwaysLive,
    heartbeatLivenessNow,
    reportingStall,
) where

import Crypto.Random (getRandomBytes)
import Data.ByteString qualified as BS
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)

-- | Worker progress and its startup allowance, separate from HTTP readiness.
data WorkerHeartbeat = WorkerHeartbeat
    { whStartedAt :: UTCTime
    , whNow :: IO UTCTime
    , whLimit :: NominalDiffTime
    , whLastPoll :: TVar (Maybe UTCTime)
    }

{- | Build a fresh 'WorkerHeartbeat' with no poll yet recorded ('lastPoll' is
'Nothing' until the worker's first successful @receive@), and draw its limit.
-}
newWorkerHeartbeat :: IO WorkerHeartbeat
newWorkerHeartbeat = drawSpread >>= newWorkerHeartbeatWith getCurrentTime

-- | Start the allowance at the supplied clock, which also drives liveness probes, with this much added to it.
newWorkerHeartbeatWith :: IO UTCTime -> NominalDiffTime -> IO WorkerHeartbeat
newWorkerHeartbeatWith clock spread = do
    startedAt <- clock
    var <- newTVarIO Nothing
    pure WorkerHeartbeat{whStartedAt = startedAt, whNow = clock, whLimit = workerHeartbeatStaleAfter + spread, whLastPoll = var}

-- Whole seconds, from none to the full spread. Two bytes leave a bias too small to matter here.
drawSpread :: IO NominalDiffTime
drawSpread = do
    bytes <- getRandomBytes 2 :: IO ByteString
    let sample = BS.foldl' (\acc byte -> acc * 256 + fromIntegral byte) (0 :: Int) bytes
    pure (fromIntegral (sample `mod` (truncate workerHeartbeatSpread + 1)))

-- | How long this heartbeat may go without progress before it fails.
heartbeatLimit :: WorkerHeartbeat -> NominalDiffTime
heartbeatLimit = whLimit

{- | Stamp the heartbeat with the given instant, recording a unit of worker progress.
The worker calls it through 'Ecluse.Core.Worker.Types.recordWorkerProgress'.
-}
recordPoll :: WorkerHeartbeat -> UTCTime -> IO ()
recordPoll heartbeat now = atomically (writeTVar (whLastPoll heartbeat) (Just now))

{- | The instant of the worker's last recorded progress, a successful poll or a completed
job, or 'Nothing' before its first.
-}
lastPoll :: WorkerHeartbeat -> IO (Maybe UTCTime)
lastPoll = readTVarIO . whLastPoll

{- | How long one long job step may run: uploading the largest artifact the memory plan admits
(512 MiB) over a 2 MiB-per-second link. Renewing a receipt's visibility never extends it.
-}
workerJobStepAllowance :: NominalDiffTime
workerJobStepAllowance = 300

{- | The least startup and progress allowance: a fetch and a publish of that largest artifact plus
a minute, so a slow job never restarts the process.
-}
workerHeartbeatStaleAfter :: NominalDiffTime
workerHeartbeatStaleAfter = 2 * workerJobStepAllowance + 60

-- | The most a process adds to 'workerHeartbeatStaleAfter', so a queue outage does not restart a whole fleet at once.
workerHeartbeatSpread :: NominalDiffTime
workerHeartbeatSpread = 300

-- | Judge progress at @now@ against a limit, using startup time only until the first successful progress.
heartbeatHealthy :: NominalDiffTime -> UTCTime -> UTCTime -> Maybe UTCTime -> Bool
heartbeatHealthy limit now startedAt polledAt =
    diffUTCTime now (fromMaybe startedAt polledAt) <= limit

{- | What @\/livez@ answers from: the health verdict, plus the instant the checked loop last
recorded progress so an orchestrator can judge staleness rather than only pass or fail.
-}
data Liveness = Liveness
    { liveHealthy :: Bool
    , liveLastPoll :: Maybe UTCTime
    -- ^ 'Nothing' before the loop's first poll, and for a role that runs no such loop.
    }
    deriving stock (Eq, Show)

-- | The verdict of a role with no background loop to stall: live, with nothing to report.
alwaysLive :: Liveness
alwaysLive = Liveness{liveHealthy = True, liveLastPoll = Nothing}

{- | Read the worker heartbeat and judge it against the current wall clock, keeping the
instant judged. Both the embedded and the dedicated worker answer @\/livez@ through this.
-}
heartbeatLivenessNow :: WorkerHeartbeat -> IO Liveness
heartbeatLivenessNow heartbeat = do
    now <- whNow heartbeat
    polledAt <- lastPoll heartbeat
    pure Liveness{liveHealthy = heartbeatHealthy (whLimit heartbeat) now (whStartedAt heartbeat) polledAt, liveLastPoll = polledAt}

-- | A check that runs the action each time its verdict turns from healthy to failing, and stays silent while it keeps failing.
reportingStall :: IO () -> IO Liveness -> IO (IO Liveness)
reportingStall report check = do
    failing <- newIORef False
    pure $ do
        liveness <- check
        wasFailing <- atomicModifyIORef' failing (not (liveHealthy liveness),)
        when (not (liveHealthy liveness) && not wasFailing) report
        pure liveness
