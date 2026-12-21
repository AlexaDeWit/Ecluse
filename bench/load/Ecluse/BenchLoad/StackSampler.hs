-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Samples which code the measured proxy's threads wait on when they stop on a black hole: a shared
value another thread is still evaluating. Every interval in the measured window, it lists the proxy's
threads and, for each thread stopped on a black hole, writes the thread's
number and the frames on top of its stack. The other live threads are sampled too, since a value's owner
can be blocked on something else. @scripts/black-hole-stacks.sh@ joins a blocked thread to
the thread its eventlog names as the value's owner, so a sample names both the code that waits and
the code that evaluates the value.

Frames carry a source location only in modules built with @-finfo-table-map@, for example from a
@cabal.project.local@ that sets it for @package *@. Without it a sample keeps only the RTS frames. Cloning
a thread's stack stops that thread's capability for a moment, so a sampled run is not a throughput
measurement.

The harness forces a major collection at boot, before the measured window and after it, and a minor one
at the window's end. Each major collection opens sampling again, so the last opening before the first
close starts the window; the close ends sampling for good and closes the file.
-}
module Ecluse.BenchLoad.StackSampler (StackSampler, stackSamplerFromEnv, openSampling, closeSampling) where

import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc.Sync (BlockReason (..), ThreadStatus (..), fromThreadId, listThreads, threadStatus)
import GHC.Exts.Heap.Closures (Box (Box), GenStackField (StackBox), GenStackFrame (..), GenStgStackClosure (ssc_stack), StackFrame)
import GHC.Exts.Stack.Decode (decodeStack)
import GHC.InfoProv (InfoProv (ipName, ipSrcFile, ipSrcSpan), whereFrom)
import GHC.Stack.CloneStack (StackEntry (functionName, moduleName, srcLoc), StackSnapshot, cloneThreadStack, decode)
import System.IO (hClose, openFile)
import UnliftIO (tryAny, withMVar)
import UnliftIO.Concurrent (forkIO, threadDelay)
import UnliftIO.STM (checkSTM)

-- | A sampler that writes to one file, active only between 'openSampling' and the first 'closeSampling'.
data StackSampler = StackSampler
    { ssActive :: TVar Bool
    , ssClosed :: IORef Bool
    , ssLock :: MVar ()
    -- ^ Held while a sample or a window line is written, so no sample lands after the close.
    , ssHandle :: Handle
    , ssFrames :: IORef (Map Text Int)
    }

-- | How many frames with a source location to keep from the top of each stack.
framesKept :: Int
framesKept = 16

{- | Start a sampler when @BENCH_PROXY_STACKS_FILE@ names its output file. @BENCH_PROXY_STACKS_INTERVAL_MS@
sets the interval, 20 ms by default.
-}
stackSamplerFromEnv :: IO (Maybe StackSampler)
stackSamplerFromEnv =
    lookupEnv "BENCH_PROXY_STACKS_FILE" >>= \case
        Nothing -> pure Nothing
        Just path -> do
            interval <- fromMaybe 20 . (readMaybe =<<) <$> lookupEnv "BENCH_PROXY_STACKS_INTERVAL_MS"
            handle <- openFile path WriteMode
            hSetBuffering handle (BlockBuffering Nothing)
            sampler <- StackSampler <$> newTVarIO False <*> newIORef False <*> newMVar () <*> pure handle <*> newIORef Map.empty
            TIO.hPutStrLn handle ("I " <> show (interval :: Int))
            void (forkIO (loop sampler (interval * 1000)))
            pure (Just sampler)

-- | Begin sampling, and mark the window's start in the output. Nothing happens once sampling has closed.
openSampling :: StackSampler -> IO ()
openSampling sampler = do
    -- Read the clock before waiting out a sample in progress, so the mark stays beside the eventlog's.
    now <- getMonotonicTimeNSec
    withMVar (ssLock sampler) $ \() -> unlessM (readIORef (ssClosed sampler)) $ do
        TIO.hPutStrLn (ssHandle sampler) ("O " <> show now)
        atomically (writeTVar (ssActive sampler) True)

-- | Stop sampling for good, mark the window's end and close the output.
closeSampling :: StackSampler -> IO ()
closeSampling sampler = withMVar (ssLock sampler) $ \() ->
    unlessM (readIORef (ssClosed sampler)) $ do
        writeIORef (ssClosed sampler) True
        atomically (writeTVar (ssActive sampler) False)
        now <- getMonotonicTimeNSec
        TIO.hPutStrLn (ssHandle sampler) ("C " <> show now)
        hClose (ssHandle sampler)

loop :: StackSampler -> Int -> IO ()
loop sampler micros = forever $ do
    atomically (readTVar (ssActive sampler) >>= checkSTM)
    withMVar (ssLock sampler) $ \() -> whenM (readTVarIO (ssActive sampler)) (void (tryAny (sample sampler)))
    threadDelay micros

{- | One sample: a line for its time, then a line for each live thread with the ids of its top frames,
top first. A thread that can run is @R@, and a blocked thread has the letter 'blockedKind' gives it. A frame's id is defined by a @K@ line the
first time it appears.
-}
sample :: StackSampler -> IO ()
sample sampler = do
    now <- getMonotonicTimeNSec
    threads <- listThreads
    TIO.hPutStrLn (ssHandle sampler) ("S " <> show now)
    -- A thread can finish while it is sampled; it then drops from this sample alone.
    for_ threads $ \thread ->
        void . tryAny $
            threadStatus thread >>= \case
                ThreadBlocked reason -> record (blockedKind reason) thread
                ThreadRunning -> record "R" thread
                ThreadFinished -> pass
                ThreadDied -> pass
  where
    -- decode lists the oldest frame first, so the frames on top of the stack are its last.
    record kind thread = do
        snapshot <- cloneThreadStack thread
        frames <- take framesKept . reverse . filter located <$> decode snapshot
        ids <- traverse (frameId sampler . entryKey) frames
        TIO.hPutStrLn (ssHandle sampler) (T.unwords (kind : show (fromThreadId thread) : map show ids))
        raw <- rawFrames sampler snapshot
        TIO.hPutStrLn (ssHandle sampler) (T.unwords ("H" : show (fromThreadId thread) : raw))
    located entry = not (null (srcLoc entry)) && srcLoc entry /= ":"

-- | The letter a sample gives a blocked thread: @B@ for a black hole, @M@ an MVar, @T@ STM, @F@ a foreign call, @X@ an exception and @Q@ anything else.
blockedKind :: BlockReason -> Text
blockedKind = \case
    BlockedOnBlackHole -> "B"
    BlockedOnMVar -> "M"
    BlockedOnSTM -> "T"
    BlockedOnForeignCall -> "F"
    BlockedOnException -> "X"
    BlockedOnOther -> "Q"

entryKey :: StackEntry -> Text
entryKey entry = toText (moduleName entry) <> "." <> toText (functionName entry) <> " " <> toText (srcLoc entry)

{- | The top frames of the stack in the RTS's own terms, top first: @U@ for an update frame, the frame
holding a thunk under evaluation, @A@ for an atomically frame, @C@ for a catch frame, and for a return
frame the id of the first closure it holds that has a source location, or @r@ when none has one.
-}
rawFrames :: StackSampler -> StackSnapshot -> IO [Text]
rawFrames sampler snapshot = do
    frames <- take 32 . ssc_stack <$> decodeStack snapshot
    traverse describe frames
  where
    describe :: StackFrame -> IO Text
    describe = \case
        UpdateFrame{} -> pure "U"
        AtomicallyFrame{} -> pure "A"
        CatchFrame{} -> pure "C"
        CatchStmFrame{} -> pure "C"
        CatchRetryFrame{} -> pure "C"
        RetSmall{stack_payload = fields} -> held fields
        RetBig{stack_payload = fields} -> held fields
        RetFun{retFunPayload = fields} -> held fields
        _ -> pure "o"
    held fields = do
        located' <- catMaybes <$> traverse (\(Box b) -> whereFrom b) [b | StackBox b <- fields]
        case located' of
            provenance : _ -> show <$> frameId sampler (toText (ipName provenance) <> " " <> toText (ipSrcFile provenance) <> ":" <> toText (ipSrcSpan provenance))
            [] -> pure "r"

frameId :: StackSampler -> Text -> IO Int
frameId sampler key = do
    known <- Map.lookup key <$> readIORef (ssFrames sampler)
    case known of
        Just ident -> pure ident
        Nothing -> do
            ident <- Map.size <$> readIORef (ssFrames sampler)
            modifyIORef' (ssFrames sampler) (Map.insert key ident)
            TIO.hPutStrLn (ssHandle sampler) ("K " <> show ident <> " " <> key)
            pure ident
