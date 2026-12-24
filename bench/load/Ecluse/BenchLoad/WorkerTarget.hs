-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Target copies, request counts and upload gating shared by the native worker fixtures.
module Ecluse.BenchLoad.WorkerTarget (
    WorkerTarget (..),
    newWorkerTarget,
    resetWorkerTarget,
    countRequest,
    acceptUpload,
) where

import Data.Map.Strict qualified as Map
import Network.HTTP.Types (status503)
import Network.Wai (Response, responseLBS)

-- | One run's target copy, request counts and injected upload rejection.
data WorkerTarget = WorkerTarget
    { wtFiles :: IORef (Map Text ByteString)
    , wtCounts :: IORef (Map Text Int)
    , wtReject :: IORef Bool
    }

-- | An empty target that accepts uploads.
newWorkerTarget :: IO WorkerTarget
newWorkerTarget = WorkerTarget <$> newIORef mempty <*> newIORef mempty <*> newIORef False

-- | Clear the copy and counts together. The rejection switch keeps its setting.
resetWorkerTarget :: WorkerTarget -> IO ()
resetWorkerTarget target = do
    writeIORef (wtFiles target) mempty
    writeIORef (wtCounts target) mempty

-- | Record one request under its label.
countRequest :: WorkerTarget -> Text -> IO ()
countRequest target label = atomicModifyIORef' (wtCounts target) (\counts -> (Map.insertWith (+) label 1 counts, ()))

-- | Count the attempt, and store the bytes unless a rejection is injected.
acceptUpload :: WorkerTarget -> Text -> ByteString -> Response -> IO Response
acceptUpload target filename bytes accepted = do
    countRequest target "upload-attempt"
    rejected <- readIORef (wtReject target)
    if rejected
        then pure (responseLBS status503 [] "injected upload rejection")
        else do
            modifyIORef' (wtFiles target) (Map.insert filename bytes)
            countRequest target "upload"
            pure accepted
