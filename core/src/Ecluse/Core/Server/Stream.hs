-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Artifact relays with bounded memory and upstream backpressure.
The connection stays open until the responder finishes. The progress floor
counts upstream waits, excluding time spent waiting for the client.
-}
module Ecluse.Core.Server.Stream (
    -- * A typed relay responder
    RelayResponder (..),

    -- * Relaying an upstream response through
    UpstreamBody (..),
    UpstreamResult (..),
    withUpstreamResultUsing,
    withStoredResult,
    UpstreamBodyFailed (..),

    -- * The pump
    pumpBody,
) where

import Data.ByteString qualified as BS
import Data.ByteString.Builder (Builder, byteString)
import Data.ByteString.Builder.Extra (byteStringCopy)
import Data.ByteString.Builder.Internal (ensureFree)
import GHC.Clock (getMonotonicTimeNSec)
import System.IO.Unsafe (unsafePerformIO)
import Network.HTTP.Client (BodyReader, Request, brRead, responseBody, responseClose, responseHeaders, responseStatus)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (ResponseHeaders, Status, statusCode, statusIsSuccessful)
import Network.Wai (StreamingBody)
import UnliftIO.Exception (finally, mask, throwIO, try, tryAny)

import Ecluse.Core.Fault (RetryAfter, TransportCause (TransportProtocol), TransportFault, renderTransportFault, transportFault)
import Ecluse.Core.Fault.Http (classifyTransport, displayFaultT)
import Ecluse.Core.Fault.RetryAfter (responseRetryAfter)
import Ecluse.Core.Registry (FetchFault (FetchCooldown))
import Ecluse.Core.Registry.Exchange (drainUnread)
import Ecluse.Core.Registry.Exchange.Types (ExchangeClient (ecDeadlines))
import Ecluse.Core.Registry.FileStore (FileStore, StoreFailure (StoreAnswered, StoreUnreachable), storeClient, storeFailed, storeHeaders, storeRead)
import Ecluse.Core.Registry.Progress (meteredReader, watchedRaising)
import Ecluse.Core.Registry.Public (ReadControl (Uncontrolled), withReadControl)
import Ecluse.Core.Registry.ResponseWait (openResponse)
import Ecluse.Core.Security (ProgressFloor)
import Ecluse.Core.Server.Conditional (isNotModified)

-- | Route-scoped responders that keep WAI response construction at the caller.
data RelayResponder response = RelayResponder
    { relayStreamResponse :: Status -> ResponseHeaders -> StreamingBody -> IO response
    -- ^ Commit a status, headers, and bounded-memory streaming body.
    , relayEmptyResponse :: Status -> ResponseHeaders -> IO response
    -- ^ Commit the same response without a body (a @304@ or @HEAD@).
    }

-- | Whether a relay pumps the upstream body through, or answers bodiless.
data UpstreamBody
    = -- | Stream the body, except for a bodiless @304@.
      StreamBody
    | -- | Never read the upstream body, including for @HEAD@.
      NoBody
    deriving stock (Eq, Show)

-- | A committed relay, or the reason no response was committed.
data UpstreamResult a
    = -- | The responder finished, including any body streaming.
      UpstreamRelayed a
    | -- | The upstream answered a status the caller did not accept, with any delay its @Retry-After@ asked for.
      UpstreamRejected Status (Maybe RetryAfter)
    | -- | The registry sent the read to its file store, which answered a status the caller did not accept. It settles neither access nor absence.
      UpstreamStoreRejected Status (Maybe RetryAfter)
    | -- | The registry sent the read to its file store, which could not be reached. The store's own report names it.
      UpstreamStoreUnreachable TransportFault
    | -- | The upstream connection failed before a response was available.
      UpstreamTransportFailure TransportFault
    | -- | Public admission refused the exchange before opening a connection.
      UpstreamCooling RetryAfter
    deriving stock (Eq, Show)

-- | A body failure after response commitment requires closing the client connection. The fault never includes the upstream request.
newtype UpstreamBodyFailed = UpstreamBodyFailed TransportFault
    deriving stock (Eq, Show)

instance Exception UpstreamBodyFailed where
    displayException (UpstreamBodyFailed fault) = toString ("the upstream body failed after the response was committed: " <> renderTransportFault fault)

-- | Relay accepted responses under the read's public admission, preserving pre-commit misses and propagating failures after the commit.
withUpstreamResultUsing :: ReadControl -> ExchangeClient -> ProgressFloor -> Request -> UpstreamBody -> (Status -> Bool) -> (Status -> ResponseHeaders -> IO (Status, ResponseHeaders, verdict)) -> RelayResponder response -> IO (UpstreamResult (verdict, response))
withUpstreamResultUsing control client progress request body accept relay respond =
    either absurd id <$> exchange (\_ _ -> pure Nothing) control client progress request body accept relay respond

{- | 'withUpstreamResultUsing' for a private read, following one redirect to the registry's file store. The first response is closed
before the store is asked, and the store's own redirect is a rejection.
-}
withStoredResult ::
    FileStore ->
    ExchangeClient ->
    ProgressFloor ->
    Request ->
    UpstreamBody ->
    (Status -> Bool) ->
    (Status -> ResponseHeaders -> IO (Status, ResponseHeaders, verdict)) ->
    RelayResponder response ->
    IO (UpstreamResult (verdict, response))
withStoredResult store client progress request body accept relay respond =
    exchange (storeRead store) Uncontrolled client progress request body accept relay respond >>= \case
        Right result -> pure result
        Left stored -> do
            answered <- exchange (\_ _ -> pure Nothing) Uncontrolled (storeClient client) progress stored body served (\status -> relay status . storeHeaders) respond
            settled stored (either absurd id answered)
  where
    served status = statusIsSuccessful status || isNotModified status
    settled stored = \case
        UpstreamRejected status retry -> UpstreamStoreRejected status retry <$ storeFailed store stored (StoreAnswered (statusCode status))
        UpstreamTransportFailure fault -> UpstreamStoreUnreachable fault <$ storeFailed store stored (StoreUnreachable fault)
        result -> pure result

-- One exchange, or the diversion its status and headers ask for, decided before any response is committed. A diverted answer is drained, so its connection serves the next read.
exchange :: (Status -> ResponseHeaders -> IO (Maybe diverted)) -> ReadControl -> ExchangeClient -> ProgressFloor -> Request -> UpstreamBody -> (Status -> Bool) -> (Status -> ResponseHeaders -> IO (Status, ResponseHeaders, verdict)) -> RelayResponder response -> IO (Either diverted (UpstreamResult (verdict, response)))
exchange divert control client progress request body accept relay respond = do
    opened <- newIORef False
    result <- tryAny $ withReadControl control request $ \observed recordHeaders ->
        mask $ \restore -> do
            upstream <- openResponse client observed
            writeIORef opened True
            restore (recordHeaders (responseStatus upstream) (responseHeaders upstream) >> answerOrDivert upstream) `finally` responseClose upstream
    case result of
        Left fault -> readIORef opened >>= \hasResponse -> if hasResponse then throwIO fault else pure (Right (UpstreamTransportFailure (unopenedFault fault)))
        Right (Left (FetchCooldown retry)) -> pure (Right (UpstreamCooling retry))
        -- The only other refusal 'withReadControl' gives is an address with no host and port.
        Right (Left _) -> pure (Right (UpstreamTransportFailure (transportFault TransportProtocol "the address names no host and port to dial")))
        Right (Right received) -> pure received
  where
    answerOrDivert upstream =
        divert (responseStatus upstream) (responseHeaders upstream) >>= \case
            Nothing -> Right <$> answer upstream
            Just elsewhere -> Left elsewhere <$ drainUnread (ecDeadlines client) (brRead (responseBody upstream))
    answer upstream
        | not (accept upstreamStatus) = UpstreamRejected upstreamStatus <$> responseRetryAfter (responseHeaders upstream)
        | otherwise = do
            (status, headers, verdict) <- relay upstreamStatus (responseHeaders upstream)
            received <-
                if bodiless
                    then relayEmptyResponse respond status headers
                    else relayStreamResponse respond status headers pump
            pure (UpstreamRelayed (verdict, received))
      where
        upstreamStatus = responseStatus upstream
        bodiless = body == NoBody || isNotModified upstreamStatus
        -- A body read fails with the upstream request inside, so the fault is typed before it leaves.
        pump write flush =
            try (watchedRaising (ecDeadlines client) progress (\watch -> pumpBody (meteredReader watch (brRead (HTTP.responseBody upstream))) write flush))
                >>= either (throwIO . UpstreamBodyFailed . classifyTransport) pure

-- A client failure keeps its typed cause. Anything else raised before a response opened is named by its own text.
unopenedFault :: SomeException -> TransportFault
unopenedFault fault = maybe (transportFault TransportProtocol (displayFaultT fault)) classifyTransport (fromException fault)

-- | Pump chunks with one opening flush. An empty chunk marks the end of the body.
pumpBody :: BodyReader -> (Builder -> IO ()) -> IO () -> IO ()
pumpBody readChunk write flush = do
    opening <- readChunk
    unless (BS.null opening) $ do
        write (byteString opening)
        flush
        case expPump of
            PumpShipped -> rest
            PumpCopy -> copied
            PumpGrow size -> grown size
            PumpGrowTimed size held -> timed size held
            PumpJoin size -> joined size
  where
    -- Every chunk is copied into the sink's own buffer, which warp makes 16 KiB.
    copied = do
        chunk <- readChunk
        unless (BS.null chunk) (write (byteStringCopy chunk) >> copied)
    -- The first write asks the sink for a larger buffer, which it then keeps for this response.
    grown size = do
        chunk <- readChunk
        unless (BS.null chunk) (write (ensureFree size <> byteStringCopy chunk) >> copied)
    -- As 'grown', with a flush once the oldest held byte is older than the bound when a chunk lands.
    timed size held = do
        chunk <- readChunk
        unless (BS.null chunk) $ do
            now <- getMonotonicTimeNSec
            write (ensureFree size <> byteStringCopy chunk)
            timedRest held now
    timedRest held since = do
        chunk <- readChunk
        unless (BS.null chunk) $ do
            now <- getMonotonicTimeNSec
            write (byteStringCopy chunk)
            if now - since > held then flush >> timedRest held now else timedRest held since
    -- Chunks are held here until they reach the size, then written as one piece.
    joined size = do
        piece <- gather size 0 []
        unless (BS.null piece) (write (byteString piece))
        when (BS.length piece >= size) (joined size)
    gather size held chunks
        | held >= size = pure (BS.concat (reverse chunks))
        | otherwise = do
            chunk <- readChunk
            if BS.null chunk then pure (BS.concat (reverse chunks)) else gather size (held + BS.length chunk) (chunk : chunks)
    rest :: IO ()
    rest = do
        chunk <- readChunk
        unless (BS.null chunk) $ do
            write (byteString chunk)
            rest

-- Experiment only: which pump this process runs, from EXP_PUMP.
data ExpPump = PumpShipped | PumpCopy | PumpGrow Int | PumpGrowTimed Int Word64 | PumpJoin Int

expPump :: ExpPump
expPump = unsafePerformIO $ do
    raw <- lookupEnv "EXP_PUMP"
    pure $ case words . toText <$> raw of
        Just ["copy"] -> PumpCopy
        Just ["grow", size] -> maybe (error "EXP_PUMP") PumpGrow (readMaybe (toString size))
        Just ["timed", size, ms] -> maybe (error "EXP_PUMP") (\(s, m) -> PumpGrowTimed s (m * 1_000_000)) ((,) <$> readMaybe (toString size) <*> readMaybe (toString ms))
        Just ["join", size] -> maybe (error "EXP_PUMP") PumpJoin (readMaybe (toString size))
        Just ["shipped"] -> PumpShipped
        Nothing -> PumpShipped
        _ -> error "EXP_PUMP"
{-# NOINLINE expPump #-}
