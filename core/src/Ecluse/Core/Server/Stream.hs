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
import Network.HTTP.Client (BodyReader, Request, brRead, responseBody, responseClose, responseHeaders, responseStatus)
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (ResponseHeaders, Status, statusCode, statusIsSuccessful)
import Network.Wai (StreamingBody)
import UnliftIO.Exception (finally, mask, throwIO, try, tryAny)

import Ecluse.Core.Fault (RetryAfter, TransportFault, renderTransportFault)
import Ecluse.Core.Fault.Http (classifyTransport)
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
    | -- | The upstream connection failed before a response was available.
      UpstreamTransportFailure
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
    either absurd id <$> exchange (\_ _ -> pure Nothing) (const pass) control client progress request body accept relay respond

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
    exchange (storeRead store) (const pass) Uncontrolled client progress request body accept relay respond >>= \case
        Right result -> pure result
        Left stored -> do
            let unreachable = storeFailed store stored . StoreUnreachable
            answered <- exchange (\_ _ -> pure Nothing) unreachable Uncontrolled (storeClient client) progress stored body served (\status -> relay status . storeHeaders) respond
            settled stored (either absurd id answered)
  where
    served status = statusIsSuccessful status || isNotModified status
    settled stored = \case
        UpstreamRejected status retry -> UpstreamStoreRejected status retry <$ storeFailed store stored (StoreAnswered (statusCode status))
        result -> pure result

-- One exchange, or the diversion its status and headers ask for, decided before any response is committed. The second
-- callback hears why no response was opened. A diverted answer is drained, so its connection serves the next read.
exchange :: (Status -> ResponseHeaders -> IO (Maybe diverted)) -> (TransportFault -> IO ()) -> ReadControl -> ExchangeClient -> ProgressFloor -> Request -> UpstreamBody -> (Status -> Bool) -> (Status -> ResponseHeaders -> IO (Status, ResponseHeaders, verdict)) -> RelayResponder response -> IO (Either diverted (UpstreamResult (verdict, response)))
exchange divert unopened control client progress request body accept relay respond = do
    opened <- newIORef False
    result <- tryAny $ withReadControl control request $ \observed recordHeaders ->
        mask $ \restore -> do
            upstream <- openResponse client observed
            writeIORef opened True
            restore (recordHeaders (responseStatus upstream) (responseHeaders upstream) >> answerOrDivert upstream) `finally` responseClose upstream
    case result of
        Left fault -> readIORef opened >>= \hasResponse -> if hasResponse then throwIO fault else Right UpstreamTransportFailure <$ traverse_ (unopened . classifyTransport) (fromException fault)
        Right (Left (FetchCooldown retry)) -> pure (Right (UpstreamCooling retry))
        Right (Left _) -> pure (Right UpstreamTransportFailure)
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

-- | Pump chunks with one opening flush. An empty chunk marks the end of the body.
pumpBody :: BodyReader -> (Builder -> IO ()) -> IO () -> IO ()
pumpBody readChunk write flush = do
    opening <- readChunk
    unless (BS.null opening) $ do
        write (byteString opening)
        flush
        rest
  where
    rest :: IO ()
    rest = do
        chunk <- readChunk
        unless (BS.null chunk) $ do
            write (byteString chunk)
            rest
