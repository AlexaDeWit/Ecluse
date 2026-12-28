-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The front door's request limits and its control-plane health probes, @\/livez@ and @\/readyz@.
The request-body cap is a route concern, enforced where the only body-consuming route (publish)
reads its body.
-}
module Ecluse.Runtime.Server.Middleware (
    -- * The request limits
    RequestLimits (..),
    Overrun (..),
    requestTimeout,

    -- * Control-plane health probes
    probeApplication,

    -- * Neutral response shapes
    jsonResponse,
) where

import Control.Exception (AsyncException (ThreadKilled), throwIO)
import Data.Aeson (Value, encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Map.Strict qualified as Map
import Network.HTTP.Types (Status, hContentType, status200, status404, status503)
import Network.Wai (Application, Middleware, Request, Response, pathInfo, responseLBS)
import Network.Wai.Internal (Response (ResponseStream))

import Ecluse.Core.Deadline (Deadlines, endableTimeout, timeout)
import Ecluse.Core.Ecosystem (Ecosystem, ecosystemName)
import Ecluse.Core.Server.Readiness (
    MountReadiness (MountAwaitingFirstSync, MountReady),
    Readiness (AwaitingMounts, Latched, Routable),
    routable,
 )
import Ecluse.Core.Worker (Liveness (liveHealthy, liveLastPoll))

-- | How long one request may run, in seconds from its start.
data RequestLimits = RequestLimits
    { rlRequest :: Int
    -- ^ The bound on a request, unless its response is a stream.
    , rlDownload :: Int
    -- ^ The bound on a request whose response is a stream, which is how a package file is sent.
    }
    deriving stock (Eq, Show)

-- | The limit a request outlived, in seconds, and whether its response had begun by then.
data Overrun = Overrun
    { orLimitSeconds :: Int
    , orResponseBegan :: Bool
    }
    deriving stock (Eq, Show)

{- | End a request that outlives its limit, about one sweep late, and report it. A request with no
response yet gets an empty @503@. Once one has begun, warp closes an HTTP/1.1 connection or resets
an HTTP/2 stream, so no client takes a cut body for a whole one.

A built response keeps the shorter limit while it is written, because a listing holds its memory
charge until then.
-}
requestTimeout :: Deadlines -> RequestLimits -> (Request -> Overrun -> IO ()) -> Middleware
requestTimeout deadlines limits report app request respond = do
    began <- newIORef False
    outcome <- timeout deadlines (rlDownload limits * 1_000_000) $
        endableTimeout deadlines (rlRequest limits * 1_000_000) $ \liftRequestLimit ->
            app request $ \response -> do
                when (isStream response) liftRequestLimit
                atomicWriteIORef began True
                respond response
    case outcome of
        Just (Just received) -> pure received
        Just Nothing -> overran began (rlRequest limits)
        Nothing -> overran began (rlDownload limits)
  where
    overran began limit = do
        overrun <- Overrun limit <$> readIORef began
        report request overrun
        -- Over HTTP/2 warp resets a cut stream only for an asynchronous exception. This one ends its worker thread without a report.
        if orResponseBegan overrun then throwIO ThreadKilled else respond (responseLBS status503 [] "")

    isStream = \case
        ResponseStream{} -> True
        _ -> False

{- | The control-plane health probes, answered above any mount: @\/livez@ and @\/readyz@ from the
injected checks. Any other path is a @404@.
-}
probeApplication :: IO Readiness -> IO Liveness -> Application
probeApplication checkReady checkLiveness request respond =
    case pathInfo request of
        ["livez"] -> checkLiveness >>= respond . livenessResponse
        ["readyz"] -> checkReady >>= respond . readinessResponse
        _ -> respond notFound

{- The @\/livez@ body carries the loop's last recorded progress beside the verdict, so a
dedicated worker fleet's orchestrator can judge staleness rather than only pass or fail. -}
livenessResponse :: Liveness -> Response
livenessResponse liveness
    | liveHealthy liveness = body status200 "live"
    | otherwise = body status503 "liveness check failed"
  where
    body :: Status -> Text -> Response
    body status label =
        jsonResponse status (encode (object ["status" .= label, "lastPoll" .= liveLastPoll liveness]))

{- The body names every configured mount beside the verdict, so an operator sees which ecosystem
awaits its advisory database while the others keep serving. -}
readinessResponse :: Readiness -> Response
readinessResponse verdict = case verdict of
    Routable mounts -> withMounts readyLabel mounts
    AwaitingMounts mounts -> withMounts awaitingLabel mounts
    Latched -> statusOnly status "halted"
  where
    -- 'routable' alone decides the status, and the match decides only what the body reports.
    status = bool status503 status200 (routable verdict)
    withMounts label mounts =
        jsonResponse status (encode (object ["status" .= label, "mounts" .= mountsOf mounts]))

-- A mount reports the two words the whole verdict reports, under its configured ecosystem key.
mountsOf :: Map.Map Ecosystem MountReadiness -> Value
mountsOf mounts =
    object [Key.fromText (ecosystemName eco) .= mountLabel mount | (eco, mount) <- Map.toList mounts]

mountLabel :: MountReadiness -> Text
mountLabel = \case
    MountReady -> readyLabel
    MountAwaitingFirstSync -> awaitingLabel

readyLabel, awaitingLabel :: Text
readyLabel = "ready"
-- Only a mount that denies on the advisory database waits, so the label names what is missing and
-- which role publishes it rather than reporting a generic startup delay.
awaitingLabel = "awaiting the advisory database that ecluse pilot publishes"

-- A probe body carrying the verdict alone, for a state no mount detail explains.
statusOnly :: Status -> Text -> Response
statusOnly status label = jsonResponse status (encode (object ["status" .= label]))

-- This tier sits above the mounts, so no ecosystem shapes the body of an unmounted path.
notFound :: Response
notFound =
    responseLBS status404 [(hContentType, "text/plain; charset=utf-8")] "Not Found\n"

-- | A JSON response with the given status and body, tagged @application\/json@.
jsonResponse :: Status -> LByteString -> Response
jsonResponse status =
    responseLBS status [(hContentType, "application/json")]
