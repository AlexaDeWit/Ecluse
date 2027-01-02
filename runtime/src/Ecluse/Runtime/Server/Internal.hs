-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The dispatch, the request perimeter and the listener behind "Ecluse.Runtime.Server", which
documents the front door and re-exports the curated surface. Importing this module opts out of
that stability promise, the convention @text@ and @bytestring@ use, so production code imports
the public one.
-}
module Ecluse.Runtime.Server.Internal (
    -- * The WAI application
    ServerConfig (..),
    mkServerConfig,
    defaultPort,
    MountBinding (..),
    application,
    tracedApplication,

    -- * Running the server
    runWarp,
    listenerSettings,
    serveBound,
    proxyListener,
    serverModule,
    listeningPrefix,
    raceServerAgainstLoop,
    probeApplication,
    probeOnlyApplication,

    -- * The typed request perimeter
    perimeterGuard,

    -- * Graceful shutdown
    ShutdownDrainTimeout (..),
    defaultShutdownDrainTimeout,

    -- * Local-dev immediate halt
    InteractiveHalt (..),
    defaultInteractiveHalt,
    withInteractiveHalt,

    -- * Middleware
    serverMiddleware,
    servedLimits,
    logOverrun,
) where

import Data.List (dropWhileEnd)
import Data.Streaming.Network (bindPortTCP)
import Katip (LogEnv, Severity (ErrorS, InfoS, WarningS), SimpleLogPayload, katipAddContext, logFM, ls, runKatipContextT, sl)
import Network.HTTP.Types (Method, status500)
import Network.HTTP.Types.Header (RequestHeaders)
import Network.Socket (close, setCloseOnExecIfNeeded, socketPort, withFdSocket, withSocketsDo)
import Network.Wai (Application, Middleware, Request, Response, ResponseReceived, pathInfo, rawPathInfo, requestHeaders, requestMethod)
import Network.Wai.Handler.Warp qualified as Warp
import System.Posix.Signals qualified as Posix
import UnliftIO (MonadUnliftIO)
import UnliftIO.Async (race_)
import UnliftIO.Exception (bracket, catchAny, throwIO)

import Ecluse.Core.Deadline (Deadlines)
import Ecluse.Core.Security (downloadTimeoutSeconds, requestTimeoutSeconds)
import Ecluse.Core.Server.Context (
    Handler,
    MountBinding (..),
    RequestCtx (RequestCtx, ctxRuntime),
    ResponseAction (AnswerLocally, AnswerRefusal, RunPipeline),
    RouteAction (RouteAction),
    ServeRuntime (srMetrics),
    pdHelp,
    runHandler,
 )
import Ecluse.Core.Server.Contract (responseToWai)
import Ecluse.Core.Server.Fault (RequestFault (rqCause, rqDetail), classifyEscape)
import Ecluse.Core.Server.Pipeline.Internal (pipelineModule)
import Ecluse.Core.Server.Readiness (Readiness, alwaysReady)
import Ecluse.Core.Telemetry.Record (MetricsPort (mpRequestPerimeterFault))
import Ecluse.Core.Worker (Liveness, alwaysLive)
import Ecluse.Runtime.Env (Env, envDdContext, envDeadlines, envLogEnv, envTelemetry, serveRuntimeOf)
import Ecluse.Runtime.Log (moduleField, moduleLog)
import Ecluse.Runtime.Server.Halt (
    InteractiveHalt (..),
    defaultInteractiveHalt,
    withInteractiveHalt,
 )
import Ecluse.Runtime.Server.Middleware (
    Overrun (orLimitSeconds, orResponseBegan),
    RequestLimits (RequestLimits, rlDownload, rlRequest),
    jsonResponse,
    probeApplication,
    requestTimeout,
 )
import Ecluse.Runtime.Telemetry.Correlation (ddPayloadNow)
import Ecluse.Runtime.Telemetry.Tracing (telemetryWaiMiddleware)

{- | The settings the web layer needs to serve that the composition-root 'Env' does not carry.
Not the request-body cap: the publish route bounds its own body as a value.
-}
data ServerConfig = ServerConfig
    { scPort :: Int
    -- ^ The TCP port @warp@ listens on.
    , scMounts :: [MountBinding]
    {- ^ The mounts served. The first whose prefix matches the request's leading segments
    wins, and a path under no mount is the neutral @404@.
    -}
    , scDrainTimeout :: ShutdownDrainTimeout
    {- ^ How long the graceful drain waits for in-flight requests and in-progress
    artifact streams to finish before the process exits ('defaultShutdownDrainTimeout').
    -}
    , scCheckReady :: IO Readiness
    {- ^ The readiness verdict the composition root installs, which @\/readyz@ renders. Each
    mount's flip is one way, so readiness never flaps a pod out of rotation.
    -}
    , scCheckLive :: IO Liveness
    {- ^ The liveness check @\/livez@ answers from, beyond the listener itself. A worker
    heartbeat is wired here only when a worker runs, so a serve-only deployment stays live.
    -}
    , scOnException :: Maybe Request -> SomeException -> IO ()
    {- ^ @warp@'s exception hook, for a post-commit escape the request perimeter rethrew or a
    fault in warp's own connection handling. The 'mkServerConfig' default is inert.
    -}
    }

{- | Build a 'ServerConfig' over the mount bindings on 'defaultPort'. There is no built-in
mount: the web layer serves only the ecosystems the composition root binds here.
-}
mkServerConfig :: [MountBinding] -> ServerConfig
mkServerConfig mounts =
    ServerConfig
        { scPort = defaultPort
        , scMounts = mounts
        , scDrainTimeout = defaultShutdownDrainTimeout
        , scCheckReady = pure alwaysReady
        , scCheckLive = pure alwaysLive
        , scOnException = \_ _ -> pass
        }

-- | The conventional npm proxy listen port (4873), the 'mkServerConfig' default.
defaultPort :: Int
defaultPort = 4873

{- | The bound on the graceful drain, in seconds. The server stops accepting connections,
waits this long for in-flight requests and artifact streams, then exits regardless.
-}
newtype ShutdownDrainTimeout = ShutdownDrainTimeout Int
    deriving stock (Eq, Show)

{- | The default graceful-drain bound: 30 seconds. It covers an in-flight metadata fetch or
a moderate artifact stream, and stops a stuck request pinning the old instance.
-}
defaultShutdownDrainTimeout :: ShutdownDrainTimeout
defaultShutdownDrainTimeout = ShutdownDrainTimeout 30

{- | The proxy's WAI 'Application': the request dispatch under the cross-cutting
middleware stack ('serverMiddleware').
-}
application :: ServerConfig -> Env -> Application
application cfg env = serverMiddleware (envDeadlines env) (logOverrun env) (dispatch cfg env)

{- | The WAI 'Application' of a role that serves the health probes and nothing else. Every
path outside @\/livez@ and @\/readyz@ is the neutral @404@.
-}
probeOnlyApplication :: Deadlines -> ServerConfig -> IO Application
probeOnlyApplication deadlines cfg = pure (serverMiddleware deadlines (\_ _ -> pass) (probesOf cfg))

probesOf :: ServerConfig -> Application
probesOf cfg = probeApplication (scCheckReady cfg) (scCheckLive cfg)

{- | 'application' with the OpenTelemetry server-span middleware wrapped __outermost__, so
one server span covers the whole request. The wrapper is 'id' when telemetry is off.
-}
tracedApplication :: ServerConfig -> Env -> IO Application
tracedApplication cfg env = do
    traceMiddleware <- telemetryWaiMiddleware (envTelemetry env)
    pure (traceMiddleware (application cfg env))

{- Route a request: the first matching mount wins, and every other path falls to the
health probes, which answer @\/livez@ and @\/readyz@ and give the rest the neutral @404@.
-}
dispatch :: ServerConfig -> Env -> Application
dispatch cfg env request respond =
    case matchMount (requestMethod request) (requestHeaders request) (scMounts cfg) (pathInfo request) of
        Just (binding, action) -> serve env binding action request respond
        Nothing -> probesOf cfg request respond

{- Carry out the action the matched mount's router named. A 'RunPipeline' action runs
under the typed request perimeter, over the 'RequestCtx' this function builds once.
-}
serve :: Env -> MountBinding -> RouteAction -> Request -> (Response -> IO ResponseReceived) -> IO ResponseReceived
serve env binding (RouteAction contract action) request respond =
    case action of
        AnswerLocally answer -> send answer
        -- This is where a route's own refusal meets the mount's help message: the table decides
        -- the refusal, and the binding beside it renders the body.
        AnswerRefusal render -> send (render (pdHelp (bindingPackumentDeps binding)))
        RunPipeline fallback handler ->
            perimeterGuard
                (observePerimeterFault env ctx request)
                send
                fallback
                (runInRequest env ctx . handler request)
  where
    send value = respond (responseToWai contract value)

    ctx :: RequestCtx
    ctx = RequestCtx (serveRuntimeOf env) binding

-- Discharge a 'Handler' to 'IO' over the per-request context, so every line a request logs carries
-- its trace correlation and a @module@: the log site's own, or else the pipeline's.
runInRequest :: Env -> RequestCtx -> Handler a -> IO a
runInRequest env ctx action = do
    dd <- ddPayloadNow (envDdContext env)
    runHandler (envLogEnv env) (moduleField pipelineModule <> dd) ctx action

-- Record an escaped pre-commit fault on the metric and the audit line, both before the
-- perimeter answers its neutral fallback.
observePerimeterFault :: Env -> RequestCtx -> Request -> RequestFault -> IO ()
observePerimeterFault env ctx request fault = do
    mpRequestPerimeterFault (srMetrics (ctxRuntime ctx)) (rqCause fault)
    runInRequest env ctx . katipAddContext (perimeterPayload request fault) $
        logFM ErrorS "the request perimeter answered an escaped pre-commit fault with the neutral 500"

-- The fields mirror the denial audit line, so an operator triages both surfaces with one vocabulary.
perimeterPayload :: Request -> RequestFault -> SimpleLogPayload
perimeterPayload request fault =
    moduleField serverModule
        <> sl "path" (decodeUtf8 (rawPathInfo request) :: Text)
        <> sl "perimeterCause" (show (rqCause fault) :: Text)
        <> sl "perimeterDetail" (rqDetail fault)

{- | Run one route's handler behind a commit-tracking respond, catching __synchronous__ escapes
only. Pre-commit one answers the neutral fallback with no detail, post-commit it rethrows.
-}
perimeterGuard ::
    -- | Observe a classified pre-commit fault (the metric and the audit line).
    (RequestFault -> IO ()) ->
    -- | The route-scoped response continuation.
    (response -> IO ResponseReceived) ->
    -- | The route's declared neutral pre-commit fallback.
    response ->
    -- | The route's handler, discharged to 'IO', awaiting the tracked respond.
    ((response -> IO ResponseReceived) -> IO ResponseReceived) ->
    IO ResponseReceived
perimeterGuard observeFault respond fallback handlerOn = do
    committed <- newIORef False
    let respondCommitted response = do
            atomicWriteIORef committed True
            respond response
    handlerOn respondCommitted `catchAny` \escape -> do
        wasCommitted <- readIORef committed
        if wasCommitted
            then throwIO escape
            else do
                observeFault (classifyEscape escape)
                respond fallback

{- Match a request path to a mount: the first binding whose prefix the path begins with, paired
with the action its router names. A prefix matches with or without a trailing slash.
-}
matchMount :: Method -> RequestHeaders -> [MountBinding] -> [Text] -> Maybe (MountBinding, RouteAction)
matchMount method headers mounts segments = asum (map match mounts)
  where
    {- The method and the headers are part of the mapping: the npm router tells a @PUT@ publish
    from a @GET@ over one path, and a media-typed route refuses a client that admits none. -}
    match :: MountBinding -> Maybe (MountBinding, RouteAction)
    match binding =
        (binding,) . bindingRouter binding method headers
            <$> stripPrefixSegments (toList (bindingPrefix binding)) segments

-- Strip a mount's prefix segments off the front of a request path. The first equation is the
-- base case a fully-consumed prefix reaches, which is where the trailing slash is dropped.
stripPrefixSegments :: [Text] -> [Text] -> Maybe [Text]
stripPrefixSegments [] segs = Just (dropTrailingSlashes segs)
stripPrefixSegments (p : ps) (s : ss)
    | p == s = stripPrefixSegments ps ss
stripPrefixSegments _ _ = Nothing

-- A trailing slash arrives as an empty final segment (@\/npm\/@ as @["npm",""]@). An
-- internal empty segment is left untouched for the router to reject.
dropTrailingSlashes :: [Text] -> [Text]
dropTrailingSlashes = dropWhileEnd (== "")

{- | The cross-cutting stack around the proxy 'Application'. The body cap is not a middleware:
it would throw across the request perimeter, and @Autohead@ and @Gzip@ fight streaming. No
middleware rewrites the client address from @X-Forwarded-For@, so @remoteHost@ stays the socket
peer that no request header can set.
-}
serverMiddleware :: Deadlines -> (Request -> Overrun -> IO ()) -> Middleware
serverMiddleware deadlines = requestTimeout deadlines servedLimits

-- | The limits every listener runs under.
servedLimits :: RequestLimits
servedLimits = RequestLimits{rlRequest = requestTimeoutSeconds, rlDownload = downloadTimeoutSeconds}

-- | Log a request that a limit ended, naming the limit and its path.
logOverrun :: Env -> Request -> Overrun -> IO ()
logOverrun env request overrun = do
    dd <- ddPayloadNow (envDdContext env)
    runKatipContextT (envLogEnv env) (dd <> payload) mempty $
        logFM WarningS (ls ("a request reached the " <> show (orLimitSeconds overrun) <> "-second limit, " <> ending))
  where
    payload = moduleField serverModule <> sl "path" (decodeUtf8 (rawPathInfo request) :: Text)
    ending :: Text
    ending
        | orResponseBegan overrun = "so its response was cut short"
        | otherwise = "so it got an empty 503"

{- | Serve the application built from the config until @SIGTERM@ or @SIGINT@, then let @warp@
finish in-flight requests within 'scDrainTimeout'. On a TTY, Ctrl-D halts at once.
-}
runWarp :: LogEnv -> Text -> ServerConfig -> (ServerConfig -> IO Application) -> IO ()
runWarp logEnv listener cfg getApp = do
    app <- getApp cfg
    withInteractiveHalt defaultInteractiveHalt (serveBound logEnv listener (listenerSettings cfg) app)

-- | The @warp@ settings 'runWarp' serves under.
listenerSettings :: ServerConfig -> Warp.Settings
listenerSettings cfg =
    Warp.setPort (scPort cfg)
        -- An empty name omits the Server header over HTTP/1.1 and leaves it empty over HTTP/2,
        -- so no response names the warp version.
        . Warp.setServerName ""
        . Warp.setInstallShutdownHandler installShutdownHandler
        . Warp.setGracefulShutdownTimeout (Just timeoutSecs)
        -- Count every read of an HTTP/1.1 connection in use as activity. At warp's default of 2 KiB
        -- a smaller request answered within a second does not count, and warp closes the connection.
        . Warp.setSlowlorisSize 1
        . Warp.setOnException (scOnException cfg)
        -- Defence in depth for a fault with no mount context, from a middleware or
        -- warp itself: a neutral 500 with no detail. A handler escape never gets here.
        . Warp.setOnExceptionResponse (const onExceptionResponse)
        $ Warp.defaultSettings
  where
    ShutdownDrainTimeout timeoutSecs = scDrainTimeout cfg

-- | Bind as 'Warp.runSettings' does, log the bound port, then serve.
serveBound :: LogEnv -> Text -> Warp.Settings -> Application -> IO ()
serveBound logEnv listener settings app =
    withSocketsDo $
        bracket (bindPortTCP (Warp.getPort settings) (Warp.getHost settings)) close $ \socket -> do
            withFdSocket socket setCloseOnExecIfNeeded
            port <- socketPort socket
            Warp.runSettingsSocket (Warp.setBeforeMainLoop (announce port) settings) socket app
  where
    announce port = moduleLog logEnv serverModule InfoS (listeningPrefix listener <> show (fromIntegral port :: Int))

-- | The proxy's listener name, which starts the line it logs once bound.
proxyListener :: Text
proxyListener = "proxy"

-- | The @module@ field of the front door's own lines, named for the public module so an operator's saved filter keeps matching.
serverModule :: Text
serverModule = "Ecluse.Runtime.Server"

-- | The start of the line a named listener logs once bound, followed by the port.
listeningPrefix :: Text -> Text
listeningPrefix listener = listener <> " listening on port "

-- The neutral response for a fault that escapes to warp's own handler (see 'runWarp'):
-- a deny-shaped 500 carrying no exception detail.
onExceptionResponse :: Response
onExceptionResponse = jsonResponse status500 "{\"error\":\"internal server error\"}"

{- On @SIGTERM@ or @SIGINT@, close the listening socket: @warp@ refuses new connections and closes each
connection after its current response. 'CatchOnce' leaves each signal's second delivery to the runtime.
-}
installShutdownHandler :: IO () -> IO ()
installShutdownHandler closeSocket =
    traverse_ install [Posix.sigTERM, Posix.sigINT]
  where
    install sig = Posix.installHandler sig (Posix.CatchOnce closeSocket) Nothing

{- | Race a server arm against a never-returning background loop, the single-process shutdown
shape. 'race_' is the invariant: 'concurrently_' would wait forever, brackets un-unwound.
-}
raceServerAgainstLoop :: (MonadUnliftIO m) => m () -> m () -> m ()
raceServerAgainstLoop = race_
