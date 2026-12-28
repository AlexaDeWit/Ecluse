-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Request shaping and response classification for artifact relays.
Response judgements precede the client response commit.
-}
module Ecluse.Core.Server.Pipeline.Tarball.Relay (
    -- * Serve mode
    ArtifactServe (..),

    -- * Shaping the upstream artifact request
    withMethod,
    withValidators,

    -- * Relaying the upstream response
    relayPrivateResult,
    privateFileStore,
    relayPublicResult,
    acceptArtifact,
    acceptPrivateArtifact,
    privateArtifactResponder,
    relayUnjudged,
    relayJudged,

    -- * Judging the public relay
    RelayVerdict (..),
    relayVerdict,
    observeRelayAnomaly,

    -- * A read that failed
    observeRelayFailure,
) where

import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (RequestHeaders, ResponseHeaders, Status, hContentType, methodHead, status404, status429, statusCode, statusIsSuccessful)

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Ecluse.Core.Fault (TransportFault (tfCause, tfDetail), renderTransportFault)
import Ecluse.Core.Fault.Http (hostPortLabel)
import Ecluse.Core.Package (PackageName, renderPackageName)
import Ecluse.Core.Registry (isAuthorisationFailure)
import Ecluse.Core.Registry.Exchange.Types (ExchangeClient)
import Ecluse.Core.Registry.FileStore (FileStore, StoreFailure (..), fileStore)
import Ecluse.Core.Registry.Public (PublicControl, ReadControl (Controlled))
import Ecluse.Core.Security (AllowedHostPorts, HostPort (HostPort), Limits (progressFloor), ProgressFloor, thgPrivateHostPort)
import Ecluse.Core.Server.Conditional (isNotModified)
import Ecluse.Core.Server.Context (Handler, PackumentDeps (pdEgressUrl, pdLimits), pdPrivateFileStore, pdTarballHostGate)
import Ecluse.Core.Server.Metadata (transportErrorCause)
import Ecluse.Core.Server.Pipeline.Internal (pipelineModule)
import Ecluse.Core.Server.Stream (RelayResponder (..), UpstreamBody (NoBody, StreamBody), UpstreamResult (..), withStoredResult, withUpstreamResultUsing)
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpPublicRelayAnomaly, mpUpstreamFetchError))
import Ecluse.Core.Telemetry.Upstream (PublicReadKind)
import Ecluse.Core.Version (Version, renderVersion)
import Katip (KatipContext, Severity (WarningS), SimpleLogPayload, katipAddContext, logFM, ls, sl)
import UnliftIO (withRunInIO)

-- | The artifact method and whether a public admit enqueues a mirror job.
data ArtifactServe
    = -- | A @GET@: stream the artifact body through, enqueuing a mirror job on a public admit.
      ServeFull
    | -- | Probe with @HEAD@ without streaming bytes or enqueuing a mirror job.
      ServeHead

-- | Tag an upstream artifact request with the serve mode's method. 'ServeFull' keeps the @GET@.
withMethod :: ArtifactServe -> HTTP.Request -> HTTP.Request
withMethod = \case
    ServeFull -> id
    ServeHead -> \req -> req{HTTP.method = methodHead}

-- | Forward conditional validators so upstream can answer @304@.
withValidators :: RequestHeaders -> HTTP.Request -> HTTP.Request
withValidators validators req =
    req{HTTP.requestHeaders = validators <> HTTP.requestHeaders req}

{- | Relay a private file in the serve mode, following the registry's one redirect to its file store. A
registry that declares a store is asked with @GET@ for a @HEAD@ too, since the address it answers with is
signed for one method. A file's body is then left unread.
-}
relayPrivateResult ::
    PackumentDeps ->
    RequestHeaders ->
    ArtifactServe ->
    ExchangeClient ->
    HTTP.Request ->
    RelayResponder response ->
    Handler (UpstreamResult ((), response))
relayPrivateResult deps validators mode client request responder = do
    store <- fileStoreAmong deps (if fromPrivate then pdPrivateFileStore deps else Nothing) validators
    liftIO (withStoredResult store client (progressFloor (pdLimits deps)) shaped (upstreamBody mode) acceptPrivateArtifact relayUnjudged responder)
  where
    fromPrivate = Just (HostPort (T.toLower (decodeUtf8 (HTTP.host request))) (fromIntegral (HTTP.port request))) == thgPrivateHostPort (pdTarballHostGate deps)
    shaped = withValidators validators (if fromPrivate && isJust (pdPrivateFileStore deps) then request else withMethod mode request)

-- | The mount's private file store, with a warning for each redirected read that fails.
privateFileStore :: PackumentDeps -> RequestHeaders -> Handler FileStore
privateFileStore deps = fileStoreAmong deps (pdPrivateFileStore deps)

fileStoreAmong :: PackumentDeps -> Maybe AllowedHostPorts -> RequestHeaders -> Handler FileStore
fileStoreAmong deps hosts validators = withRunInIO $ \run -> pure (fileStore (pdEgressUrl deps) hosts (\host -> run . failed host) validators)
  where
    failed host failure =
        katipAddContext (sl "module" pipelineModule <> sl "host" host) $
            logFM WarningS $ case failure of
                StoreUnknown -> "the private registry redirected a file read to a host that is not its known file store, so the read failed"
                StoreAnswered code -> ls ("the private registry's file store answered " <> show code <> ", so the read failed" :: Text)
                StoreOversized -> "the private registry's file store sent more than the read accepts, so the read failed"
                StoreUnreachable fault -> ls ("the private registry's file store could not be read, so the read failed: " <> renderTransportFault fault)

-- | Relay a public artifact or companion after shared authority admission.
relayPublicResult :: PublicControl -> PublicReadKind -> ArtifactServe -> ExchangeClient -> ProgressFloor -> HTTP.Request -> (Status -> Bool) -> (Status -> ResponseHeaders -> IO (Status, ResponseHeaders, verdict)) -> RelayResponder response -> IO (UpstreamResult (verdict, response))
relayPublicResult control kind mode client progress request = withUpstreamResultUsing (Controlled control kind) client progress request (upstreamBody mode)

upstreamBody :: ArtifactServe -> UpstreamBody
upstreamBody = \case
    ServeFull -> StreamBody
    ServeHead -> NoBody

-- | A successful artifact response, including a matching conditional validator.
acceptArtifact :: Status -> Bool
acceptArtifact s = statusIsSuccessful s || isNotModified s

-- | Private authorisation failures commit a local refusal instead of allowing public fallback.
acceptPrivateArtifact :: Status -> Bool
acceptPrivateArtifact status = acceptArtifact status || isAuthorisationFailure (statusCode status)

-- | Replace private access refusals without invoking either upstream responder.
privateArtifactResponder :: (Status -> IO result) -> (response -> result) -> RelayResponder response -> RelayResponder result
privateArtifactResponder refuse admitted responder =
    RelayResponder
        (\status headers body -> answer status (relayStreamResponse responder status headers body))
        (\status headers -> answer status (relayEmptyResponse responder status headers))
  where
    answer status response
        | isAuthorisationFailure (statusCode status) = refuse status
        | otherwise = admitted <$> response

-- | Forward private headers without the public leg's anomaly scan.
relayUnjudged :: Status -> ResponseHeaders -> IO (Status, ResponseHeaders, ())
relayUnjudged status headers = pure (status, forwardedHeaders headers, ())

-- | Judge public headers before committing the response.
relayJudged :: Status -> ResponseHeaders -> IO (Status, ResponseHeaders, RelayVerdict)
relayJudged status headers = pure (status, forwardedHeaders headers, relayVerdict status headers)

-- Hop-by-hop headers stay with the upstream connection, and the upstream's @Server@ stays behind as
-- the listener names no server of its own, so neither protocol passes on the upstream's server name.
forwardedHeaders :: ResponseHeaders -> ResponseHeaders
forwardedHeaders = filter (not . withheld . fst)
  where
    withheld name = name == "Transfer-Encoding" || name == "Connection" || name == "Server"

-- | What the public leg relayed, judged at relay time from the status and headers alone.
data RelayVerdict
    = -- | A success whose headers look like the admitted artifact. A relayed @304@ counts.
      RelayedArtifact
    | -- | A success that does not look like an artifact. Carries a bounded reason.
      RelayedOddShape Text
    | -- | A non-success passed through verbatim. Carries the status.
      RelayedNonSuccess Status
    deriving stock (Eq, Show)

-- | Judge one public relay from its status and headers alone.
relayVerdict :: Status -> ResponseHeaders -> RelayVerdict
relayVerdict status headers
    | isNotModified status = RelayedArtifact
    | not (statusIsSuccessful status) = RelayedNonSuccess status
    | Just contentType <- snd <$> find ((== hContentType) . fst) headers
    , textualContentType contentType =
        RelayedOddShape ("a success carrying a non-artifact content type: " <> decodeUtf8 contentType)
    | otherwise = RelayedArtifact
  where
    textualContentType raw =
        "text/" `BS.isPrefixOf` raw || "application/json" `BS.isPrefixOf` raw

-- | Count bounded anomaly classes and log their unbounded detail.
observeRelayAnomaly :: forall m. (KatipContext m) => MetricsPort -> PackageName -> Version -> RelayVerdict -> m ()
observeRelayAnomaly metrics name version = \case
    RelayedArtifact -> pass
    RelayedOddShape reason -> record Metric.RelayOddShape ("the public upstream answered a success that does not look like the admitted artifact: " <> reason)
    RelayedNonSuccess status -> record Metric.RelayNonSuccess ("the public upstream answered a non-success: HTTP " <> show (statusCode status))
  where
    record :: Metric.RelayAnomaly -> Text -> m ()
    record cls message = do
        liftIO (mpPublicRelayAnomaly metrics cls)
        katipAddContext payload (logFM WarningS (ls message))
    payload =
        sl "module" pipelineModule
            <> sl "package" (renderPackageName name)
            <> sl "version" (renderVersion version)

{- | Count a file read the upstream refused or never answered, and warn with the host it went to. A 404 is an absence, and
a cooling host has already been reported. A public 429 and the file store's own failures warn where they are seen.
-}
observeRelayFailure :: forall m a. (KatipContext m) => MetricsPort -> Metric.Upstream -> PackageName -> Version -> HTTP.Request -> UpstreamResult a -> m ()
observeRelayFailure metrics upstream name version request = \case
    UpstreamRelayed _ -> pass
    UpstreamCooling _ -> pass
    UpstreamRejected status _
        | status == status404 -> pass
        | otherwise -> do
            count Metric.UpstreamStatus
            unless (upstream == Metric.Public && status == status429) $
                warn (sl "status" (statusCode status)) "the upstream refused a file read, so the download failed"
    UpstreamTransportFailure fault -> do
        count (transportErrorCause (tfCause fault))
        warn
            (sl "transportCause" (show (tfCause fault) :: Text) <> sl "transportDetail" (tfDetail fault))
            "a file read could not reach the upstream, so the download failed"
    UpstreamStoreRejected _ _ -> count Metric.UpstreamStatus
    UpstreamStoreUnreachable fault -> count (transportErrorCause (tfCause fault))
  where
    count :: Metric.Cause -> m ()
    count = liftIO . mpUpstreamFetchError metrics upstream
    warn :: SimpleLogPayload -> Text -> m ()
    warn detail message = katipAddContext (payload <> detail) (logFM WarningS (ls message))
    payload =
        sl "module" pipelineModule
            <> sl "package" (renderPackageName name)
            <> sl "version" (renderVersion version)
            <> sl "upstream" (hostPortLabel (decodeUtf8 (HTTP.host request)) (HTTP.port request))
