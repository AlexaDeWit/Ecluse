-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
-- SPDX-License-Identifier: MIT

-- | Discovery and per-gem Compact Index responses retain current caller authority.
module Ecluse.Core.Registry.RubyGems.Handlers.CompactIndex (serveDirectory, serveInfo) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.ByteArray.Encoding (Base (Base64), convertToBase)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Network.Wai (Request, ResponseReceived)
import UnliftIO (evaluate, withRunInIO)

import Ecluse.Core.Credential (ClientCredential)
import Ecluse.Core.Package (PackageName)
import Ecluse.Core.Registry (FetchFault (FetchBoundExceeded))
import Ecluse.Core.Registry.CachedDocument (rubyGemsCached)
import Ecluse.Core.Registry.Exchange.Types (ExchangeClient)
import Ecluse.Core.Registry.Metadata (MetadataError (..))
import Ecluse.Core.Registry.Public (ReadControl (..))
import Ecluse.Core.Registry.Request (BaseRequest, baseRequestUrl)
import Ecluse.Core.Registry.RubyGems.Directory
import Ecluse.Core.Registry.RubyGems.Directory.Fetch (fetchDirectoryWith)
import Ecluse.Core.Registry.RubyGems.Document (GemDocument (..), GemRow (..))
import Ecluse.Core.Registry.RubyGems.Handlers.Budget (newNativeDocumentBudget, newNativeReadBudget, withNativeRequest)
import Ecluse.Core.Registry.RubyGems.Route.Response (RubyResponse, rubyReplies)
import Ecluse.Core.Registry.RubyGems.Serving (serialiseRubyGemsDocument)
import Ecluse.Core.Security (BodyLimit (MetadataBodyLimit), LimitError (BodyTooLarge), Limits (..))
import Ecluse.Core.Security.Egress (registryUrlText)
import Ecluse.Core.Server.Admission.Meter (ChargePart, MemoryTicket, awaitingFlight, charge, chargePart, newChargePart, newChargeRegion, servingPart, stepDown)
import Ecluse.Core.Server.Cache (resolveDirectory)
import Ecluse.Core.Server.Cache.Types (directoryKey)
import Ecluse.Core.Server.Context
import Ecluse.Core.Server.Metadata (metadataErrorCause, recordedFetchAs)
import Ecluse.Core.Server.Pipeline.Diagnostics (logDirectoryFailure, logDirectoryInvalidEntries)
import Ecluse.Core.Server.Pipeline.Origin (ReadFailure (ReadInvalid, ReadUnavailable), metadataReadFailure, publicSource)
import Ecluse.Core.Server.Pipeline.Packument (AdmittedDocument (adDocument, adPublicFailure), PackumentReplies (..), answerDigestedMetadataBytes, mapPackumentReplies, withObservedAdmittedDocument)
import Ecluse.Core.Server.Pipeline.Packument.Replies (uncacheable)
import Ecluse.Core.Server.Pipeline.Shared (flightOf, forwardedCredential, retryAfterHeaders, withListingAdmission)
import Ecluse.Core.Server.Response (Refusal, mkRefusal)
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpServeDecision))
import Ecluse.Core.Telemetry.Span (TracingPort)
import Ecluse.Core.Telemetry.Upstream (PublicReadKind (Listing))

-- | Share admission and a whole-request deadline across discovery and response assembly, recording one serve decision.
serveDirectory :: Request -> (RubyResponse -> IO ResponseReceived) -> Handler ResponseReceived
serveDirectory request respond =
    withNativeRequest
        withListingAdmission
        request
        (liftIO . respond)
        (const (Metric.Unavailable, directoryFailure (MetadataHttpFailure 503 Nothing)))
        (answerDirectory request)
        ( \(decision, response) -> do
            metrics <- asks (srMetrics . ctxRuntime)
            liftIO (mpServeDecision metrics decision *> respond response)
        )

-- A private fault answers before any public read. A public fault keeps the private rows unless it breached a bound.
answerDirectory :: Request -> MemoryTicket -> PackumentDeps -> Handler (Metric.Decision, RubyResponse)
answerDirectory request ticket deps = do
    privateRead <- liftIO (newChargePart ticket)
    publicRead <- liftIO (newChargePart ticket)
    private <- readPrivateDirectory request deps privateRead
    case private of
        Left fault -> pure (privateDecision fault, privateDirectoryFailure fault)
        Right privateView -> do
            public <- readPublicDirectory ticket deps publicRead
            case (public, privateView) of
                (Left fault, Just own) | not (boundBreach fault) && not (BS.null (directoryBytes own)) -> answerBody uncacheable [publicRead] ("---\n" <> directoryBytes own)
                (Left fault, _) -> pure (Metric.Unavailable, directoryFailure fault)
                (Right shared, _) -> do
                    let privateBytes = maybe 0 (BS.length . directoryBytes) privateView
                    if BS.length (directoryBytes shared) + privateBytes + 4 > maxMetadataBytes limits
                        then pure (Metric.Unavailable, directoryFailure (MetadataBoundExceeded (BodyTooLarge (MetadataBodyLimit (maxMetadataBytes limits)))))
                        else do
                            liftIO (charge ticket (2 * (directoryWeight shared + privateBytes) + maybe 0 (directoryMergeWorkspace shared) privateView + 4096))
                            let merged = maybe shared (mergeDirectories shared) privateView
                            answerBody id [privateRead, publicRead] ("---\n" <> directoryBytes merged)
  where
    limits = pdLimits deps
    -- Once the body exists nothing reaches the released reads' views, so their charges go back before it is sent.
    answerBody keeping released body = do
        bytes <- evaluate body
        liftIO (traverse_ (`stepDown` 0) released)
        (if overMetadataBound deps bytes then Metric.Unavailable else Metric.Admit,) <$> answerCompact (keeping rubyReplies) deps ticket request bytes
    -- A private refusal denies, as on a package read. Any other private fault is unavailable.
    privateDecision = \case
        MetadataAuthorisationFailure _ -> Metric.Deny
        _ -> Metric.Unavailable

-- The caller's credential reads private discovery on every request, outside shared retention.
readPrivateDirectory :: Request -> PackumentDeps -> ChargePart -> Handler (Either MetadataError (Maybe GemDirectory))
readPrivateDirectory request deps privateRead = case pdPrivateBase deps of
    Nothing -> pure (Right Nothing)
    Just base -> do
        runtime <- asks ctxRuntime
        mount <- asks ctxMount
        let source = DirectorySource RejectMalformedRows (srPrivateClient runtime) Uncontrolled base (forwardedCredential mount request)
        withRunInIO $ \runInIO -> fmap Just <$> fetchDirectory runInIO (srTracing runtime) (chargePart privateRead) (pdLimits deps) source

-- Only the flight leader fetches, records the fetch and logs. Followers and retained snapshots do neither.
readPublicDirectory :: MemoryTicket -> PackumentDeps -> ChargePart -> Handler (Either MetadataError GemDirectory)
readPublicDirectory ticket deps publicRead = do
    runtime <- asks ctxRuntime
    let source = DirectorySource DropMalformedRows (srPublicClient runtime) (Controlled (srPublicControl runtime) Listing) (pdPublicBase deps) Nothing
    withRunInIO $ \runInIO ->
        awaitingFlight ticket flight $
            resolveDirectory (srMetrics runtime) (srMetadataCache runtime) key $
                recordedFetchAs directoryErrorCause (srMetrics runtime) Metric.Public $
                    fetchDirectory runInIO (srTracing runtime) (chargePart (servingPart flight publicRead)) limits source
  where
    limits = pdLimits deps
    key = directoryKey (publicSource deps) (maxMetadataBytes limits)
    flight = flightOf key

-- A directory 404 leaves discovery without its source, so it is a failure and not an absence.
directoryErrorCause :: MetadataError -> Metric.Cause
directoryErrorCause = \case
    MetadataAbsent -> Metric.UpstreamStatus
    fault -> metadataErrorCause fault

-- A public directory past its byte bound or name ceiling refuses the request, as an exceeded npm input bound does.
boundBreach :: MetadataError -> Bool
boundBreach = \case
    MetadataBoundExceeded _ -> True
    MetadataFetch (FetchBoundExceeded _) -> True
    _ -> False

-- | Per-gem admission preserves exact winning installation rows and archive checksums.
serveInfo :: PackageName -> Request -> (RubyResponse -> IO ResponseReceived) -> Handler ResponseReceived
serveInfo name request respond =
    withNativeRequest
        withListingAdmission
        request
        (liftIO . respond)
        (const (directoryFailure (MetadataHttpFailure 503 Nothing)))
        ( \ticket deps -> do
            observe <- liftIO (newNativeReadBudget (maxMetadataBytes (pdLimits deps)))
            check <- liftIO (newNativeDocumentBudget (maxMetadataBytes (pdLimits deps)) (Left (directoryFailure MetadataUndecodable)))
            selected <-
                withObservedAdmittedDocument
                    (mapPackumentReplies Left rubyReplies)
                    ticket
                    observe
                    check
                    Nothing
                    name
                    request
                    Nothing
                    ( \admitted -> pure $ case snd rubyGemsCached (adDocument admitted) of
                        Nothing -> Left (directoryFailure MetadataUndecodable)
                        Just document -> Right (admitted, document)
                    )
            case selected of
                Left refusal -> pure refusal
                Right (admitted, document) -> do
                    let size = BS.length (gemHeader document) + sum [BS.length (grSource row) + 1 | row <- gemRows document]
                    liftIO (charge ticket (2 * size + 4096))
                    case serialiseRubyGemsDocument (adDocument admitted) of
                        Left _ -> pure (directoryFailure MetadataUndecodable)
                        Right encoded -> answerCompact (if isJust (adPublicFailure admitted) then uncacheable rubyReplies else rubyReplies) deps ticket request (LBS.toStrict encoded)
        )
        (liftIO . respond)

-- One directory source: its malformed-row policy, transport, read control, base and the caller's credential, if any.
data DirectorySource = DirectorySource MalformedRows ExchangeClient ReadControl BaseRequest (Maybe ClientCredential)

-- Public discovery drops a malformed row, as merged listings drop a malformed entry. Private discovery fails on one.
data MalformedRows = DropMalformedRows | RejectMalformedRows

-- Read one directory inside the metadata fetch and decode spans, and log its failure or dropped rows under the source's authority.
fetchDirectory :: (Handler () -> IO ()) -> TracingPort -> (Int -> IO ()) -> Limits -> DirectorySource -> IO (Either MetadataError GemDirectory)
fetchDirectory runInIO tracing pay limits (DirectorySource policy client control base credential) = do
    workspace <- newChargeRegion pay
    result <- fetchDirectoryWith tracing control client limits base credential (directorySteps workspace)
    let parsed = result >>= keptUnder policy
        origin = registryUrlText (baseRequestUrl base)
    case parsed of
        Left fault -> runInIO (logDirectoryFailure origin fault)
        Right directory -> unless (null (readDropped directory)) (runInIO (logDirectoryInvalidEntries origin (readDropped directory)))
    pure (readDirectory <$> parsed)

-- A read that dropped a row fails when its policy rejects malformed rows, or when no row survived.
keptUnder :: MalformedRows -> DirectoryRead -> Either MetadataError DirectoryRead
keptUnder policy parsed
    | null (readDropped parsed) = Right parsed
    | DropMalformedRows <- policy, not (BS.null (directoryBytes (readDirectory parsed))) = Right parsed
    | otherwise = Left MetadataUndecodable

answerCompact :: PackumentReplies RubyResponse -> PackumentDeps -> MemoryTicket -> Request -> ByteString -> Handler RubyResponse
answerCompact base deps ticket request bytes
    | overMetadataBound deps bytes = pure (directoryFailure (MetadataBoundExceeded (BodyTooLarge (MetadataBodyLimit (maxMetadataBytes (pdLimits deps))))))
    | otherwise = answerDigestedMetadataBytes replies deps ticket request digest bytes
  where
    -- One SHA-256 serves the strong ETag and Repr-Digest, which Bundler checks against the decoded native file.
    digest = hash bytes :: Digest SHA256
    reprDigest = "sha-256=\"" <> (convertToBase Base64 digest :: ByteString) <> "\""
    replies =
        base
            { packumentOk = \headers -> packumentOk base (("Repr-Digest", reprDigest) : headers)
            , packumentNotModified = \headers -> packumentNotModified base (("Repr-Digest", reprDigest) : headers)
            }

overMetadataBound :: PackumentDeps -> ByteString -> Bool
overMetadataBound deps bytes = BS.length bytes > maxMetadataBytes (pdLimits deps)

directoryFailure :: MetadataError -> RubyResponse
directoryFailure fault = case fault of
    MetadataAuthorisationFailure code -> packumentPrivateRefused rubyReplies code [] directoryRefusal
    MetadataUndecodable -> packumentBadGateway rubyReplies [] directoryRefusal
    MetadataBoundExceeded _ -> packumentBadGateway rubyReplies [] directoryRefusal
    MetadataFetch (FetchBoundExceeded _) -> packumentBadGateway rubyReplies [] directoryRefusal
    MetadataHttpFailure 400 _ -> packumentBadGateway rubyReplies [] (mkRefusal Nothing "the native directory rejected the read with HTTP 400. CodeArtifact directories support at most 5,000 gem names")
    MetadataAbsent -> packumentBadGateway rubyReplies [] directoryRefusal
    MetadataHttpFailure code _ | code >= 200 && code < 400 -> packumentBadGateway rubyReplies [] directoryRefusal
    _ -> packumentUnavailable rubyReplies [] directoryRefusal

-- A private fault refuses by cause, as a package read does. Absence, access refusal and the name limit keep their replies.
privateDirectoryFailure :: MetadataError -> RubyResponse
privateDirectoryFailure fault = case (fault, metadataReadFailure fault) of
    (MetadataHttpFailure 400 _, _) -> directoryFailure fault
    (_, Just (ReadUnavailable retry)) -> packumentUnavailable rubyReplies (retryAfterHeaders retry) directoryRefusal
    (_, Just ReadInvalid) -> packumentBadGateway rubyReplies [] directoryRefusal
    (_, Nothing) -> directoryFailure fault

directoryRefusal :: Refusal
directoryRefusal = mkRefusal Nothing "the RubyGems Compact Index response is unavailable"
