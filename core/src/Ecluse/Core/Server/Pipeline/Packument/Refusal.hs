-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The refusals a listing answers when no version survives, by origin outcome and first-party
ownership, and the @404@ for a name no upstream lists.
-}
module Ecluse.Core.Server.Pipeline.Packument.Refusal (
    -- * A listing with no survivor
    noSurvivors,
    collectDecisions,
    privateDecision,
    malformedEntries,
    droppedEveryEntry,

    -- * A name no upstream holds
    notFoundReply,
    unheldMessage,

    -- * The first-party private miss
    firstPartyMissDecision,
    firstPartyMissReply,
) where

import Data.Map.Strict qualified as Map

import Ecluse.Core.Package (InvalidEntry (invalidKind), InvalidEntryKind (InvalidDistTag, InvalidIndexFile, InvalidPublishTime, InvalidVersionListing, InvalidVersionManifest), PackageInfo (infoInvalidEntries, infoVersions), PackageName, renderPackageName)
import Ecluse.Core.Registry.Metadata (Manifest (manifestInfo))
import Ecluse.Core.Server.Context (PackumentDeps, pdPrivateBaseUrl)
import Ecluse.Core.Server.Pipeline.Internal (recordDenials, serveDecisionClass)
import Ecluse.Core.Server.Pipeline.Origin (OriginMiss (..), OriginResult (..), ReadFailure (ReadInvalid, ReadUnavailable), readFailureRefusal)
import Ecluse.Core.Server.Pipeline.Packument.Replies (PackumentReplies (..))
import Ecluse.Core.Server.Pipeline.Shared (firstPartyRule, retryAfterHeaders, upstreamCooling)
import Ecluse.Core.Server.Response (HelpMessage, PackumentStatus (..), RejectReason (ByPolicy, Unavailable, UpstreamInvalid), Rejection (Rejection), RetryAfter, ServeDecision (Reject), Transience (WillResolve, WontResolve), mkRefusal, packumentStatus, rejectUnavailable)
import Ecluse.Core.Server.Response.Summary (detailedRejections)
import Ecluse.Core.Telemetry.Record (MetricsPort (mpServeDecision))

-- | Answer an empty listing, finishing the selected refusal text before writing the reply.
noSurvivors :: PackumentReplies response -> Maybe HelpMessage -> PackumentStatus -> [ServeDecision] -> response
noSurvivors replies help status decisions = case status of
    PackumentOk -> packumentInternal replies [] body
    PackumentDenied -> packumentDenied replies [] body
    PackumentForbidden -> packumentForbidden replies [] body
    PackumentUnavailable retry -> packumentUnavailable replies (retryAfterHeaders retry) body
    PackumentBadGateway -> packumentBadGateway replies [] body
    PackumentServerError -> packumentInternal replies [] body
  where
    message = case status of
        PackumentDenied -> packumentDeniedText replies decisions
        PackumentForbidden -> packumentDeniedText replies decisions
        _ -> detailedRejections decisions

    !body = mkRefusal help message

-- | The refusals a listing with no survivor carries: each origin's own, then the gate's exclusions.
collectDecisions :: OriginResult -> OriginResult -> [ServeDecision] -> [ServeDecision]
collectDecisions privResult pubResult exclusions =
    privateLeg <> publicDecision pubResult <> exclusions
  where
    -- A private 404 leaves the listing to the public origin. A public document the gate refused in full or
    -- that lists no version settles it, and a failed public read refuses it by its own cause.
    privateLeg = case (privResult, pubResult) of
        (OriginNotFound, OriginResolved _) | packumentStatus exclusions == PackumentDenied -> []
        (OriginNotFound, OriginResolved manifest) | Map.null (infoVersions (manifestInfo manifest)) -> []
        (OriginNotFound, _) | publicReadFailed pubResult -> []
        _ -> privateDecision privResult

-- | The refusal of a listing whose documents dropped every version entry they listed, naming the upstreams that sent them.
malformedEntries :: [Text] -> ServeDecision
malformedEntries upstreams =
    Reject (Rejection UpstreamInvalid ("every version entry from " <> mconcat (intersperse " and " upstreams) <> " was malformed or unusable"))

-- | Whether a document listed version entries and dropped every one. A dropped tag, time or listing entry is no version.
droppedEveryEntry :: Manifest -> Bool
droppedEveryEntry manifest = Map.null (infoVersions info) && any (dropsVersion . invalidKind) (infoInvalidEntries info)
  where
    info = manifestInfo manifest
    dropsVersion = \case
        InvalidVersionManifest -> True
        InvalidIndexFile -> True
        InvalidDistTag -> False
        InvalidPublishTime -> False
        InvalidVersionListing -> False

-- | The refusal a private read contributes to a listing with no survivor.
privateDecision :: OriginResult -> [ServeDecision]
privateDecision = \case
    OriginBudgetExceeded _ -> [upstreamInvalidDecision]
    OriginAuthorisationFailure _ -> []
    OriginResolved _ -> []
    -- Unless the public origin settled the name or failed with its own cause, a private 404 with no
    -- public survivor keeps the outage refusal.
    OriginNotFound -> [neededUpstreamUnavailable Nothing]
    OriginUnresolved failure -> [readFailureRefusal "the private upstream" neededUpstreamUnavailableMessage failure]
    OriginCooling retry -> [upstreamCooling retry]
    OriginNameMismatch -> [upstreamInvalidDecision]
    -- An unconfigured private leg (a serve-only pure gate) is not an outage:
    -- nothing was needed, so nothing is unavailable.
    OriginAbsent -> []

-- A public read that failed never reached the gate, so whatever the private side held, its cause
-- refuses the listing as a failed private read would.
publicDecision :: OriginResult -> [ServeDecision]
publicDecision = \case
    OriginBudgetExceeded _ -> [upstreamInvalidDecision]
    -- The public read is anonymous, so its 401 or 403 is a reply Écluse cannot use, as a 400 is.
    OriginAuthorisationFailure _ -> [publicReadRefusal ReadInvalid]
    OriginNameMismatch -> [upstreamInvalidDecision]
    OriginResolved _ -> []
    OriginNotFound -> []
    OriginUnresolved failure -> [publicReadRefusal failure]
    OriginCooling retry -> [upstreamCooling retry]
    OriginAbsent -> []
  where
    publicReadRefusal = readFailureRefusal "the public upstream" neededUpstreamUnavailableMessage

-- Whether the public read failed, so that its cause, not a private 404, decides a listing with nothing admitted.
publicReadFailed :: OriginResult -> Bool
publicReadFailed = \case
    OriginUnresolved _ -> True
    OriginAuthorisationFailure _ -> True
    OriginNameMismatch -> True
    _ -> False

neededUpstreamUnavailable :: Maybe RetryAfter -> ServeDecision
neededUpstreamUnavailable retry = rejectUnavailable (WillResolve retry) neededUpstreamUnavailableMessage

neededUpstreamUnavailableMessage :: Text
neededUpstreamUnavailableMessage = "a needed upstream was unavailable"

upstreamInvalidDecision :: ServeDecision
upstreamInvalidDecision = Reject (Rejection UpstreamInvalid "an upstream returned a packument for a different package")

-- | Answer 404 with this cause, recorded as the artifact path records a missing version.
notFoundReply :: MetricsPort -> PackumentReplies response -> Maybe HelpMessage -> Text -> IO response
notFoundReply metrics replies help message = do
    mpServeDecision metrics (serveDecisionClass decision)
    recordDenials metrics [decision]
    pure (packumentNotFound replies [] (mkRefusal help message))
  where
    decision = rejectUnavailable WontResolve message

-- | Why a name no configured origin holds is absent, naming only the configured origins.
unheldMessage :: PackumentDeps -> Text
unheldMessage deps
    | isJust (pdPrivateBaseUrl deps) = "neither the private nor the public upstream has the requested package"
    | otherwise = "the public upstream does not have the requested package"

-- Why a first-party name did not resolve, in the words the client reads.
firstPartyMissMessage :: PackageName -> OriginMiss -> Text
firstPartyMissMessage name = \case
    MissAbsent ->
        "'"
            <> rendered
            <> "' did not resolve from the private upstream, and its namespace is first-party to this deployment, so it is never fetched from the public registry"
    MissUnresolved (ReadUnavailable _) ->
        "the private upstream did not answer for '"
            <> rendered
            <> "', and its namespace is first-party to this deployment, so no public document may stand in for it"
    MissUnresolved ReadInvalid ->
        "the private upstream returned an invalid or unusable reply for '"
            <> rendered
            <> "', and its namespace is first-party to this deployment, so no public document may stand in for it"
  where
    rendered = renderPackageName name

-- | Classify a first-party absence as a policy refusal, and an unread origin by its cause.
firstPartyMissDecision :: PackageName -> OriginMiss -> ServeDecision
firstPartyMissDecision name miss = Reject (Rejection reason (firstPartyMissMessage name miss))
  where
    reason = case miss of
        MissAbsent -> ByPolicy firstPartyRule []
        MissUnresolved (ReadUnavailable retry) -> Unavailable (WillResolve retry)
        MissUnresolved ReadInvalid -> UpstreamInvalid

-- | Render a settled absence as @404@, an unavailable origin as @503@ with its delay, and an invalid reply as @502@.
firstPartyMissReply :: PackumentReplies response -> Maybe HelpMessage -> PackageName -> OriginMiss -> response
firstPartyMissReply replies help name miss = case miss of
    MissAbsent -> packumentNotFound replies [] body
    MissUnresolved (ReadUnavailable retry) -> packumentUnavailable replies (retryAfterHeaders retry) body
    MissUnresolved ReadInvalid -> packumentBadGateway replies [] body
  where
    body = mkRefusal help (firstPartyMissMessage name miss)
