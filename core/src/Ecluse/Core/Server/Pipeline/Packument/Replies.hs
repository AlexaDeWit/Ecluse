-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | The route-owned replies through which the ecosystem-neutral packument pipeline answers.
module Ecluse.Core.Server.Pipeline.Packument.Replies (
    PackumentReplies (..),
    mapPackumentReplies,
    uncacheable,
) where

import Network.HTTP.Types (ResponseHeaders, hCacheControl)

import Ecluse.Core.Server.Response (Refusal, ServeDecision)

-- | The route-owned ways the ecosystem-neutral packument pipeline may answer.
data PackumentReplies response = PackumentReplies
    { packumentDeniedText :: [ServeDecision] -> Text
    -- ^ Render the refusals of a listing with no survivor and no outage, after status selection.
    , packumentOk :: ResponseHeaders -> LByteString -> response
    , packumentNotModified :: ResponseHeaders -> response
    , packumentUnauthorised :: ResponseHeaders -> Refusal -> response
    , packumentPrivateRefused :: Int -> ResponseHeaders -> Refusal -> response
    -- ^ Preserve or collapse the private origin status according to the native protocol.
    , packumentForbidden :: ResponseHeaders -> Refusal -> response
    , packumentDenied :: ResponseHeaders -> Refusal -> response
    -- ^ Answer a listing that admitted nothing because every exclusion was a policy or integrity refusal.
    , packumentNotFound :: ResponseHeaders -> Refusal -> response
    , packumentNotAcceptable :: ResponseHeaders -> Refusal -> response
    , packumentInternal :: ResponseHeaders -> Refusal -> response
    , packumentBadGateway :: ResponseHeaders -> Refusal -> response
    , packumentUnavailable :: ResponseHeaders -> Refusal -> response
    }

-- | Change only response construction while retaining shared admission and refusal decisions.
mapPackumentReplies :: (a -> b) -> PackumentReplies a -> PackumentReplies b
mapPackumentReplies convert replies =
    PackumentReplies
        { packumentDeniedText = packumentDeniedText replies
        , packumentOk = \headers -> convert . packumentOk replies headers
        , packumentNotModified = convert . packumentNotModified replies
        , packumentUnauthorised = \headers -> convert . packumentUnauthorised replies headers
        , packumentPrivateRefused = \code headers -> convert . packumentPrivateRefused replies code headers
        , packumentForbidden = \headers -> convert . packumentForbidden replies headers
        , packumentDenied = \headers -> convert . packumentDenied replies headers
        , packumentNotFound = \headers -> convert . packumentNotFound replies headers
        , packumentNotAcceptable = \headers -> convert . packumentNotAcceptable replies headers
        , packumentInternal = \headers -> convert . packumentInternal replies headers
        , packumentBadGateway = \headers -> convert . packumentBadGateway replies headers
        , packumentUnavailable = \headers -> convert . packumentUnavailable replies headers
        }

{- | Mark every listing answer as one no cache may store. A listing built while the public registry was
unread lacks what only that registry holds, so nothing between Écluse and the client may keep it.
-}
uncacheable :: PackumentReplies response -> PackumentReplies response
uncacheable replies =
    replies
        { packumentOk = \headers -> packumentOk replies (noStore : headers)
        , packumentNotModified = \headers -> packumentNotModified replies (noStore : headers)
        }
  where
    noStore = (hCacheControl, "no-store")
