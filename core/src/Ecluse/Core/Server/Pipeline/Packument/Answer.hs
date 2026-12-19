-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Answer admitted metadata bytes under the request's content coding and conditional validators.
module Ecluse.Core.Server.Pipeline.Packument.Answer (
    PackumentServe (..),
    answerMetadataBytes,
    answerDigestedMetadataBytes,
    answerMetadataConditional,
) where

import Crypto.Hash (Digest, SHA256, hash)
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Network.HTTP.Types (ResponseHeaders, hContentLength)
import Network.Wai (Request (requestHeaders, requestMethod))

import Ecluse.Core.Server.Admission.Meter (MemoryTicket, charge)
import Ecluse.Core.Server.Conditional (Conditional (Modified, NotModified), ETag, etagHeader, evaluateETag, mkStrongETag)
import Ecluse.Core.Server.Context (Handler, PackumentDeps (pdHelp, pdMetadataCompression))
import Ecluse.Core.Server.Encoding (CodingChoice (NoAcceptableCoding, ServeCoding), ContentCoding (GzipCoding, IdentityCoding), MetadataCompression (GzipWhenAccepted, IdentityOnly), chooseCoding, gzipEncodingHeader, varyAcceptEncoding)
import Ecluse.Core.Server.MetadataGzip (GzipBody (gzipLength), gzipLazyBody, gzipMetadata)
import Ecluse.Core.Server.Pipeline.Packument.Replies (PackumentReplies (..))
import Ecluse.Core.Server.Pipeline.Packument.Representation (codedETag)
import Ecluse.Core.Server.Response (mkRefusal)
import Ecluse.Core.Server.Route (isHead)

-- | Whether a listing answer carries its body.
data PackumentServe
    = -- A @GET@: serve the merged packument body.
      PackumentFull
    | -- HEAD shares GET admission and representation headers.
      PackumentHead

-- | Finalise bounded native bytes only after current authorisation, admission and validation.
answerMetadataBytes :: PackumentReplies response -> PackumentDeps -> MemoryTicket -> Request -> ByteString -> Handler response
answerMetadataBytes replies deps ticket request bytes = answerDigestedMetadataBytes replies deps ticket request (hash bytes) bytes

-- | 'answerMetadataBytes' with the caller's SHA-256 of the same bytes, so a caller that also sends it hashes once.
answerDigestedMetadataBytes :: PackumentReplies response -> PackumentDeps -> MemoryTicket -> Request -> Digest SHA256 -> ByteString -> Handler response
answerDigestedMetadataBytes replies deps ticket request digest bytes =
    answerMetadataConditional replies deps ticket request mode (mkStrongETag digest) (pure bytes)
  where
    mode = if isHead (requestMethod request) then PackumentHead else PackumentFull

{- | Answer under the request's coding and validators, rendering the body only for a fresh reply.
The coding is chosen before its validator, so an input-derived tag can skip assembly on @304@.
-}
answerMetadataConditional :: PackumentReplies response -> PackumentDeps -> MemoryTicket -> Request -> PackumentServe -> ETag -> IO ByteString -> Handler response
answerMetadataConditional replies deps ticket request mode identityTag render =
    case chooseCoding (pdMetadataCompression deps) headers of
        NoAcceptableCoding ->
            pure (packumentNotAcceptable replies (represented []) (mkRefusal (pdHelp deps) "the request's Accept-Encoding excludes both gzip and identity"))
        ServeCoding coding -> case evaluateETag headers (codedETag coding identityTag) of
            NotModified matched -> pure (packumentNotModified replies (represented [etagHeader matched]))
            Modified fresh -> do
                bytes <- liftIO render
                listing <- liftIO (codedListing ticket coding bytes)
                pure (packumentResponse replies mode (represented [etagHeader fresh]) listing)
  where
    headers = requestHeaders request
    represented = case pdMetadataCompression deps of
        GzipWhenAccepted -> varyAcceptEncoding
        IdentityOnly -> id

data CodedListing
    = IdentityListing ByteString
    | GzipListing GzipBody

-- The request's ticket pays for the deflater and its output, on a cache hit as on a miss.
codedListing :: MemoryTicket -> ContentCoding -> ByteString -> IO CodedListing
codedListing ticket = \case
    IdentityCoding -> pure . IdentityListing
    GzipCoding -> fmap GzipListing . gzipMetadata (charge ticket)

-- A HEAD states the GET's exact length. A gzip GET states it too, because its length is known before it is sent.
packumentResponse :: PackumentReplies response -> PackumentServe -> ResponseHeaders -> CodedListing -> response
packumentResponse replies mode headers = \case
    IdentityListing bytes -> case mode of
        PackumentFull -> packumentOk replies headers (LBS.fromStrict bytes)
        PackumentHead -> packumentOk replies (headers <> [contentLength (BS.length bytes)]) (LBS.fromStrict bytes)
    GzipListing body -> packumentOk replies (headers <> [gzipEncodingHeader, contentLength (gzipLength body)]) (gzipLazyBody body)
  where
    contentLength size = (hContentLength, show size)
