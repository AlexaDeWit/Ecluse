-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The one redirect Écluse follows: a private registry's file read, sent on to the hosts that registry
is declared to keep its files on. Every other read keeps the refusal its request is sealed with.

The second request is built from the address alone, so no header of the first one reaches the store. The
address can carry a signature that grants the read, so it is never logged, traced or returned.
-}
module Ecluse.Core.Registry.FileStore (
    FileStore,
    fileStore,
    noFileStore,
    storeRead,
    storeClient,
    storeHeaders,
) where

import Data.Text.Encoding qualified as TE
import Network.HTTP.Client (Request (requestHeaders))
import Network.HTTP.Client qualified as Client
import Network.HTTP.Types (RequestHeaders, ResponseHeaders, Status, hAuthorization, hCacheControl, hContentEncoding, hContentLength, hContentType, hLastModified, hLocation, status302, status303, status307)

import Ecluse.Core.Registry.Exchange.Types (ExchangeClient (ecTrace), untracedExchange)
import Ecluse.Core.Registry.Request (artifactGet, credentialMapping, parseRequestEither)
import Ecluse.Core.Security (AllowedHostPorts, HostPort (HostPort), authorityLabel, isAllowedUpstreamHost)
import Ecluse.Core.Security.Egress (RegistryUrl, registryUrlText)

-- | Decides whether an answer sends the read to the registry's file store, and with what request.
newtype FileStore = FileStore (Status -> ResponseHeaders -> IO (Maybe Request))

-- | A registry that keeps its files itself, so no redirect is followed.
noFileStore :: FileStore
noFileStore = FileStore (\_ _ -> pure Nothing)

{- | Follow a temporary redirect to one of these hosts, through the egress check. A redirect anywhere else
reports its @host:port@, the only part of the address that is safe to name, and is not followed.
-}
fileStore :: (Text -> Either Text RegistryUrl) -> Maybe AllowedHostPorts -> (Text -> IO ()) -> RequestHeaders -> FileStore
fileStore egress hosts refused validators = FileStore $ \status headers ->
    if status `notElem` [status302, status303, status307]
        then pure Nothing
        else case locationOf headers of
            Nothing -> Nothing <$ refused (authorityLabel "")
            Just location -> case storeRequest egress hosts validators location of
                Nothing -> Nothing <$ refused (authorityLabel location)
                followed -> pure followed

-- | The request the store is sent, or 'Nothing' for an answer that is the registry's own.
storeRead :: FileStore -> Status -> ResponseHeaders -> IO (Maybe Request)
storeRead (FileStore decide) = decide

-- Two Location lines name no single target, so neither is followed.
locationOf :: ResponseHeaders -> Maybe Text
locationOf headers = case [value | (name, value) <- headers, name == hLocation] of
    [value] -> rightToMaybe (TE.decodeUtf8' value)
    _ -> Nothing

-- The host and port are read from the parsed request, so what is checked is what is dialled.
storeRequest :: (Text -> Either Text RegistryUrl) -> Maybe AllowedHostPorts -> RequestHeaders -> Text -> Maybe Request
storeRequest egress declared validators location = do
    hosts <- declared
    url <- rightToMaybe (egress location)
    parsed <- rightToMaybe (parseRequestEither (registryUrlText url))
    guard (isAllowedUpstreamHost hosts (HostPort (decodeUtf8 (Client.host parsed)) (fromIntegral (Client.port parsed))))
    -- http-client turns userinfo into a Basic credential. A store address never carries one.
    guard (all ((/= hAuthorization) . fst) (requestHeaders parsed))
    let request = artifactGet anonymous Nothing parsed
    pure request{requestHeaders = validators <> requestHeaders request}
  where
    anonymous = credentialMapping (const Nothing) hAuthorization (const "")

-- | The client for the store. A client span records the address it dials, so this read opens none.
storeClient :: ExchangeClient -> ExchangeClient
storeClient client = client{ecTrace = untracedExchange}

-- | The headers of the store's answer that describe the file. Its own service headers name its request and its encryption key.
storeHeaders :: ResponseHeaders -> ResponseHeaders
storeHeaders = filter ((`elem` described) . fst)
  where
    described = [hContentType, hContentLength, hContentEncoding, "Content-Disposition", "ETag", hLastModified, hCacheControl, "Accept-Ranges"]
