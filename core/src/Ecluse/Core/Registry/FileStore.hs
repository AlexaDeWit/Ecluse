-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The one redirect Écluse follows: a private registry's file read, sent on to the hosts that registry
is declared to keep its files on. Every other read keeps the refusal its request is sealed with.

The second request is new and carries no login. The caller's cache validators are all it takes from the first. The
address can carry a signature that grants the read, so it is never logged, traced or returned.
-}
module Ecluse.Core.Registry.FileStore (
    FileStore,
    StoreFailure (..),
    fileStore,
    storeRead,
    storeClient,
    storeFailed,
    storeHeaders,
) where

import Data.Char (isAlphaNum, isAscii)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Network.HTTP.Client (Request (requestHeaders))
import Network.HTTP.Client qualified as Client
import Network.HTTP.Types (RequestHeaders, ResponseHeaders, Status, hAuthorization, hCacheControl, hContentEncoding, hContentLength, hContentType, hLastModified, hLocation, statusCode)

import Ecluse.Core.Fault (TransportFault)
import Ecluse.Core.Registry.Exchange.Types (ExchangeClient (ecTrace), untracedExchange)
import Ecluse.Core.Registry.Request (artifactGet, credentialMapping, parseRequestEither)
import Ecluse.Core.Security (AllowedHostPorts, HostPort (HostPort), authorityLabel, hostPortAddress, isAllowedUpstreamHost)
import Ecluse.Core.Security.Authority (dialledAuthorityLabel)
import Ecluse.Core.Security.Egress (RegistryUrl, registryUrlText)
import Ecluse.Core.Text (httpPrefix, httpsPrefix, isPrefixOfLowered)

-- | Decides whether an answer sends the read to the registry's file store, and hears why a read that left the registry failed.
data FileStore = FileStore
    { fsFollow :: Status -> ResponseHeaders -> IO (Maybe Request)
    , fsReport :: Text -> StoreFailure -> IO ()
    }

{- | Why a redirected read failed. The store's own read has no span, so nothing else names the store when one fails
before the client is answered.
-}
data StoreFailure
    = -- | The registry redirected to a host that is not its known store.
      StoreUnknown
    | -- | The store answered this status.
      StoreAnswered Int
    | -- | The store sent more than the read accepts.
      StoreOversized
    | -- | The store could not be reached, or stopped before its answer was read.
      StoreUnreachable TransportFault
    deriving stock (Eq, Show)

{- | Follow a redirect to one of these hosts, through the egress check. Each failure is reported with the @host:port@
it concerns, the only part of the address that is safe to name.
-}
fileStore :: (Text -> Either Text RegistryUrl) -> Maybe AllowedHostPorts -> (Text -> StoreFailure -> IO ()) -> RequestHeaders -> FileStore
fileStore egress hosts report validators = FileStore{fsFollow = follow, fsReport = report}
  where
    follow status headers
        | statusCode status `notElem` [301, 302, 303, 307, 308] = pure Nothing
        | otherwise = case locationOf headers of
            Nothing -> Nothing <$ report (storeLabel "") StoreUnknown
            Just location -> case storeRequest egress hosts validators location of
                Nothing -> Nothing <$ report (storeLabel location) StoreUnknown
                followed -> pure followed

-- The host and port of an absolute address alone. Anything else could put a part of its path or query in the label.
storeLabel :: Text -> Text
storeLabel location
    | absolute && T.all named label = label
    | otherwise = authorityLabel ""
  where
    absolute = isPrefixOfLowered httpsPrefix location || isPrefixOfLowered httpPrefix location
    label = dialledAuthorityLabel location
    named c = isAscii c && isAlphaNum c || c `elem` (".-:[]" :: String)

-- | The request the store is sent, or 'Nothing' for an answer that is the registry's own.
storeRead :: FileStore -> Status -> ResponseHeaders -> IO (Maybe Request)
storeRead = fsFollow

-- | Report that the read this request made of the store failed.
storeFailed :: FileStore -> Request -> StoreFailure -> IO ()
storeFailed store request = fsReport store (decodeUtf8 (Client.host request) <> ":" <> show (Client.port request))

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
    let dialled = HostPort (decodeUtf8 (Client.host parsed)) (fromIntegral (Client.port parsed))
    -- http-client accepts a port past 65535 and dials what is left of it, so the address has to say the same.
    guard (hostPortAddress location == Just dialled)
    guard (isAllowedUpstreamHost hosts dialled)
    -- http-client turns userinfo into a Basic credential. A store address never carries any.
    guard (not ("@" `T.isInfixOf` T.takeWhile (`notElem` ("/?#" :: String)) (T.drop 2 (snd (T.breakOn "//" location)))))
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
