-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The role that EKS Pod Identity gives a pod, asked for at @AWS_CONTAINER_CREDENTIALS_FULL_URI@. @amazonka@ reads
only the relative address that ECS sets.

The request carries the pod's own token, and the answer carries the role's credentials. So plain HTTP goes only to the
addresses AWS's own SDKs accept, all of them on the host itself, and never through a proxy.
-}
module Ecluse.Runtime.Aws.Identity.Container (
    fromContainerFullUriEnv,
    credentialRequest,
) where

import Amazonka qualified as AWS
import Amazonka.Auth (AuthError (MissingEnvError))
import Amazonka.Types (Auth (Auth))
import Data.Aeson (decode)
import Data.ByteString qualified as BS
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (hAuthorization)
import UnliftIO.Exception (throwIO, tryIO)

import Ecluse.Core.Registry.Progress (flooredTlsManagerSettings)
import Ecluse.Runtime.Aws.Fault (AwsCredentialFault (AwsCredentialUnusable))

{- | The credentials at the address in @AWS_CONTAINER_CREDENTIALS_FULL_URI@. Once that is set, no failure is an
'AuthError', which would send the credential chain on to the host's own role.
-}
fromContainerFullUriEnv :: AWS.EnvNoAuth -> IO AWS.Env
fromContainerFullUriEnv bare = setting fullUriVar >>= maybe (throwIO (MissingEnvError ("Unable to read " <> fullUriVar))) asked
  where
    asked uri = do
        request <- either throwIO pure (credentialRequest uri)
        token <- authorizationToken
        manager <- if HTTP.secure request then pure (AWS.manager bare) else HTTP.newManager direct
        answer <- HTTP.httpLbs (maybe request (carriedBy request) token) manager
        -- The decoder's own message can quote the credentials.
        maybe (unusable ("the answer at " <> fullUriVar <> " holds no credentials")) (pure . held) (decode (HTTP.responseBody answer))

    held credentials = bare{AWS.auth = Identity (Auth credentials)}

    carriedBy request token = request{HTTP.requestHeaders = [(hAuthorization, token)]}

    direct = HTTP.managerSetProxy HTTP.noProxy flooredTlsManagerSettings

{- | The request for an address, which follows no redirect and raises any status but a success. A plain-HTTP address
anywhere but on the host itself is refused.
-}
credentialRequest :: Text -> Either AwsCredentialFault HTTP.Request
credentialRequest uri = case HTTP.parseUrlThrow (toString uri) of
    Nothing -> Left (AwsCredentialUnusable (fullUriVar <> " is not a URL"))
    Just request
        | HTTP.secure request || HTTP.host request `elem` onTheHost -> Right request{HTTP.redirectCount = 0}
        | otherwise -> Left (AwsCredentialUnusable (fullUriVar <> " may use plain HTTP only to an agent on the pod's own host, and names " <> decodeUtf8 (HTTP.host request)))

-- The EKS agent's two addresses, the ECS agent's, and loopback.
onTheHost :: [ByteString]
onTheHost = ["169.254.170.23", "[fd00:ec2::23]", "169.254.170.2", "localhost", "127.0.0.1", "[::1]"]

-- Read again for each request, because Kubernetes replaces the file before its token expires.
authorizationToken :: IO (Maybe ByteString)
authorizationToken =
    setting tokenFileVar >>= \case
        Just path -> tryIO (readFileBS (toString path)) >>= either (const (unusable (tokenFileVar <> " names a file that cannot be read: " <> path))) (fmap Just . headerValue tokenFileVar)
        Nothing -> setting tokenVar >>= traverse (headerValue tokenVar . encodeUtf8)

headerValue :: Text -> ByteString -> IO ByteString
headerValue source token
    | BS.null token || BS.any (< 0x20) token = unusable (source <> " holds no token that a request header can carry")
    | otherwise = pure token

-- An empty variable counts as unset, as in AWS's own SDKs.
setting :: Text -> IO (Maybe Text)
setting name = mfilter (/= "") . fmap toText <$> lookupEnv (toString name)

-- Thrown, because the credential chain and the refresh both end a provider by its exception.
unusable :: Text -> IO a
unusable = throwIO . AwsCredentialUnusable

fullUriVar, tokenFileVar, tokenVar :: Text
fullUriVar = "AWS_CONTAINER_CREDENTIALS_FULL_URI"
tokenFileVar = "AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE"
tokenVar = "AWS_CONTAINER_AUTHORIZATION_TOKEN"
