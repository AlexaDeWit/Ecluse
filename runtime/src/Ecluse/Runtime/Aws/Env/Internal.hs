-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | AWS environment construction and SDK retry policy behind "Ecluse.Runtime.Aws.Env".
module Ecluse.Runtime.Aws.Env.Internal (
    AwsEndpoint (..),
    newAwsEnv,
    singleAttemptEnv,
    newAwsEnvWith,
) where

import Amazonka qualified as AWS
import Amazonka.Data.Headers (hAMZToken)
import Amazonka.Env.Hooks qualified as Hooks
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (HeaderName)

import Ecluse.Core.Registry.Progress (flooredTlsManagerSettings)
import Ecluse.Runtime.Aws.Fault (retypeAwsFailure)
import Ecluse.Runtime.Aws.Identity (RefreshReport, ambientIdentity, keepIdentity)

-- | Disable SDK retries without changing the caller's HTTP manager or hooks.
singleAttemptEnv :: AWS.Env -> AWS.Env
singleAttemptEnv env = AWS.once env{AWS.retryCheck = \_ _ -> False}

-- | An AWS-compatible endpoint on a non-default host: a local emulator (@ministack@) in tests, or a VPC endpoint.
data AwsEndpoint = AwsEndpoint
    { endpointSecure :: Bool
    -- ^ Whether to connect over HTTPS (an emulator is usually plain HTTP).
    , endpointHost :: Text
    -- ^ The host to connect to (e.g. @"localhost"@).
    , endpointPort :: Int
    -- ^ The port to connect to (e.g. @4566@ for ministack).
    }
    deriving stock (Eq, Show)

{- | An env for @service@ over discovered credentials, kept fresh as "Ecluse.Runtime.Aws.Identity" says, with each
failed refresh reported. A failed discovery raises a typed fault from "Ecluse.Runtime.Aws.Fault", and an unparseable
URL http-client's own exception.
-}
newAwsEnv :: RefreshReport -> Maybe Text -> Maybe AwsEndpoint -> AWS.Service -> IO AWS.Env
newAwsEnv report = newAwsEnvWith (keepIdentity report ambientIdentity)

-- | 'newAwsEnv' over a caller's discovery, so a test can fail it at a stub. Discovery and every call read through 'flooredTlsManagerSettings'.
newAwsEnvWith :: (AWS.EnvNoAuth -> IO AWS.Env) -> Maybe Text -> Maybe AwsEndpoint -> AWS.Service -> IO AWS.Env
newAwsEnvWith discovery mRegion mEndpoint service = do
    manager <- HTTP.newManager flooredTlsManagerSettings
    base <- retypeAwsFailure (AWS.newEnvNoAuthFromManager manager >>= discovery . redactingCredentialHeaders)
    pure (overridden (scoped base))
  where
    scoped env = maybe env (\region -> env{AWS.region = AWS.Region' region}) mRegion

    overridden env = maybe env (\endpoint -> AWS.configureService (pointedAt endpoint) env) mEndpoint

    pointedAt endpoint =
        AWS.setEndpoint
            (endpointSecure endpoint)
            (encodeUtf8 (endpointHost endpoint))
            (endpointPort endpoint)
            service

{- Any later show of a request hides its session token. The STS, SSO and assume-role calls of discovery
inherit the hook, as does every call the env sends. Container and instance-metadata fetches bypass it. -}
redactingCredentialHeaders :: AWS.Env' withAuth -> AWS.Env' withAuth
redactingCredentialHeaders env =
    env{AWS.hooks = Hooks.clientRequestHook (\previous current request -> redacted <$> previous current request) (AWS.hooks env)}
  where
    redacted request = request{HTTP.redactHeaders = HTTP.redactHeaders request <> credentialHeaders}

-- The headers that carry a session token: an AWS signature's, and an SSO portal's bearer.
credentialHeaders :: Set HeaderName
credentialHeaders = fromList [hAMZToken, "x-amz-sso_bearer_token"]
