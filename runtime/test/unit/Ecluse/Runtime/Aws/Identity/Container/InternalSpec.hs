-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | A pod's role from a stand-in EKS Pod Identity agent: where its token may go, what the agent is sent, and how each failure ends.
module Ecluse.Runtime.Aws.Identity.Container.InternalSpec (spec) where

import Amazonka qualified as AWS
import Amazonka.Auth (AuthError (MissingEnvError))
import Amazonka.Types (Auth (Auth, Ref), AuthEnv, authEnv_accessKeyId, authEnv_expiration)
import Data.Text qualified as T
import Lens.Micro ((^.))
import Network.HTTP.Client (defaultManagerSettings, newManager, redirectCount)
import Network.HTTP.Types (hLocation, status200, status302, status403)
import System.FilePath ((</>))
import Test.Hspec
import UnliftIO.Exception (throwIO, tryAny)
import UnliftIO.Temporary (withSystemTempDirectory)

import Ecluse.Runtime.Aws.Fault (AwsCredentialFault (AwsCredentialUnusable), displayAwsFaultT, retypeAwsFailure)
import Ecluse.Runtime.Aws.Identity.Container.Internal (credentialRequest, fromContainerFullUriEnv)
import Ecluse.Test.Env (withEnvOverrides, withEnvVars)
import Ecluse.Test.Stub (Stub, allCaptured, closedAuthority, headerValue, lastCaptured, stubBaseUrl, withStub, withStubHeaders)

spec :: Spec
spec = do
    describe "credentialRequest" $ do
        for_
            [ "http://169.254.170.23/v1/credentials"
            , "http://[fd00:ec2::23]/v1/credentials"
            , "http://169.254.170.2/v2/credentials"
            , "http://localhost:8080/role"
            , "http://127.0.0.1:8080/role"
            , "http://[::1]:8080/role"
            , "https://agent.example.test/role"
            ]
            $ \uri ->
                it ("accepts " <> toString uri <> ", and follows no redirect from it") $
                    (redirectCount <$> credentialRequest uri) `shouldBe` Right 0

        -- Each would carry the pod's token, or the role's credentials, in plain text to another host.
        for_
            [ ("http://169.254.169.254/latest", "169.254.169.254")
            , ("http://agent.example.test/role", "agent.example.test")
            , ("http://169.254.170.23.example.test/v1/credentials", "169.254.170.23.example.test")
            , ("http://169.254.170.23@example.test/v1/credentials", "example.test")
            , ("http://10.0.0.23/role", "10.0.0.23")
            ]
            $ \(uri, host) ->
                it ("refuses " <> toString uri) $
                    refusal uri `shouldBe` Just (AwsCredentialUnusable ("AWS_CONTAINER_CREDENTIALS_FULL_URI may use plain HTTP only to an agent on the pod's own host, and names " <> host))

        it "refuses what is not a URL, without repeating it" $
            refusal "/v1/credentials" `shouldBe` Just (AwsCredentialUnusable "AWS_CONTAINER_CREDENTIALS_FULL_URI is not a URL")

    describe "fromContainerFullUriEnv" $ do
        it "leaves the chain to go on when no address is set, or an empty one" $
            for_ [[], [(fullUri, "")]] $ \entries ->
                withEnvVars variables entries (void (fromContainerFullUriEnv =<< bareEnv))
                    `shouldThrow` (\case MissingEnvError _ -> True; _ -> False)

        it "holds the role's credentials with their expiry, and reads the token file again for each request" $
            withAgentRole $ \agent file -> do
                bare <- bareEnv
                found <- heldBy =<< fromContainerFullUriEnv bare
                found ^. authEnv_accessKeyId `shouldBe` AWS.AccessKey "ASIAPOD"
                isJust (found ^. authEnv_expiration) `shouldBe` True
                writeFileText file "rotated-token"
                void (fromContainerFullUriEnv bare)
                map (headerValue "Authorization") <$> allCaptured agent `shouldReturn` [Just "first-token", Just "rotated-token"]

        it "prefers the token file, uses the plain token without one, and sends no header without either" $
            withAgentRole $ \agent _ -> do
                let sent = fromContainerFullUriEnv =<< bareEnv
                    authorised = headerValue "Authorization" <$> lastCaptured agent
                withEnvOverrides [(plainToken, "plain-token")] (void sent)
                authorised `shouldReturn` Just "first-token"
                withEnvVars [tokenFile] [(plainToken, "plain-token")] (void sent)
                authorised `shouldReturn` Just "plain-token"
                withEnvVars [tokenFile, plainToken] [] (void sent)
                authorised `shouldReturn` Nothing

        it "never sends the token through a proxy" $
            withAgentRole $ \agent _ -> do
                withEnvVars ["no_proxy", "NO_PROXY"] (map (,"http://" <> toString closedAuthority) ["http_proxy", "HTTP_PROXY"]) (void (fromContainerFullUriEnv =<< bareEnv))
                length <$> allCaptured agent `shouldReturn` 1

        for_
            [ ("empty", Just "")
            , ("broken over two lines", Just "first\r\nX-Injected: second")
            , ("missing", Nothing)
            ]
            $ \(label, content) ->
                it ("asks nothing with a token file that is " <> label) $
                    withStub status200 role $ \agent -> withToken content $ \file -> do
                        failure <- failedAt agent file
                        failure `shouldSatisfy` T.isPrefixOf "AWS credentials unusable: AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE "
                        failure `shouldNotSatisfy` T.isInfixOf "first"
                        length <$> allCaptured agent `shouldReturn` 0

        it "raises an answer that holds no credentials, and quotes none of it" $
            withStub status200 "{\"AccessKeyId\":\"ASIAPOD\",\"SecretAccessKey\":\"planted-secret" $ \agent -> withToken (Just "first-token") $ \file ->
                failedAt agent file `shouldReturn` "AWS credentials unusable: the answer at AWS_CONTAINER_CREDENTIALS_FULL_URI holds no credentials"

        it "raises the agent's refusal by its status, without the token or the answer" $
            withStub status403 "planted-secret" $ \agent -> withToken (Just "first-token") $ \file -> do
                failure <- failedAt agent file
                failure `shouldSatisfy` T.isInfixOf "403"
                failure `shouldNotSatisfy` T.isInfixOf "first-token"
                failure `shouldNotSatisfy` T.isInfixOf "planted-secret"

        it "raises a redirect, and never takes the token there" $
            withStub status200 role $ \elsewhere ->
                withStubHeaders status302 [(hLocation, encodeUtf8 (stubBaseUrl elsewhere))] "" $ \agent -> withToken (Just "first-token") $ \file -> do
                    failedAt agent file >>= (`shouldSatisfy` T.isInfixOf "302")
                    length <$> allCaptured elsewhere `shouldReturn` 0

-- A stand-in agent that grants a role, with the environment that Pod Identity gives a pod.
withAgentRole :: (Stub -> FilePath -> IO a) -> IO a
withAgentRole use =
    withStub status200 role $ \agent -> withToken (Just "first-token") $ \file ->
        withEnvVars variables (podEnvironment agent file) (use agent file)

podEnvironment :: Stub -> FilePath -> [(String, String)]
podEnvironment agent file = [(fullUri, toString (stubBaseUrl agent) <> "/v1/credentials"), (tokenFile, file)]

-- The log line of a discovery that must fail, and not as the chain's own error, which moves on to the host's role.
failedAt :: Stub -> FilePath -> IO Text
failedAt agent file =
    withEnvVars variables (podEnvironment agent file) (tryAny (void (fromContainerFullUriEnv =<< bareEnv))) >>= \case
        Right () -> fail "the discovery found credentials"
        Left failure
            | Just (_ :: AuthError) <- fromException failure -> fail "the chain would move on"
            | otherwise -> either displayAwsFaultT absurd <$> tryAny (retypeAwsFailure (throwIO failure))

withToken :: Maybe Text -> (FilePath -> IO a) -> IO a
withToken content use = withSystemTempDirectory "ecluse-pod-identity" $ \directory -> do
    let file = directory </> "eks-pod-identity-token"
    traverse_ (writeFileText file) content
    use file

-- The agent's answer as AWS's own agent encodes it: an account id beside the credentials, and an expiry in nanoseconds.
role :: LByteString
role = "{\"AccessKeyId\":\"ASIAPOD\",\"SecretAccessKey\":\"secret\",\"Token\":\"session\",\"AccountId\":\"123456789012\",\"Expiration\":\"2099-01-01T00:00:00.123456789Z\"}"

refusal :: Text -> Maybe AwsCredentialFault
refusal = leftToMaybe . credentialRequest

heldBy :: AWS.Env -> IO AuthEnv
heldBy env = case runIdentity (AWS.auth env) of
    Auth credentials -> pure credentials
    Ref _ _ -> fail "the provider started a refresh of its own"

bareEnv :: IO AWS.EnvNoAuth
bareEnv = AWS.newEnvNoAuthFromManager =<< newManager defaultManagerSettings

variables :: [String]
variables = [fullUri, tokenFile, plainToken]

fullUri, tokenFile, plainToken :: String
fullUri = "AWS_CONTAINER_CREDENTIALS_FULL_URI"
tokenFile = "AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE"
plainToken = "AWS_CONTAINER_AUTHORIZATION_TOKEN"
