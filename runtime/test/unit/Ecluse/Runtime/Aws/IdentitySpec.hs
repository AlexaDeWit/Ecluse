-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | An identity's refresh against a stand-in container credentials endpoint: a failure is reported and retried, never raised.
module Ecluse.Runtime.Aws.IdentitySpec (spec) where

import Amazonka qualified as AWS
import Amazonka.Auth (AuthError (CredentialChainExhausted), fromContainer)
import Amazonka.Types (Auth (Auth, Ref), AuthEnv, authEnv_accessKeyId)
import Data.Text qualified as T
import Data.Time (NominalDiffTime, UTCTime, addUTCTime, getCurrentTime)
import Data.Time.Format.ISO8601 (iso8601Show)
import Katip (Severity (WarningS), closeScribes)
import Lens.Micro ((^.))
import Network.HTTP.Client (HttpException (InvalidUrlException), ManagerSettings (managerRawConnection, managerTlsConnection), defaultManagerSettings, managerSetProxy, newManager, noProxy)
import Network.HTTP.Types (Status, status200, status500)
import System.FilePath ((</>))
import System.Mem (performMajorGC)
import Test.Hspec
import UnliftIO.Exception (throwIO)
import UnliftIO.Temporary (withSystemTempDirectory)

import Ecluse.Core.Supervision (BackoffSchedule (..))
import Ecluse.Runtime.Aws.Identity (IdentityProvider, RefreshReport, ambientIdentity, keepIdentityPaced, logRefreshFaults, refreshDelay)
import Ecluse.Test.Env (withEnvOverrides, withEnvVars)
import Ecluse.Test.Log (memorySeverityLogEnv)
import Ecluse.Test.Poll (awaitUntil, threadEnded)
import Ecluse.Test.Stub (Stub, allCaptured, stubBaseUrl, withRoutedStubIO, withStub)

spec :: Spec
spec = do
    describe "keepIdentity" $ do
        it "keeps the held credentials through failed refreshes, reports each, and adopts the next that succeeds" $
            withCredentials [granted "FIRST", refused, refused, granted "SECOND"] $ \stub answered -> do
                (report, reported) <- collecting
                env <- keep report stub
                heldKey env `shouldReturn` "FIRST"
                becomes env "SECOND"
                answered >>= (`shouldSatisfy` (>= 4))
                failures <- reported
                length failures `shouldBe` 2
                failures `shouldSatisfy` all (T.isPrefixOf "AWS credential refresh failed (retrying in 0s): AWS request failed at 127.0.0.1:")

        it "keeps the held credentials and reports an answer that has already expired" $
            withCredentials [granted "FIRST", \now -> (status200, credentials "STALE" (Just now)), granted "SECOND"] $ \stub _ -> do
                (report, reported) <- collecting
                env <- keep report stub
                env `becomes` "SECOND"
                reported `shouldReturn` ["AWS credential refresh failed (retrying in 0s): the provider answered with credentials that have already expired"]

        it "refreshes the credentials that a refresh brought, and not the first ones alone" $
            withCredentials [granted "FIRST", granted "SECOND", granted "THIRD"] $ \stub _ -> do
                env <- keep (const pass) stub
                env `becomes` "THIRD"

        it "asks only the provider that found the credentials" $
            withCredentials [granted "FIRST", refused, granted "SECOND"] $ \stub _ -> do
                discoveries <- newIORef (0 :: Int)
                bare <- bareEnv
                env <- keepIdentityPaced soon brisk (const pass) (\none -> modifyIORef' discoveries (+ 1) >> (container stub,) <$> container stub none) bare
                becomes env "SECOND"
                readIORef discoveries `shouldReturn` 1

        it "starts no refresh for credentials that do not expire" $
            withCredentials [const (status200, credentials "STATIC" Nothing)] $ \stub answered -> do
                env <- keep (const pass) stub
                case runIdentity (AWS.auth env) of
                    Auth held -> keyOf held `shouldBe` "STATIC"
                    Ref _ _ -> expectationFailure "credentials with no expiry were given a refresh thread"
                answered `shouldReturn` 1

        it "ends the refresh thread once the env is dropped" $
            withCredentials [granted "FIRST"] $ \stub _ -> do
                keeper <-
                    keepAt (\_ _ -> maxBound) (const pass) stub >>= \env -> case runIdentity (AWS.auth env) of
                        Ref keeper _ -> pure keeper
                        Auth _ -> fail "credentials with an expiry were given no refresh thread"
                awaitUntil 5_000_000 10_000 (performMajorGC >> threadEnded keeper) `shouldReturn` True

    describe "ambientIdentity" $ do
        it "pairs what the first provider found with that provider, which reads its source again" $ do
            bare <- bareEnv
            (provider, found) <- withEnvOverrides [("AWS_ACCESS_KEY_ID", "BEFORE"), ("AWS_SECRET_ACCESS_KEY", "secret")] (ambientIdentity bare)
            heldKey found `shouldReturn` "BEFORE"
            again <- withEnvOverrides [("AWS_ACCESS_KEY_ID", "AFTER"), ("AWS_SECRET_ACCESS_KEY", "secret")] (provider bare)
            heldKey again `shouldReturn` "AFTER"

        it "ends at the metadata service and finds none where no provider has any" $
            dialledBy (const []) $ \discover dialled -> do
                discover `shouldThrow` (\case CredentialChainExhausted -> True; _ -> False)
                dialled `shouldReturn` ["169.254.169.254"]

        -- The host's own role answers at the metadata service, so a pod given its own must never ask there.
        for_
            [ ("a web identity", \home -> ("AWS_CONTAINER_CREDENTIALS_FULL_URI", "https://agent.test/role") : [("AWS_WEB_IDENTITY_TOKEN_FILE", home </> "token"), ("AWS_ROLE_ARN", "arn:aws:iam::123456789012:role/pod")], "sts.")
            , ("a container's role", const [("AWS_CONTAINER_CREDENTIALS_RELATIVE_URI", "/role"), ("AWS_CONTAINER_CREDENTIALS_FULL_URI", "https://agent.test/role")], "169.254.170.2")
            , ("a role at a full address", const [("AWS_CONTAINER_CREDENTIALS_FULL_URI", "https://agent.test/role")], "agent.test")
            ]
            $ \(label, given, host) ->
                it ("asks for " <> label <> ", and never for the host's own role when nothing answers") $
                    dialledBy given $ \discover dialled -> do
                        discover `shouldThrow` anyException
                        dialled >>= (`shouldSatisfy` \hosts -> not (null hosts) && all (T.isPrefixOf host) hosts)

        for_
            [ ("cannot be read", (status200, "not credentials"))
            , ("is a refusal", (status500, ""))
            ]
            $ \(label, (status, body)) ->
                it ("never asks for the host's own role when the Pod Identity agent's answer " <> label) $
                    withStub status body $ \agent ->
                        dialledBy (const [("AWS_CONTAINER_CREDENTIALS_FULL_URI", toString (stubBaseUrl agent))]) $ \discover dialled -> do
                            discover `shouldThrow` anyException
                            length <$> allCaptured agent `shouldReturn` 1
                            dialled `shouldReturn` []

    describe "logRefreshFaults" $
        it "warns with the line it is given" $ do
            (logEnv, readLines) <- memorySeverityLogEnv
            logRefreshFaults logEnv "a refresh failed"
            void (closeScribes logEnv)
            readLines `shouldReturn` [(WarningS, "a refresh failed")]

    describe "refreshDelay"
        $ for_
            [ ("six minutes before a distant expiry", 3600, 3240)
            , ("halfway to a near one", 360, 180)
            , ("at a slow pace once expired", -60, 10)
            ]
        $ \(label, left, expected) ->
            it ("is due " <> label) $ do
                now <- getCurrentTime
                refreshDelay now (addUTCTime left now) `shouldBe` expected * 1_000_000

-- A discovery with these variables, and the hosts it dials in order. None of them answers.
dialledBy :: (FilePath -> [(String, String)]) -> (IO () -> IO [Text] -> IO a) -> IO a
dialledBy given use =
    withSystemTempDirectory "ecluse-no-aws" $ \home -> do
        writeFileText (home </> "token") "token"
        withEnvVars credentialVars (("HOME", home) : given home) $ do
            dialled <- newIORef []
            let refuse _ host _ = modifyIORef' dialled (<> [toText host]) >> throwIO (InvalidUrlException host "nothing answers")
                unreachable = managerSetProxy noProxy defaultManagerSettings{managerRawConnection = pure refuse, managerTlsConnection = pure refuse}
            bare <- AWS.newEnvNoAuthFromManager =<< newManager unreachable
            use (void (ambientIdentity bare)) (readIORef dialled)

-- Each answer of the stand-in endpoint in turn, the last one repeated, with how many requests it took.
withCredentials :: [UTCTime -> (Status, LByteString)] -> (Stub -> IO Int -> IO a) -> IO a
withCredentials answers use = do
    remaining <- newIORef answers
    count <- newIORef 0
    let answer _ = do
            modifyIORef' count (+ 1)
            now <- getCurrentTime
            next <- atomicModifyIORef' remaining $ \case
                [] -> ([], refused)
                [final] -> ([final], final)
                first' : rest -> (rest, first')
            let (status, body) = next now
            pure (status, [], body)
    withRoutedStubIO answer $ \stub -> use stub (readIORef count)

granted :: Text -> UTCTime -> (Status, LByteString)
granted key now = (status200, credentials key (Just (addUTCTime anHour now)))
  where
    anHour = 3600 :: NominalDiffTime

refused :: UTCTime -> (Status, LByteString)
refused _ = (status500, "")

credentials :: Text -> Maybe UTCTime -> LByteString
credentials key expiry =
    encodeUtf8 $
        "{\"AccessKeyId\":\""
            <> key
            <> "\",\"SecretAccessKey\":\"secret\",\"Token\":\"token\""
            <> maybe "" (\at -> ",\"Expiration\":\"" <> fromString (iso8601Show at) <> "\"") expiry
            <> "}"

container :: Stub -> IdentityProvider
container = fromContainer . stubBaseUrl

keep :: RefreshReport -> Stub -> IO AWS.Env
keep = keepAt soon

keepAt :: (UTCTime -> UTCTime -> Int) -> RefreshReport -> Stub -> IO AWS.Env
keepAt dueIn report stub = keepIdentityPaced dueIn brisk report (fmap (container stub,) . container stub) =<< bareEnv

bareEnv :: IO AWS.EnvNoAuth
bareEnv = AWS.newEnvNoAuthFromManager =<< newManager defaultManagerSettings

-- What an identity provider reads, cleared so that a developer's own identity is never found.
credentialVars :: [String]
credentialVars =
    [ "AWS_ACCESS_KEY_ID"
    , "AWS_ACCESS_KEY"
    , "AWS_SECRET_ACCESS_KEY"
    , "AWS_SECRET_KEY"
    , "AWS_SESSION_TOKEN"
    , "AWS_PROFILE"
    , "AWS_CONFIG_FILE"
    , "AWS_SHARED_CREDENTIALS_FILE"
    , "AWS_WEB_IDENTITY_TOKEN_FILE"
    , "AWS_ROLE_ARN"
    , "AWS_CONTAINER_CREDENTIALS_RELATIVE_URI"
    , "AWS_CONTAINER_CREDENTIALS_FULL_URI"
    , "AWS_CONTAINER_AUTHORIZATION_TOKEN_FILE"
    , "AWS_CONTAINER_AUTHORIZATION_TOKEN"
    ]

-- Due a moment after each grant, and never for one already expired.
soon :: UTCTime -> UTCTime -> Int
soon now expiry = if expiry > now then 50_000 else maxBound

brisk :: BackoffSchedule
brisk = BackoffSchedule{bsBaseMicros = 10_000, bsCapMicros = 10_000}

heldKey :: AWS.Env -> IO Text
heldKey env =
    keyOf <$> case runIdentity (AWS.auth env) of
        Auth held -> pure held
        Ref _ shared -> readIORef shared

keyOf :: AuthEnv -> Text
keyOf held = let AWS.AccessKey key = held ^. authEnv_accessKeyId in decodeUtf8 key

-- The env holds this key within five seconds.
becomes :: AWS.Env -> Text -> IO ()
becomes env key = awaitUntil 5_000_000 10_000 ((== key) <$> heldKey env) `shouldReturn` True

collecting :: IO (RefreshReport, IO [Text])
collecting = do
    seen <- newIORef []
    pure (\line -> modifyIORef' seen (<> [line]), readIORef seen)
