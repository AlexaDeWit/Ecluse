-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | An AWS identity that outlives a failed refresh.

@amazonka@ refreshes temporary credentials once, minutes before they expire. When that one attempt fails it
throws into the thread that discovered them and never tries again, which ends the process while its
credentials are still good. This module keeps the discovery and owns the refresh instead: a failure is
reported, the held credentials stay in use, and the refresh is retried until it succeeds.
-}
module Ecluse.Runtime.Aws.Identity (
    -- * Discovery
    IdentityProvider,
    ambientIdentity,

    -- * Refresh
    RefreshReport,
    logRefreshFaults,
    keepIdentity,
    keepIdentityPaced,
    refreshDelay,
) where

import Amazonka qualified as AWS
import Amazonka.Auth (fromContainerEnv, fromDefaultInstanceProfile, fromFileEnv, fromKeysEnv, fromWebIdentityEnv, runCredentialChain)
import Amazonka.Data (fromTime)
import Amazonka.Types (Auth (Auth, Ref), AuthEnv, authEnv_expiration)
import Data.IORef (mkWeakIORef)
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime, getCurrentTime)
import Katip (LogEnv, Severity (WarningS))
import Lens.Micro ((^.))
import System.Mem.Weak (Weak, deRefWeak)
import UnliftIO.Async (wait, withAsync)
import UnliftIO.Concurrent (forkIOWithUnmask, killThread, threadDelay)
import UnliftIO.Exception (tryAny)

import Ecluse.Core.Supervision (BackoffSchedule (..), backoffMicros)
import Ecluse.Runtime.Aws.Fault (displayAwsFaultT, retypeAwsFailure)
import Ecluse.Runtime.Aws.Identity.Container (fromContainerFullUriEnv)
import Ecluse.Runtime.Log (moduleLog)

-- | One way to find credentials, such as a container's role or a web identity token.
type IdentityProvider = AWS.EnvNoAuth -> IO AWS.Env

{- | The first provider of the default chain that finds credentials, with what it found. A refresh asks
that provider alone: the whole chain would answer an unreadable reply from a container endpoint with the host's own role.
-}
ambientIdentity :: AWS.EnvNoAuth -> IO (IdentityProvider, AWS.Env)
ambientIdentity = runCredentialChain [fmap (provider,) . provider | provider <- providers]
  where
    -- The providers of 'Amazonka.Auth.discover' in its order, with EKS Pod Identity where AWS's SDKs look for it.
    providers = [fromKeysEnv, fromFileEnv, fromWebIdentityEnv, fromContainerEnv, fromContainerFullUriEnv, fromDefaultInstanceProfile]

-- | Takes the line that says a refresh failed and is being retried.
type RefreshReport = Text -> IO ()

-- | Report each failed refresh as a warning.
logRefreshFaults :: LogEnv -> RefreshReport
logRefreshFaults logEnv = moduleLog logEnv "Ecluse.Runtime.Aws.Identity" WarningS

{- | Discover an identity and keep it fresh for as long as the returned env is referenced. Credentials with no
expiry are returned as they are.
-}
keepIdentity :: RefreshReport -> (AWS.EnvNoAuth -> IO (IdentityProvider, AWS.Env)) -> AWS.EnvNoAuth -> IO AWS.Env
keepIdentity = keepIdentityPaced refreshDelay (BackoffSchedule{bsBaseMicros = 1_000_000, bsCapMicros = 60_000_000})

-- | 'keepIdentity' at a caller's pace: the microseconds from now until credentials with this expiry are due, and the retry backoff.
keepIdentityPaced ::
    (UTCTime -> UTCTime -> Int) ->
    BackoffSchedule ->
    RefreshReport ->
    (AWS.EnvNoAuth -> IO (IdentityProvider, AWS.Env)) ->
    AWS.EnvNoAuth ->
    IO AWS.Env
-- The keeper outlives its caller, so it holds the settled reporter and not the thunk that names it.
keepIdentityPaced dueIn retries !report discovery bare = do
    (provider, found) <- onOwnThread (discovery bare)
    credentials <- heldBy found
    case expiryOf credentials of
        Nothing -> pure found{AWS.auth = Identity (Auth credentials)}
        Just expiry -> do
            held <- newIORef credentials
            handover <- newEmptyMVar
            keeper <- forkIOWithUnmask $ \unmask -> unmask $ do
                slot <- takeMVar handover
                keepFresh dueIn retries report (retypeAwsFailure (onOwnThread (provider bare) >>= heldBy)) slot expiry
            -- The keeper holds the slot weakly, so dropping the env ends it.
            putMVar handover =<< mkWeakIORef held (killThread keeper)
            pure found{AWS.auth = Identity (Ref keeper held)}

{- Refresh the slot before each expiry. The held credentials stay in place through a failure, so calls keep
working until they expire and recover on the first refresh that succeeds. -}
keepFresh :: (UTCTime -> UTCTime -> Int) -> BackoffSchedule -> RefreshReport -> IO AuthEnv -> Weak (IORef AuthEnv) -> UTCTime -> IO ()
keepFresh dueIn retries report fetch slot = due
  where
    due expiry = do
        now <- getCurrentTime
        threadDelay (dueIn now expiry)
        attempt expiry 0

    attempt expiry failures = do
        answer <- tryAny fetch
        now <- getCurrentTime
        case answer of
            Left fault -> retry expiry failures (displayAwsFaultT fault)
            Right fresh
                | maybe False (<= now) (expiryOf fresh) -> retry expiry failures "the provider answered with credentials that have already expired"
                | otherwise -> do
                    deRefWeak slot >>= traverse_ (`atomicWriteIORef` fresh)
                    traverse_ due (expiryOf fresh)

    retry expiry failures reason = do
        let pause = backoffMicros retries failures
        report ("AWS credential refresh failed (retrying in " <> show (pause `div` 1_000_000) <> "s): " <> reason)
        threadDelay pause
        attempt expiry (failures + 1)

{- | Microseconds until a refresh is due: six minutes before the expiry, or halfway there when less than twelve
minutes are left. The metadata services rotate credentials at least five minutes early, so an answer that
repeats the held ones is asked for again in time.
-}
refreshDelay :: UTCTime -> UTCTime -> Int
refreshDelay now expiry = truncate (1_000_000 * max shortest (if left > 2 * lead then left - lead else left / 2))
  where
    left = expiry `diffUTCTime` now
    lead = 360 :: NominalDiffTime
    -- An answer that repeats the held credentials is asked for again at this pace, never in a tight loop.
    shortest = 10 :: NominalDiffTime

{- Run a discovery on a thread that ends with it. @amazonka@ throws a failed background refresh into the
discovering thread, so one that raced 'heldBy' reaches nobody. -}
onOwnThread :: IO a -> IO a
onOwnThread discovery = withAsync discovery wait

-- The credentials an env holds, with the SDK's own refresh of them stopped.
heldBy :: AWS.Env -> IO AuthEnv
heldBy env = case runIdentity (AWS.auth env) of
    Auth credentials -> pure credentials
    Ref refresher shared -> killThread refresher >> readIORef shared

expiryOf :: AuthEnv -> Maybe UTCTime
expiryOf credentials = fromTime <$> credentials ^. authEnv_expiration
