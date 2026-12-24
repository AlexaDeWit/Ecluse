{-# LANGUAGE ImportQualifiedPost #-}
-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}

-- | A controlled target and public source exercise the production worker orchestration.
module Ecluse.Worker.Support.Managed (
    ManagedFixture (..),
    managedFixture,
    managedInventory,
    sourceDocument,
    managedJob,
    runManaged,
    runManagedWith,
    runManagedWithLog,
) where

import Data.Map.Strict qualified as Map
import Katip (LogEnv)

import Ecluse.Core.Ecosystem (Ecosystem (PyPI))
import Ecluse.Core.Package
import Ecluse.Core.Queue (MirrorJob (..))
import Ecluse.Core.Registry (PublishError (PublishError), PublishFault (PublishRejected, PublishSourceUnavailable))
import Ecluse.Core.Registry.CachedDocument (pypiSimpleCached)
import Ecluse.Core.Registry.Metadata (VersionDoc (..), VersionEvaluation (VersionPresent))
import Ecluse.Core.Registry.MirrorUpload
import Ecluse.Core.Registry.MirrorUpload.Internal (validatedMirrorInventory)
import Ecluse.Core.Registry.Publish.Internal (MirrorPublish (..), PreparedMirrorUpload (..), PreparedMirrorVersion (..))
import Ecluse.Core.Registry.PyPI.Mirror (pattern PyPIMirrorRead)
import Ecluse.Core.Worker.Job (JobOutcome, processJob)
import Ecluse.Core.Worker.Types (WorkerAdmission (..), WorkerBudget (..), WorkerPolicy (..))
import Ecluse.Test.Log (newTestLogEnv)
import Ecluse.Test.Mirror.Inventory
import Ecluse.Test.Package (hexSha256Of)
import Ecluse.Test.Port (noopWorkerMetricsPort)
import Ecluse.Test.Queue (newTestMemoryQueue)
import Ecluse.Test.Rules (admitRule)
import Ecluse.Test.Support (expectRight)
import Ecluse.Worker.Support.Fixtures (npmPolicy, tarballBytes)
import Ecluse.Worker.Support.Runtime (runWMWith, withWiredRuntime)

-- | Faults mutate independently so a second runtime can reuse only durable target and state facts.
data ManagedFixture = ManagedFixture
    { mfPolicy :: WorkerPolicy
    , mfTarget :: IORef [Artifact]
    , mfUploads :: IORef [Text]
    , mfProbes :: IORef Int
    , mfResolves :: IORef Int
    , mfSource :: IORef VersionEvaluation
    , mfRejectFile :: IORef (Maybe Text)
    , mfLoseReply :: IORef Bool
    , mfTargetTransform :: IORef (Artifact -> Artifact)
    , mfOnProbe :: IORef (Int -> IO ())
    }

-- | Unit fixtures keep production region boundaries without claiming process memory admission.
managedFixture :: Text -> IO ManagedFixture
managedFixture location = do
    inventory <- managedInventory location [1, 2, 3]
    target <- newIORef []
    uploads <- newIORef []
    probes <- newIORef 0
    resolves <- newIORef 0
    sourceRef <- newIORef (VersionPresent (sourceDocument inventory) Nothing)
    reject <- newIORef Nothing
    loseReply <- newIORef False
    transform <- newIORef id
    onProbe <- newIORef (const (pure ()))
    let ignore = const (pure ())
        unmetered = WorkerAdmission (\action -> Just <$> action (WorkerBudget ignore ignore ignore ignore))
        publish = fixturePublish target uploads probes reject loseReply transform onProbe
        resolve _ _ = modifyIORef' resolves (+ 1) >> readIORef sourceRef
        policy = (npmPolicy resolve [admitRule]){wpAdmission = Just unmetered, wpPublish = publish}
    pure (ManagedFixture policy target uploads probes resolves sourceRef reject loseReply transform onProbe)

managedInventory :: Text -> [Int] -> IO MirrorInventory
managedInventory location numbers = do
    template <- mirrorSample numbers (location <> "/") "retained source"
    digest <- expectRight (mkHash SHA256 (hexSha256Of tarballBytes))
    let details = inventoryDetails template
        artifacts = fmap (\file -> file{artHashes = [digest], artSize = Nothing}) (pkgArtifacts details)
        source = mirrorSource artifacts "retained source"
    expectRight (validatedMirrorInventory details{pkgArtifacts = artifacts} source)

-- | Restore the selected source representation consumed by the native preparer.
sourceDocument :: MirrorInventory -> VersionDoc
sourceDocument inventory = VersionDoc (inventoryDetails inventory) $ case inventoryReadData inventory of
    PyPIMirrorRead document -> Just (fst pypiSimpleCached document)
    _ -> Nothing

fixturePublish :: IORef [Artifact] -> IORef [Text] -> IORef Int -> IORef (Maybe Text) -> IORef Bool -> IORef (Artifact -> Artifact) -> IORef (Int -> IO ()) -> MirrorPublish
fixturePublish target uploads probes reject loseReply transform onProbe =
    MirrorPublish
        { mpNativeComplete = \_ _ _ -> False
        , mpBuildsFromSource = \_ _ _ -> False
        , mpProbeInventory = \_ name -> do
            number <- atomicModifyIORef' probes (\n -> (n + 1, n + 1))
            readIORef onProbe >>= ($ number)
            files <- readIORef target
            let versions = maybe mempty (Map.singleton "1" . PackageDetails name mirrorVersion Nothing NoCodeOnInstall DependencySourcesUnknown Available) (nonEmpty files)
            pure (Right (PackageInfo name versions mempty []))
        , mpPrepareVersion = \name version doc -> do
            raw <- maybeToRight (PublishSourceUnavailable "missing fixture source") (vdRaw doc >>= snd pypiSimpleCached)
            inventory <- checkedMirrorInventory name version doc (PyPIMirrorRead raw)
            pure $ PreparedMirrorVersion inventory $ \_ file _ -> pure . Right . PreparedMirrorUpload $ \_ -> do
                let artifact = expectedArtifact file
                    filename = artFilename artifact
                modifyIORef' uploads (<> [filename])
                failure <- readIORef reject
                if failure == Just filename
                    then pure (Left (PublishRejected (PublishError "injected write failure")))
                    else do
                        change <- readIORef transform
                        modifyIORef' target (\files -> change artifact : filter ((/= filename) . artFilename) files)
                        lost <- readIORef loseReply
                        pure $ if lost then Left (PublishRejected (PublishError "lost reply")) else Right ()
        }

-- | Every test uses the same whole-version demand without a filename constraint.
managedJob :: MirrorJob
managedJob = MirrorJob mirrorPackage mirrorVersion Nothing Nothing

-- | Recreate the worker runtime while preserving the fixture's durable store and native target.
runManaged :: ManagedFixture -> IO JobOutcome
runManaged = runManagedWith managedJob

-- | Run an explicit job against the fixture's existing store and target.
runManagedWith :: MirrorJob -> ManagedFixture -> IO JobOutcome
runManagedWith job fixture = do
    logEnv <- newTestLogEnv
    runManagedWithLog logEnv job fixture

-- | Select the log environment for a managed job without resetting its store.
runManagedWithLog :: LogEnv -> MirrorJob -> ManagedFixture -> IO JobOutcome
runManagedWithLog logEnv job fixture = do
    queue <- newTestMemoryQueue
    withWiredRuntime queue (Map.singleton PyPI (mfPolicy fixture)) noopWorkerMetricsPort $ \runtime ->
        runWMWith logEnv runtime (processJob job)
