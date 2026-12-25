-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Origin outcomes preserve authority, selected flights share their admission priority, and public authority control throttles public reads.
module Ecluse.Core.Server.Pipeline.OriginSpec (spec) where

import Data.Aeson (Value (Array, Object, String), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Array.Byte (ByteArray (ByteArray))
import Data.ByteString qualified as BS
import Data.List (lookup)
import Data.Map.Strict qualified as Map
import Data.Primitive.Array qualified as Primitive
import Data.Text qualified as T
import Data.Text.Internal qualified as Text
import Data.Text.Unsafe (lengthWord8)
import Data.Vector qualified as Vector
import Foreign.StablePtr (deRefStablePtr, freeStablePtr, newStablePtr)
import GHC.Exts (UnliftedType, mkWeakNoFinalizer#)
import GHC.IO (IO (IO))
import GHC.Weak (Weak (Weak))
import Network.HTTP.Types (methodGet, methodHead, status200, status429, statusCode)
import Network.Wai (Request (rawPathInfo), defaultRequest, responseHeaders, responseLBS, responseStatus)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Test (SResponse (..))
import System.Mem (performGC)
import System.Mem.Weak (deRefWeak)
import Test.Hspec
import UnliftIO (concurrently, mapConcurrently, timeout, wait, withAsync)
import UnliftIO.Exception (bracket, evaluate, throwIO)

import Ecluse.Core.Ecosystem (Ecosystem (Cargo, Npm, PyPI))
import Ecluse.Core.Package (PackageInfo (infoVersions), PackageName)
import Ecluse.Core.Package.Entry (EntryKey (RecordEntry))
import Ecluse.Core.Registry.Adapter.Capability (AdapterMetadata (metadataChargeFactors, metadataRead))
import Ecluse.Core.Registry.CachedDocument (cargoCached, cargoPacked, cargoRendered)
import Ecluse.Core.Registry.Cargo.Credential (cargoCredential)
import Ecluse.Core.Registry.Cargo.Document (cargoRecords)
import Ecluse.Core.Registry.Cargo.Route (cargoRouter)
import Ecluse.Core.Registry.Exchange (chargedRead)
import Ecluse.Core.Registry.Metadata (Manifest (..), MetadataClient (fetchVersionMetadata), MetadataError (MetadataAbsent), VersionDoc (..), VersionRead (..))
import Ecluse.Core.Registry.Metadata.EntryFloor (entryFloorBytes)
import Ecluse.Core.Registry.Metadata.Fetch (readVersion)
import Ecluse.Core.Registry.Metadata.Fetch.Preparation (PrepareRead (PrepareRead), prepareRead)
import Ecluse.Core.Registry.Metadata.Fetch.Types (EcosystemRead (..), ReadTerms (ReadTerms))
import Ecluse.Core.Registry.Npm.Credential (npmCredential)
import Ecluse.Core.Registry.Npm.Route (npmRouter)
import Ecluse.Core.Registry.Npm.Route.Internal (npmPackumentContract, npmPackumentReplies, npmTarballContract, npmTarballReplies)
import Ecluse.Core.Registry.Origin (OriginClient (ocChargeFullRead, ocChargeFullReadWorkspace), fullReadWorkspace)
import Ecluse.Core.Registry.PyPI.Credential (pypiCredential)
import Ecluse.Core.Registry.PyPI.Route (pypiRouter)
import Ecluse.Core.Registry.Request (CredentialMapping)
import Ecluse.Core.Registry.ServedDocument (stringField)
import Ecluse.Core.Security (BodyLimit (MetadataBodyLimit), LimitError (BodyTooLarge), Limits (maxVersionCount), defaultLimits)
import Ecluse.Core.Security.Egress (registryUrlText)
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Admission.Budget (scaleCharge)
import Ecluse.Core.Server.Admission.Meter (MemoryMeter, MemoryTicket, MeterSettings (..), charge, meterSnapshot, newChargePart, newMemoryMeter, withMemoryEntry)
import Ecluse.Core.Server.Admission.Types (ChargeFactors (cfFullReadPermille, cfKeptPermille), MeterSnapshot (snChargedBytes))
import Ecluse.Core.Server.Cache (CacheConfig (cacheMaxEntries), MetadataCache, Source (Source), newMetadataCacheWithProvider, resolveVersion)
import Ecluse.Core.Server.Cache.Backend (BackendStorage (LocalStorage), RetentionOperations (roInsert))
import Ecluse.Core.Server.Cache.Provider (cacheProvider)
import Ecluse.Core.Server.Cache.VersionWeight (weighVersion)
import Ecluse.Core.Server.Context (Handler, MountBinding (..), MountRouter, PackumentDeps (..), RequestCtx (RequestCtx), ServeRuntime (srMemoryMeter, srMetadataCache, srPublicControl), pdPrivateBase, pdPublicBaseUrl, runHandler)
import Ecluse.Core.Server.Pipeline (headTarball, servePackument, serveTarball)
import Ecluse.Core.Server.Pipeline.Origin (ObservedReadBoundExceeded (ObservedReadBoundExceeded), OriginMiss (MissAbsent, MissUnresolved), OriginResult (OriginAbsent, OriginAuthorisationFailure, OriginBudgetExceeded, OriginNameMismatch, OriginNotFound, OriginResolved, OriginUnresolved), ReadFailure (ReadInvalid, ReadUnavailable), fetchPrivateOriginObserved, fetchPublicOriginObserved, originManifest, originMiss, withPrivateMetadataClient, withPublicMetadata)
import Ecluse.Core.Server.Pipeline.Shared (hRetryAfter)
import Ecluse.Core.Server.Pipeline.Support
import Ecluse.Core.Server.Upstream (MirrorServePlan (NoMirrorWrite))
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpCacheRequest, mpVersionCacheRequest, mpVersionCacheResidentBytes))
import Ecluse.Core.Telemetry.Upstream qualified as PublicRead
import Ecluse.Core.Version (Version)
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Log (newTestLogEnv)
import Ecluse.Test.Package (leftpadName, npmVersion, requestsName, sampleManifest, thingName, unsafeFilename, unscopedPyPI)
import Ecluse.Test.Port (noopMetricsPort, passthroughTracingPort)
import Ecluse.Test.Registry.Cargo.Metadata (cargoFeatureRecord, cargoRead, cargoTestDiscovery, cargoTestName, cargoTestRecord, cargoTestVersion)
import Ecluse.Test.Registry.Metadata.Fetch (heldBody)
import Ecluse.Test.Registry.Npm (densePackument, minimalPackument)
import Ecluse.Test.Registry.Public (PublicFixture (..), newPublicFixture)
import Ecluse.Test.Registry.PyPI (denseIndex, minimalIndex)
import Ecluse.Test.Server.Cache (cachedVersion, defaultCacheConfig, newLocalRetention, newMetadataCache)
import Ecluse.Test.Server.Handler (captureServe, testServeRuntime)
import Ecluse.Test.Server.Mount (inertDepsFor, inertPackumentDeps, pypiServeDeps, requiredAdapter, serveDepsFor, withPrivateBaseUrl)
import Ecluse.Test.Stub (Captured (capPath), stubBaseUrl, withRoutedStubIO)
import Ecluse.Test.Support (expectRight)
import Ecluse.Test.Wai (countingUpstream)

-- | Check origin outcomes, read charges and selected Cargo ownership.
spec :: Spec
spec = describe "originMiss -- the outcomes that leave nothing to serve" $ do
    publicControlSpec
    observedReadSpec
    retainedConsumerSpec
    selectedChargeSpec
    fullReadSpec
    keptFloorSpec
    it "reports no miss for a document or an access refusal" $
        map
            originMiss
            [ OriginResolved (sampleManifest thingName [])
            , OriginAuthorisationFailure 401
            , OriginAuthorisationFailure 403
            ]
            `shouldBe` [Nothing, Nothing, Nothing]

    it "reports an identity refusal as an unread origin whose reply was invalid" $
        originMiss OriginNameMismatch `shouldBe` Just (MissUnresolved ReadInvalid)

    it "separates an origin that answered 404 from one that was never read, keeping the cause" $
        map originMiss [OriginNotFound, OriginUnresolved (ReadUnavailable Nothing), OriginUnresolved ReadInvalid]
            `shouldBe` [Just MissAbsent, Just (MissUnresolved (ReadUnavailable Nothing)), Just (MissUnresolved ReadInvalid)]

    it "groups an unconfigured origin with an absence, because no retry reaches it" $
        originMiss OriginAbsent `shouldBe` Just MissAbsent

    it "contributes no manifest from any miss" $
        map (isNothing . originManifest) [OriginNotFound, OriginUnresolved (ReadUnavailable Nothing), OriginAbsent]
            `shouldBe` [True, True, True]

fullReadSpec :: Spec
fullReadSpec = describe "full Cargo read payments" $ do
    for_ [False, True] $ \public ->
        for_ [False, True] $ \refused ->
            it ((if public then "public" else "private") <> (if refused then " releases source and workspace after a refused read" else " retains only packed source after a full read")) $ withSweeper $ \deadlines -> do
                adapter <- requiredAdapter Cargo
                let body = toStrict (encode (cargoFeatureRecord "1.0.0" 16384)) <> "\n" <> toStrict (encode (cargoTestRecord "2.0.0"))
                    reply captured
                        | capPath captured == "/config.json" = pure (status200, [], "{\"dl\":\"https://static.crates.io/crates/{crate}/{crate}-{version}.crate\"}")
                        | otherwise = pure (status200, [], toLazy body)
                withRoutedStubIO reply $ \stub -> do
                    original <- testServeRuntime deadlines noopMetricsPort
                    meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = maxBound `div` 2, msStepBytes = 1, msEntryRoom = 0, msEntryWaitMicros = 0}
                    sourcePaid <- newIORef (0 :: Int)
                    peak <- newIORef (0 :: Int)
                    balances <- newIORef ([] :: [Int])
                    let url = loopbackRegistryUrl (stubBaseUrl stub)
                        base = serveDepsFor adapter (Just url) url NoMirrorWrite [] (pdNow inertPackumentDeps)
                        factors = metadataChargeFactors (pdMetadata base)
                        observe = observingFullRead meter (cfFullReadPermille factors) sourcePaid peak balances
                        deps = base{pdMetadata = (pdMetadata base){metadataRead = observe (metadataRead (pdMetadata base))}, pdLimits = if refused then defaultLimits{maxVersionCount = 1} else defaultLimits}
                        runtime = original{srMemoryMeter = meter}
                    completed <- withMemoryEntry noopMetricsPort meter $ \ticket -> do
                        result <- runCargoFull runtime deps ticket public
                        if refused
                            then do
                                originMiss result `shouldBe` Just (MissUnresolved ReadInvalid)
                                snChargedBytes <$> meterSnapshot meter `shouldReturn` 0
                            else do
                                manifest <- maybe (fail "full Cargo read returned no manifest") pure (originManifest result)
                                manifestBodyBytes manifest `shouldBe` BS.length body
                                Map.keys (infoVersions (manifestInfo manifest)) `shouldBe` ["1.0.0", "2.0.0"]
                                isJust (snd cargoPacked (manifestRaw manifest)) `shouldBe` True
                                snChargedBytes <$> meterSnapshot meter `shouldReturn` scaleCharge (cfKeptPermille factors) (BS.length body)
                        readIORef sourcePaid >>= (`shouldSatisfy` (> 0))
                        readIORef peak >>= (`shouldSatisfy` (> 16384 * 24))
                        readIORef balances >>= (`shouldSatisfy` (\observed -> not (null observed) && all (== 0) observed))
                    completed `shouldBe` Right ()
                    snChargedBytes <$> meterSnapshot meter `shouldReturn` 0
    it "charges a collapsed full flight with the overdraw owner's priority" $ withSweeper $ \deadlines -> do
        adapter <- requiredAdapter Cargo
        started <- newEmptyMVar
        releaseSource <- newEmptyMVar
        followerEntered <- newEmptyMVar
        allowFollower <- newEmptyMVar
        followerJoined <- newEmptyMVar
        sourceReads <- newIORef (0 :: Int)
        let body = toStrict (encode (cargoFeatureRecord "1.0.0" 16384))
            reply captured
                | capPath captured == "/config.json" = pure (status200, [], "{\"dl\":\"https://static.crates.io/crates/{crate}/{crate}-{version}.crate\"}")
                | otherwise = do
                    modifyIORef' sourceReads (+ 1)
                    putMVar started ()
                    takeMVar releaseSource
                    pure (status200, [], toLazy body)
            metrics = noopMetricsPort{mpCacheRequest = \result -> when (result == Metric.Collapsed) (putMVar followerJoined ())}
        withRoutedStubIO reply $ \stub -> do
            original <- testServeRuntime deadlines metrics
            let step = 1024 * 1024
            meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = 3 * step, msStepBytes = step, msEntryRoom = 0, msEntryWaitMicros = 0}
            sourcePaid <- newIORef (0 :: Int)
            peak <- newIORef (0 :: Int)
            balances <- newIORef ([] :: [Int])
            let base = serveDepsFor adapter Nothing (loopbackRegistryUrl (stubBaseUrl stub)) NoMirrorWrite [] (pdNow inertPackumentDeps)
                observe = observingFullRead meter (cfFullReadPermille (metadataChargeFactors (pdMetadata base))) sourcePaid peak balances
                deps = base{pdMetadata = (pdMetadata base){metadataRead = observe (metadataRead (pdMetadata base))}}
                runtime = original{srMemoryMeter = meter}
                consume ticket = isJust . originManifest <$> runCargoFull runtime deps ticket True
                leader = withMemoryEntry metrics meter consume
                follower = withMemoryEntry metrics meter $ \ticket -> do
                    putMVar followerEntered ()
                    takeMVar allowFollower
                    charge ticket (4 * step)
                    consume ticket
            completed <- timeout 5_000_000 $ withAsync follower $ \following -> do
                takeMVar followerEntered
                withAsync leader $ \leading -> do
                    takeMVar started
                    putMVar allowFollower ()
                    takeMVar followerJoined
                    putMVar releaseSource ()
                    (,) <$> wait leading <*> wait following
            completed `shouldBe` Just (Right True, Right True)
            readIORef peak >>= (`shouldSatisfy` (> 16384 * 24))
            readIORef sourceReads `shouldReturn` 1
            readIORef balances >>= (`shouldSatisfy` (\observed -> not (null observed) && all (>= 0) observed))
            snChargedBytes <$> meterSnapshot meter `shouldReturn` 0

observingFullRead :: MemoryMeter -> Int -> IORef Int -> IORef Int -> IORef [Int] -> PrepareRead -> PrepareRead
observingFullRead meter factor sourcePaid peak balances factory = PrepareRead $ \origin ->
    let recordSource amount = modifyIORef' sourcePaid (+ scaleCharge factor amount)
        source amount = ocChargeFullRead origin amount >> recordSource amount
        -- The fetch retains the original origin, so body payments bypass the preparation wrapper.
        observeBody EcosystemRead{erRequest, erUniqueFields, erWalkFull, erFinishFull, erRetainedEntries, erWalkSelected, erFinishSelected} =
            EcosystemRead
                { erRequest
                , erUniqueFields
                , erWalkFull = \limits name base bound table next -> erWalkFull limits name base bound table (chargedRead recordSource next)
                , erFinishFull
                , erRetainedEntries
                , erWalkSelected
                , erFinishSelected
                }
        workspace amount = do
            fullReadWorkspace origin amount
            modifyIORef' peak (max amount)
            sourceHeld <- readIORef sourcePaid
            rowHeld <- readIORef peak
            held <- snChargedBytes <$> meterSnapshot meter
            modifyIORef' balances ((held - sourceHeld - rowHeld) :)
     in fmap observeBody <$> prepareRead factory origin{ocChargeFullRead = source, ocChargeFullReadWorkspace = Just workspace}

runCargoFull :: ServeRuntime -> PackumentDeps -> MemoryTicket -> Bool -> IO OriginResult
runCargoFull = runFullRead ("cargo", cargoRouter, cargoCredential) cargoTestName

-- One full read of the package through its public or its private origin, on a part of its own.
runFullRead :: (Text, MountRouter, CredentialMapping) -> PackageName -> ServeRuntime -> PackumentDeps -> MemoryTicket -> Bool -> IO OriginResult
runFullRead (prefix, router, credential) name runtime deps ticket public = do
    part <- newChargePart ticket
    runMounted runtime (MountBinding (prefix :| []) router credential deps Nothing) $
        if public
            then fetchPublicOriginObserved (const pass) deps runtime ticket part name
            else fetchPrivateOriginObserved (const pass) deps runtime part Nothing name

-- A listing whose bytes pay less than its floors keeps them: the release floor per version or file, the
-- entry floor per other kept entry. The dense npm document keeps its tags and drops its timestamps.
keptFloorSpec :: Spec
keptFloorSpec = describe "full npm and PyPI read payments" $
    for_ floorListings $ \(ecosystem, mount, name, (shape, body), (releases, others)) ->
        for_ [False, True] $ \public ->
            it ((if public then "public " else "private ") <> show ecosystem <> " keeps the floors for the entries its finished document keeps once a " <> shape <> " read completes") $ withSweeper $ \deadlines -> do
                adapter <- requiredAdapter ecosystem
                withRoutedStubIO (\_ -> pure (status200, [], toLazy body)) $ \stub -> do
                    original <- testServeRuntime deadlines noopMetricsPort
                    meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = maxBound `div` 2, msStepBytes = 1, msEntryRoom = 0, msEntryWaitMicros = 0}
                    let url = loopbackRegistryUrl (stubBaseUrl stub)
                        deps = serveDepsFor adapter (Just url) url NoMirrorWrite [] (pdNow inertPackumentDeps)
                        kept = scaleCharge (cfKeptPermille (metadataChargeFactors (pdMetadata deps))) (BS.length body)
                        owed = releaseFloor * releases + entryFloorBytes * others
                    completed <- withMemoryEntry noopMetricsPort meter $ \ticket -> do
                        result <- runFullRead mount name original{srMemoryMeter = meter} deps ticket public
                        isJust (originManifest result) `shouldBe` True
                        kept `shouldSatisfy` (< owed)
                        snChargedBytes <$> meterSnapshot meter `shouldReturn` owed
                    completed `shouldBe` Right ()
                    snChargedBytes <$> meterSnapshot meter `shouldReturn` 0
  where
    floorListings =
        [ (Npm, npmMount, thingName, ("dense", densePackument 300), (0, 300))
        , (PyPI, pypiMount, requestsName, ("dense", denseIndex 150 400), (150, 400))
        , (Npm, npmMount, thingName, ("minimal-body", minimalPackument 300), (300, 0))
        , (PyPI, pypiMount, unscopedPyPI "thing", ("minimal-body", minimalIndex 300), (300, 0))
        ]
    npmMount = ("npm", npmRouter, npmCredential)
    pypiMount = ("pypi", pypiRouter, pypiCredential)
    -- The floor each version or file pays, which the release floor's measurement sets.
    releaseFloor = 1152

retainedConsumerSpec :: Spec
retainedConsumerSpec = describe "successful selected consumers" $ do
    it "keeps a local Cargo hit charged after cache eviction and upstream absence" $ withSweeper $ \deadlines -> do
        adapter <- requiredAdapter Cargo
        let name = cargoTestName
            version = cargoTestVersion "1.0.0"
            replacement = cargoTestVersion "2.0.0"
            absent = VersionRead Nothing 0 Nothing False
            config = defaultCacheConfig{cacheMaxEntries = 1}
        cache <- newMetadataCache config
        resident <- newIORef (0 :: Int)
        misses <- newIORef (0 :: Int)
        let metrics = noopMetricsPort{mpVersionCacheResidentBytes = writeIORef resident}
        original <- testServeRuntime deadlines metrics
        meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = maxBound `div` 2, msStepBytes = 1, msEntryRoom = 0, msEntryWaitMicros = 0}
        let base = inertDepsFor adapter
            factory = PrepareRead (\_ -> modifyIORef' misses (+ 1) $> Left MetadataAbsent)
            deps = base{pdMetadata = (pdMetadata base){metadataRead = factory}}
            source = Source (registryUrlText (pdPublicBaseUrl deps))
            runtime = original{srMemoryMeter = meter, srMetadataCache = cache}
        (expected, roots) <- seedRetainedCargo metrics cache source
        completed <- withMemoryEntry metrics meter $ \ticket ->
            runCargoConsumer runtime deps ticket $ \received -> do
                received `shouldBe` expected
                let required = weighVersion received
                required `shouldSatisfy` (> 0)
                snChargedBytes <$> meterSnapshot meter `shouldReturn` required
                resolveVersion metrics cache source name replacement (pure (Right absent)) `shouldReturn` Right absent
                cachedVersion metrics cache source name version `shouldReturn` Nothing
                unavailable <- withMemoryEntry metrics meter (\next -> runCargoConsumer runtime deps next pure)
                unavailable `shouldBe` Right (Left MetadataAbsent)
                readIORef resident >>= (`shouldSatisfy` (< required))
                meterSnapshot meter >>= (`shouldSatisfy` (>= required)) . snChargedBytes
                assertCargoReleased roots
                weighVersion received `shouldBe` required
        completed `shouldBe` Right (Right ())
        readIORef misses `shouldReturn` 1
        snChargedBytes <$> meterSnapshot meter `shouldReturn` 0
    it "does not pin a raw cache row in the deferred serving continuation" $ withSweeper $ \deadlines -> do
        adapter <- requiredAdapter Cargo
        cache <- newMetadataCache defaultCacheConfig{cacheMaxEntries = 1}
        original <- testServeRuntime deadlines noopMetricsPort
        let base = inertDepsFor adapter
            factory = PrepareRead (\_ -> pure (Left MetadataAbsent))
            deps = base{pdMetadata = (pdMetadata base){metadataRead = factory}}
            source = Source (registryUrlText (pdPublicBaseUrl deps))
            runtime = original{srMetadataCache = cache}
        (_, roots) <- seedRetainedCargo noopMetricsPort cache source
        completed <- withMemoryEntry noopMetricsPort (srMemoryMeter runtime) $ \ticket ->
            runCargoRead runtime deps ticket $ \readSelected -> do
                let replacement = VersionRead Nothing 0 Nothing False
                resolveVersion noopMetricsPort cache source cargoTestName (cargoTestVersion "2.0.0") (pure (Right replacement)) `shouldReturn` Right replacement
                assertCargoReleased roots
                readSelected `shouldReturn` Left MetadataAbsent
        completed `shouldBe` Right ()
    for_ [False, True] $ \holdsToken ->
        it (if holdsToken then "completes a successful oversized Cargo flight when the follower holds the overdraw token" else "keeps an oversized successful Cargo follower charged after its leader exits") $ withSweeper $ \deadlines -> do
            adapter <- requiredAdapter Cargo
            (body, _, expected) <- retainedCargoFixture
            started <- newEmptyMVar
            releaseSource <- newEmptyMVar
            followerJoined <- newEmptyMVar
            followerEntered <- newEmptyMVar
            allowFollower <- newEmptyMVar
            followerHolding <- newEmptyMVar
            releaseFollower <- newEmptyMVar
            sourceReads <- newIORef (0 :: Int)
            let reply captured
                    | capPath captured == "/config.json" = pure (status200, [], "{\"dl\":\"https://static.crates.io/crates/{crate}/{crate}-{version}.crate\"}")
                    | otherwise = do
                        modifyIORef' sourceReads (+ 1)
                        putMVar started ()
                        takeMVar releaseSource
                        pure (status200, [], toLazy body)
                metrics = noopMetricsPort{mpVersionCacheRequest = \result -> when (result == Metric.Collapsed) (putMVar followerJoined ())}
            withRoutedStubIO reply $ \stub -> do
                original <- testServeRuntime deadlines metrics
                observedRoots <- newIORef Nothing
                operations <- newLocalRetention 60 1 1 weighVersion
                let observe record refused key value = withCargoRoots value $ \rooted roots readOwner -> do
                        writeIORef observedRoots (Just roots)
                        assertCargoRetained roots readOwner
                        roInsert operations record refused key rooted
                    provider = cacheProvider LocalStorage Nothing Nothing (Just operations{roInsert = observe}) Nothing
                cache <- newMetadataCacheWithProvider provider
                let step = 1024 * 1024
                    budget = if holdsToken then 3 * step else maxBound `div` 2
                meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = budget, msStepBytes = step, msEntryRoom = 0, msEntryWaitMicros = 0}
                let runtime = original{srMemoryMeter = meter, srMetadataCache = cache}
                    deps = serveDepsFor adapter Nothing (loopbackRegistryUrl (stubBaseUrl stub)) NoMirrorWrite [] (pdNow inertPackumentDeps)
                    source = Source (registryUrlText (pdPublicBaseUrl deps))
                    required = weighVersion expected
                    leader = withMemoryEntry metrics meter $ \ticket -> runCargoConsumer runtime deps ticket (pure . weighVersion)
                    follower = withMemoryEntry metrics meter $ \ticket -> do
                        putMVar followerEntered ()
                        takeMVar allowFollower
                        when holdsToken (charge ticket (4 * step))
                        runCargoConsumer runtime deps ticket $ \received -> do
                            meterSnapshot meter >>= (`shouldSatisfy` (>= required)) . snChargedBytes
                            unless holdsToken $ do
                                putMVar followerHolding ()
                                takeMVar releaseFollower
                            received `shouldBe` expected
                            pure (weighVersion received)
                completed <- timeout 5_000_000 $
                    withAsync follower $ \following -> do
                        takeMVar followerEntered
                        withAsync leader $ \leading -> do
                            takeMVar started
                            putMVar allowFollower ()
                            takeMVar followerJoined
                            putMVar releaseSource ()
                            if holdsToken
                                then (,) <$> wait leading <*> wait following
                                else do
                                    leadResult <- wait leading
                                    takeMVar followerHolding
                                    meterSnapshot meter >>= (`shouldSatisfy` (>= required)) . snChargedBytes
                                    cachedVersion metrics cache source cargoTestName (cargoTestVersion "1.0.0") `shouldReturn` Nothing
                                    assertObservedReleased observedRoots
                                    putMVar releaseFollower ()
                                    (leadResult,) <$> wait following
                completed `shouldBe` Just (Right (Right required), Right (Right required))
                assertObservedReleased observedRoots
                readIORef sourceReads `shouldReturn` 1
                snChargedBytes <$> meterSnapshot meter `shouldReturn` 0

selectedChargeSpec :: Spec
selectedChargeSpec = describe "selected metadata read payments" $
    for_ [False, True] $ \public ->
        it ((if public then "public" else "private") <> " holds the scaled sum of its full-read chunks, not only the largest") $ withSweeper $ \deadlines -> do
            original <- testServeRuntime deadlines noopMetricsPort
            meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = maxBound `div` 2, msStepBytes = 1, msEntryRoom = 0, msEntryWaitMicros = 0}
            held <- newIORef Nothing
            let chunk = 64 * 1024
                factory = PrepareRead $ \origin -> do
                    replicateM_ 3 (ocChargeFullRead origin chunk)
                    meterSnapshot meter >>= writeIORef held . Just . snChargedBytes
                    pure (Left MetadataAbsent)
                metadata = pdMetadata inertPackumentDeps
                deps = inertPackumentDeps{pdMetadata = metadata{metadataRead = factory}}
                runtime = original{srMemoryMeter = meter}
            completed <- withMemoryEntry noopMetricsPort meter (runSelectedRead public runtime deps)
            completed `shouldBe` Right (Left MetadataAbsent)
            readIORef held >>= (`shouldSatisfy` maybe False (>= scaleCharge (cfFullReadPermille (metadataChargeFactors metadata)) (3 * chunk)))
            snChargedBytes <$> meterSnapshot meter `shouldReturn` 0

-- Read one npm version through the public or the private selected-metadata binding.
runSelectedRead :: Bool -> ServeRuntime -> PackumentDeps -> MemoryTicket -> IO (Either MetadataError VersionRead)
runSelectedRead public runtime deps ticket = do
    base <- maybe (fail "the inert mount has no private base") pure (pdPrivateBase deps)
    let version = npmVersion "1.0.0"
        binding = MountBinding ("npm" :| []) npmRouter npmCredential deps Nothing
    if public
        then runPublicRead runtime binding ticket leftpadName version id
        else runMounted runtime binding (withPrivateMetadataClient runtime deps (Just ticket) base Nothing (\client -> fetchVersionMetadata client leftpadName version))

retainedCargoFixture :: IO (ByteString, VersionRead, VersionRead)
retainedCargoFixture = do
    let row = case cargoTestRecord "1.0.0" of
            Object fields -> Object (KeyMap.insert "features" (object ["large" .= [T.replicate (2 * 1024 * 1024) "x"]]) fields)
            value -> value
        body = toStrict (encode row)
    discovery <- expectRight cargoTestDiscovery
    selected <- expectRight =<< readVersion (cargoRead discovery) passthroughTracingPort (ReadTerms defaultLimits "https://index.crates.io" (const pass)) cargoTestName (cargoTestVersion "1.0.0") (heldBody [body])
    let served = selected{vrVersion = fmap (\document -> document{vdRaw = Nothing}) (vrVersion selected)}
    void (evaluate (weighVersion served))
    pure (body, selected, served)

runCargoConsumer :: ServeRuntime -> PackumentDeps -> MemoryTicket -> (VersionRead -> IO a) -> IO (Either MetadataError a)
runCargoConsumer runtime deps ticket consume =
    runCargoRead runtime deps ticket (>>= traverse consume)

runCargoRead :: ServeRuntime -> PackumentDeps -> MemoryTicket -> (IO (Either MetadataError VersionRead) -> IO a) -> IO a
runCargoRead runtime deps ticket =
    runPublicRead runtime (MountBinding ("cargo" :| []) cargoRouter cargoCredential deps Nothing) ticket cargoTestName (cargoTestVersion "1.0.0")

-- Hand one version's public selected-metadata read on the mount to @consume@.
runPublicRead :: ServeRuntime -> MountBinding -> MemoryTicket -> PackageName -> Version -> (IO (Either MetadataError VersionRead) -> IO a) -> IO a
runPublicRead runtime binding ticket name version consume =
    runMounted runtime binding (withPublicMetadata runtime (bindingPackumentDeps binding) ticket name version (liftIO . consume))

runMounted :: ServeRuntime -> MountBinding -> Handler a -> IO a
runMounted runtime binding action = do
    logEnv <- newTestLogEnv
    runHandler logEnv mempty (RequestCtx runtime binding) action

-- These keys observe native feature-array storage and payload bytes, not every map fragment.
data CargoRoots = CargoRoots
    { crContainerWeak :: Weak ()
    , crPayloadWeak :: Weak ()
    }

data CargoSnapshot = CargoSnapshot
    { csRow :: KeyMap.KeyMap Value
    , csValues :: Vector.Vector Value
    , csPayload :: Text
    , csRecordCount :: Int
    , csEntry :: EntryKey
    }

-- Keep registered graph values out of callers that later collect after release.
{-# NOINLINE withCargoRoots #-}
withCargoRoots :: VersionRead -> (VersionRead -> CargoRoots -> IO (Maybe VersionRead) -> IO a) -> IO a
withCargoRoots selected consume =
    -- Key extraction and insertion must use the same rooted graph.
    bracket (evaluate selected >>= newStablePtr) freeStablePtr $ \root -> do
        rooted <- deRefStablePtr root
        snapshot <- either (fail . toString) pure (cargoSnapshot rooted)
        containerWeak <- case Vector.toArraySlice (csValues snapshot) of
            (Primitive.Array values, _, _) -> track values
        payloadWeak <- case csPayload snapshot of
            Text.Text (ByteArray bytes) _ _ -> track bytes
        let roots = CargoRoots containerWeak payloadWeak
        consume rooted roots (Just <$> deRefStablePtr root)

-- Lifted wrappers can be reconstructed while their primitive storage stays reachable.
track :: forall (key :: UnliftedType). key -> IO (Weak ())
track key = IO $ \world0 ->
    case mkWeakNoFinalizer# key () world0 of
        (# next, weak #) -> (# next, Weak weak #)

cargoSnapshot :: VersionRead -> Either Text CargoSnapshot
cargoSnapshot selected = do
    raw <- maybeToRight "selected Cargo source is absent" (vrVersion selected >>= vdRaw)
    when (isJust (snd cargoPacked raw) || isJust (snd cargoRendered raw)) (Left "selected Cargo source is not tree-backed")
    source <- maybeToRight "selected Cargo source is absent" (snd cargoCached raw)
    (entry, value) <- maybeToRight "selected Cargo row is absent" (listToMaybe (cargoRecords source))
    row <- case value of
        Object fields -> Right fields
        _ -> Left "native Cargo row is not an object"
    values <- case KeyMap.lookup "features" row of
        Just (Object features) -> case KeyMap.lookup "large" features of
            Just (Array values) -> Right values
            _ -> Left "large feature array is absent"
        _ -> Left "native features are absent"
    payload <- case toList values of
        [String feature] -> Right feature
        _ -> Left "large feature payload is absent"
    pure (CargoSnapshot row values payload (length (cargoRecords source)) entry)

assertCargoRetained :: CargoRoots -> IO (Maybe VersionRead) -> Expectation
assertCargoRetained roots readOwner = do
    performGC
    containerAlive <- isJust <$> deRefWeak (crContainerWeak roots)
    payloadAlive <- isJust <$> deRefWeak (crPayloadWeak roots)
    assertCargoOwner readOwner
    containerAlive `shouldBe` True
    payloadAlive `shouldBe` True

-- Keep the reread owner out of callers that later collect after release.
{-# NOINLINE assertCargoOwner #-}
assertCargoOwner :: IO (Maybe VersionRead) -> Expectation
assertCargoOwner readOwner = do
    selected <- readOwner >>= maybe (fail "selected Cargo owner is absent") pure
    snapshot <- either (fail . toString) pure (cargoSnapshot selected)
    csRecordCount snapshot `shouldBe` 1
    csEntry snapshot `shouldBe` RecordEntry 0
    stringField "vers" (csRow snapshot) `shouldBe` Just "1.0.0"
    lengthWord8 (csPayload snapshot) `shouldBe` 2 * 1024 * 1024
    T.all (== 'x') (csPayload snapshot) `shouldBe` True
    vrBodyBytes selected `shouldSatisfy` (> 2 * 1024 * 1024)

assertCargoReleased :: CargoRoots -> Expectation
assertCargoReleased roots = do
    performGC
    isNothing <$> deRefWeak (crContainerWeak roots) `shouldReturn` True
    isNothing <$> deRefWeak (crPayloadWeak roots) `shouldReturn` True

assertObservedReleased :: IORef (Maybe CargoRoots) -> Expectation
assertObservedReleased observed =
    readIORef observed >>= maybe (expectationFailure "cache insertion did not observe a successful raw row") assertCargoReleased

seedRetainedCargo :: MetricsPort -> MetadataCache -> Source -> IO (VersionRead, CargoRoots)
seedRetainedCargo metrics cache source = do
    (_, selected, served) <- retainedCargoFixture
    weighVersion selected `shouldSatisfy` (> 1024 * 1024)
    roots <- withCargoRoots selected $ \rooted roots _ -> do
        resolveVersion metrics cache source cargoTestName (cargoTestVersion "1.0.0") (pure (Right rooted)) `shouldReturn` Right rooted
        pure roots
    assertCargoRetained roots (cachedVersion noopMetricsPort cache source cargoTestName (cargoTestVersion "1.0.0"))
    pure (served, roots)

observedReadSpec :: Spec
observedReadSpec = describe "observed full origin reads" $ do
    it "reports actual input bytes even when native parsing rejects the response" $ do
        seen <- newIORef 0
        result <- readObserved (\bytes -> modifyIORef' seen (+ bytes))
        (case result of OriginUnresolved _ -> True; _ -> False) `shouldBe` True
        readIORef seen `shouldReturn` BS.length malformed
    it "retains a typed request-wide bound refusal instead of a transport outcome" $ do
        let fault = BodyTooLarge (MetadataBodyLimit 12)
        result <- readObserved (\_ -> throwIO (ObservedReadBoundExceeded fault))
        (case result of OriginBudgetExceeded observed -> observed == fault; _ -> False) `shouldBe` True
  where
    malformed = "{invalid native metadata that must still consume its bounded response}"
    readObserved observe = withSweeper $ \deadlines ->
        testWithApplication (pure (\_ respond -> respond (responseLBS status200 [] (fromStrict malformed)))) $ \port -> do
            runtime <- testServeRuntime deadlines noopMetricsPort
            let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show port))) inertPackumentDeps
                binding = MountBinding ("npm" :| []) npmRouter npmCredential deps Nothing
            expectRight
                =<< withMemoryEntry
                    noopMetricsPort
                    (srMemoryMeter runtime)
                    ( \ticket -> do
                        part <- newChargePart ticket
                        runMounted runtime binding (fetchPrivateOriginObserved observe deps runtime part Nothing leftpadName)
                    )

publicControlSpec :: Spec
publicControlSpec = describe "public authority control" $ do
    it "keeps private listing contributions while suppressing repeated public throttles" $ withSweeper $ \deadlines -> do
        fixture <- newPublicFixture
        rt <- testServeRuntime deadlines noopMetricsPort
        publicHits <- newIORef (0 :: Int)
        privateHits <- newIORef (0 :: Int)
        let busy _ respond = respond (responseLBS status429 [(hRetryAfter, "60")] "busy")
        testWithApplication (pure (countingUpstream publicHits busy)) $ \publicPort ->
            testWithApplication (pure (countingUpstream privateHits upstreamApp)) $ \privatePort -> do
                base <- depsFor publicPort
                let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base
                    runtime = rt{srPublicControl = pfControl fixture}
                replicateM_ 2 $ do
                    response <- captureServe npmPackumentContract runtime (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
                    statusCode (responseStatus response) `shouldBe` 200
                readIORef publicHits `shouldReturn` 1
                readIORef privateHits `shouldReturn` 2
                pfRequests fixture `shouldReturn` [("localhost", PublicRead.Listing, PublicRead.ResponseStatus 429)]

    for_ [(serveTarball, "GET"), (headTarball, "HEAD")] $ \(serve, method) ->
        it ("counts public " <> method <> " sends, excluding retained metadata and local cooldown") $ withSweeper $ \deadlines -> do
            fixture <- newPublicFixture
            rt <- testServeRuntime deadlines noopMetricsPort
            hits <- newIORef (0 :: Int)
            let upstream req respond
                    | rawPathInfo req == "/leftpad/-/leftpad-1.0.0.tgz" = respond (responseLBS status429 [(hRetryAfter, "60")] "busy")
                    | otherwise = upstreamApp req respond
            testWithApplication (pure (countingUpstream hits upstream)) $ \publicPort -> do
                deps <- withPrivateBaseUrl Nothing <$> depsFor publicPort
                let fetch = captureServe npmTarballContract rt{srPublicControl = pfControl fixture} (mountWith deps) (serve npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
                firstResponse <- fetch
                statusCode (responseStatus firstResponse) `shouldBe` 429
                secondResponse <- fetch
                statusCode (responseStatus secondResponse) `shouldBe` 503
                lookup hRetryAfter (responseHeaders secondResponse) `shouldBe` Just "60"
                readIORef hits `shouldReturn` 2
                pfRequests fixture `shouldReturn` [("localhost", PublicRead.SelectedRead, PublicRead.ResponseStatus 200), ("localhost", PublicRead.Artifact, PublicRead.ResponseStatus 429)]

    for_ [methodGet, methodHead] $ \method ->
        it ("counts public companion " <> show method <> " and refuses its next local retry") $
            testWithApplication (pure (pypiPublicAppWith True status429)) $ \publicPort -> withSweeper $ \deadlines -> do
                fixture <- newPublicFixture
                rt <- testServeRuntime deadlines noopMetricsPort
                let deps = (pypiServeDeps Nothing (loopbackRegistryUrl ("http://localhost:" <> show publicPort)) NoMirrorWrite [] (pure fixedNow)){pdMountBaseUrl = "http://proxy.test"}
                    fetch = fetchPypiPath rt{srPublicControl = pfControl fixture} deps method "requests-1.0.0.tar.gz.metadata" []
                firstResponse <- fetch
                statusCode (simpleStatus firstResponse) `shouldBe` 429
                secondResponse <- fetch
                statusCode (simpleStatus secondResponse) `shouldBe` 503
                lookup hRetryAfter (simpleHeaders secondResponse) `shouldBe` Just "60"
                pfRequests fixture `shouldReturn` [("localhost", PublicRead.SelectedRead, PublicRead.ResponseStatus 200), ("localhost", PublicRead.Companion, PublicRead.ResponseStatus 429)]

    it "counts one HTTP send for coalesced listing followers" $ do
        completed <- timeout 5_000_000 $ withSweeper $ \deadlines -> do
            fixture <- newPublicFixture
            started <- newEmptyMVar
            release <- newEmptyMVar
            joined <- newEmptyMVar
            let metrics = noopMetricsPort{mpCacheRequest = \outcome -> when (outcome == Metric.Collapsed) (putMVar joined ())}
                upstream req respond = putMVar started () >> takeMVar release >> upstreamApp req respond
            rt <- testServeRuntime deadlines metrics
            testWithApplication (pure upstream) $ \publicPort -> do
                deps <- withPrivateBaseUrl Nothing <$> depsFor publicPort
                let fetch = captureServe npmPackumentContract rt{srPublicControl = pfControl fixture} (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
                (responses, ()) <-
                    concurrently
                        (mapConcurrently (const fetch) [1 .. 8 :: Int])
                        (takeMVar started >> replicateM_ 7 (takeMVar joined) >> putMVar release ())
                for_ responses $ \response -> statusCode (responseStatus response) `shouldBe` 200
                pfRequests fixture `shouldReturn` [("localhost", PublicRead.Listing, PublicRead.ResponseStatus 200)]
        completed `shouldBe` Just ()
