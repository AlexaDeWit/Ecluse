-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Metadata caching and failure observations across full and selective reads.
Failures remain uncached. A selected read pairs typed facts with the same response's source fields.
-}
module Ecluse.Core.Server.MetadataSpec (spec) where

import Data.Aeson (Value, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Map.Strict qualified as Map
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (status200)
import Test.Hspec
import UnliftIO (concurrently, mapConcurrently, timeout)
import UnliftIO.Concurrent (threadDelay)

import Ecluse.Core.Credential (bareCredential, mkSecret)
import Ecluse.Core.Deadline (newDeadlines)
import Ecluse.Core.Fault (TransportCause (TransportProtocol, TransportTimeout, TransportTls, TransportUnreachable), TransportFault (tfCause), transportFault)
import Ecluse.Core.Package (
    Artifact (..),
    Availability (Available),
    CodeExecSignal (NoCodeOnInstall),
    DependencySources (RegistryDependencies),
    PackageDetails (..),
    PackageInfo (..),
    PackageName,
 )
import Ecluse.Core.Package.Entry (EntryKey (..))
import Ecluse.Core.Registry (FetchFault (FetchTransport))
import Ecluse.Core.Registry.CachedDocument (CachedDoc, npmCached)
import Ecluse.Core.Registry.Metadata (
    Manifest (Manifest, manifestBodyBytes, manifestDigest, manifestInfo, manifestRaw, manifestRetainedEntries),
    MetadataClient (fetchFullManifest, fetchVersionMetadata),
    MetadataError (MetadataAbsent, MetadataAuthorisationFailure, MetadataFetch, MetadataHttpFailure, MetadataUndecodable),
    VersionDoc (VersionDoc, vdDetails, vdRaw),
    VersionRead (VersionRead, vrBodyBytes, vrUnusable, vrUpstreamLatest, vrVersion),
 )
import Ecluse.Core.Registry.Metadata.EntryFloor (noRetainedEntries)
import Ecluse.Core.Registry.Metadata.Fetch.Preparation (PrepareRead (..))
import Ecluse.Core.Registry.Origin (OriginClient (ocToken), OriginFor, Public, anonymousOrigin, perCallerOrigin)
import Ecluse.Core.Registry.Request (mkBaseRequest)
import Ecluse.Core.Security (defaultLimits, mkProgressFloor)
import Ecluse.Core.Security.Egress (RegistryUrl)
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Cache (MetadataCache, Source (Source), newMetadataCacheWithProvider)
import Ecluse.Core.Server.Cache.Backend (BackendStorage (ExternalStorage))
import Ecluse.Core.Server.Cache.Provider (cacheProvider)
import Ecluse.Core.Server.Metadata (ecosystemMetadataReads, metadataErrorCause, newMetadataReads, privateMetadataClient, publicMetadataClient, selectVersion, withinRequestCap)
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpCacheRequest, mpUpstreamFetchError, mpVersionCacheRequest))
import Ecluse.Core.Version (Version)
import Ecluse.Test.Deadline (untracedClient, withExchangeClient, withSweeper)
import Ecluse.Test.Package (npmVersion, pypiVersion, requestsName, sampleManifest, unscopedNpm)
import Ecluse.Test.Port (noopMetricsPort, passthroughTracingPort)
import Ecluse.Test.Registry.Npm.Metadata (npmRead)
import Ecluse.Test.Server.Cache (cachedMetadata, defaultCacheConfig, externalOperations, newMetadataCache)
import Ecluse.Test.Snapshot (digestOf, readDetails)
import Ecluse.Test.Stub (allCaptured, headerValue, stubBaseUrl, withStub)

-- | Selected reads use the chosen provider without hydrating a full document.
spec :: Spec
spec = do
    selectVersionSpec
    preparationSpec
    -- Raw callback fixtures below need only the origin's credential posture.
    exchanges <- runIO (untracedClient <$> newManager defaultManagerSettings <*> newDeadlines)
    let anonymous = anonymousOrigin defaultLimits exchanges (mkBaseRequest stubUrl)
        perCaller = perCallerOrigin defaultLimits exchanges (mkBaseRequest stubUrl) Nothing

    describe "publicMetadataClient -- selected retention" $ do
        it "keeps full listing and selected retention independent" $ do
            full <- newIORef []
            version <- newIORef []
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                port =
                    noopMetricsPort
                        { mpCacheRequest = \r -> modifyIORef' full (r :)
                        , mpVersionCacheRequest = \r -> modifyIORef' version (r :)
                        }
                observedReads = newMetadataReads port noLog noInvalidLog noFetchLog (const (countingFull calls info)) (const (countingVersion calls info)) anonymous
                client = publicMetadataClient cache source observedReads
            _ <- fetchFullManifest client name
            _ <- fetchVersionMetadata client name (npmVersion "1.0.0")
            _ <- fetchVersionMetadata client name (npmVersion "9.0.0")
            readIORef full `shouldReturn` [Metric.Miss]
            readIORef version `shouldReturn` [Metric.Miss, Metric.Miss]
            readIORef calls `shouldReturn` 3

        it "counts one version-store outcome per cold or retained selected read" $ do
            full <- newIORef []
            version <- newIORef []
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                port =
                    noopMetricsPort
                        { mpCacheRequest = \r -> modifyIORef' full (r :)
                        , mpVersionCacheRequest = \r -> modifyIORef' version (r :)
                        }
                observedReads = newMetadataReads port noLog noInvalidLog noFetchLog (const (countingFull calls info)) (const (countingVersion calls info)) anonymous
                client = publicMetadataClient cache source observedReads
            replicateM_ 2 (fetchVersionMetadata client name (npmVersion "1.0.0"))
            readIORef full `shouldReturn` []
            readIORef version `shouldReturn` [Metric.Hit, Metric.Miss]
            readIORef calls `shouldReturn` 1

        it "fetches a selected representation after a full listing" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0", "2.0.0"]
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            _ <- fetchFullManifest client name
            readIORef calls `shouldReturn` 1
            found <- fetchVersionMetadata client name (npmVersion "1.0.0")
            fmap (fmap pkgVersion . readDetails) found `shouldBe` Right (Just (npmVersion "1.0.0"))
            readIORef calls `shouldReturn` 2

        it "pairs a selected read with its own upstream object" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0", "2.0.0"]
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            _ <- fetchFullManifest client name
            found <- fetchVersionMetadata client name (npmVersion "1.0.0")
            fmap (fmap vdRaw . vrVersion) found `shouldBe` Right (Just (Just (markedObject "cold")))
            readIORef calls `shouldReturn` 2

        it "keys selected pairs by version" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0", "2.0.0"]
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            _ <- fetchFullManifest client name
            older <- fetchVersionMetadata client name (npmVersion "1.0.0")
            newer <- fetchVersionMetadata client name (npmVersion "2.0.0")
            fmap (fmap vdRaw . vrVersion) older `shouldBe` Right (Just (Just (markedObject "cold")))
            fmap (fmap vdRaw . vrVersion) newer `shouldBe` Right (Just (Just (markedObject "cold")))
            fmap (fmap (pkgVersion . vdDetails) . vrVersion) newer `shouldBe` Right (Just (npmVersion "2.0.0"))
            readIORef calls `shouldReturn` 3

        it "cold: leads a selective single-version fetch, caches it, and a repeat hits the version cache" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            cold <- fetchVersionMetadata client name (npmVersion "1.0.0")
            fmap (fmap pkgVersion . readDetails) cold `shouldBe` Right (Just (npmVersion "1.0.0"))
            readIORef calls `shouldReturn` 1
            warmHit <- fetchVersionMetadata client name (npmVersion "1.0.0")
            fmap (fmap pkgVersion . readDetails) warmHit `shouldBe` Right (Just (npmVersion "1.0.0"))
            readIORef calls `shouldReturn` 1
            -- The cold single-version path stays isolated on writes: it never populated the
            -- shared full-packument cache (only the version cache).
            cachedMetadata noopMetricsPort cache source name `shouldReturn` Nothing

        it "re-serves the cold pair whole from the version cache: the selected raw object, no re-fetch" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            cold <- fetchVersionMetadata client name (npmVersion "1.0.0")
            warmHit <- fetchVersionMetadata client name (npmVersion "1.0.0")
            fmap (fmap vdRaw . vrVersion) cold `shouldBe` Right (Just (Just (markedObject "cold")))
            warmHit `shouldBe` cold
            readIORef calls `shouldReturn` 1

        it "keeps a cached pair as built: a later full fetch never re-pairs it" $ do
            -- A pair's two sides always come from one fetch, so the version-cache hit wins over
            -- a full entry that arrived later, rather than mixing the two bodies.
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            _ <- fetchVersionMetadata client name (npmVersion "1.0.0")
            _ <- fetchFullManifest client name
            again <- fetchVersionMetadata client name (npmVersion "1.0.0")
            fmap (fmap vdRaw . vrVersion) again `shouldBe` Right (Just (Just (markedObject "cold")))
            readIORef calls `shouldReturn` 2

        it "partitions pairs by source: another origin's warm entry never pairs this origin's select" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                here = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
                elsewhere = publicClientAt (Source "https://other.example") anonymous cache (countingFull calls info) (countingVersion calls info)
            _ <- fetchFullManifest here name
            found <- fetchVersionMetadata elsewhere name (npmVersion "1.0.0")
            fmap (fmap vdRaw . vrVersion) found `shouldBe` Right (Just (Just (markedObject "cold")))
            readIORef calls `shouldReturn` 2

        it "carries the document's own latest on both the cold read and the warm select" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = tagged (manifest name ["1.0.0", "2.0.0"]) "2.0.0"
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            cold <- fetchVersionMetadata client name (npmVersion "1.0.0")
            fmap vrUpstreamLatest cold `shouldBe` Right (Just (npmVersion "2.0.0"))
            fmap vrBodyBytes cold `shouldBe` Right 17
            _ <- fetchFullManifest client name
            warm <- fetchVersionMetadata client name (npmVersion "2.0.0")
            fmap vrUpstreamLatest warm `shouldBe` Right (Just (npmVersion "2.0.0"))

        it "preserves each source byte count across repeated full and selected reads" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            firstRead <- fetchFullManifest client name
            fullHit <- fetchFullManifest client name
            warm <- fetchVersionMetadata client name (npmVersion "1.0.0")
            fmap manifestBodyBytes firstRead `shouldBe` Right 9
            fmap manifestBodyBytes fullHit `shouldBe` Right 9
            fmap vrBodyBytes warm `shouldBe` Right 17
            readIORef calls `shouldReturn` 3

        it "caches a determined absence: an absent version is a Nothing re-served without a re-fetch" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            absent <- fetchVersionMetadata client name (npmVersion "2.0.0")
            fmap (fmap pkgVersion . readDetails) absent `shouldBe` Right Nothing
            readIORef calls `shouldReturn` 1
            absentHit <- fetchVersionMetadata client name (npmVersion "2.0.0")
            fmap (fmap pkgVersion . readDetails) absentHit `shouldBe` Right Nothing
            readIORef calls `shouldReturn` 1

    describe "selected provider reads" $
        it "uses the selected capability without reading or rehydrating full metadata" $ do
            fullReads <- newIORef (0 :: Int)
            versionReads <- newIORef (0 :: Int)
            originReads <- newIORef (0 :: Int)
            let selected = VersionRead{vrVersion = Just (VersionDoc (details name "1.0.0") (Just (markedObject "selected-provider"))), vrBodyBytes = 31, vrUpstreamLatest = Just (npmVersion "1.0.0"), vrUnusable = False}
                full = externalOperations (\_ _ -> modifyIORef' fullReads (+ 1) $> Nothing) (\_ _ -> pass)
                version = externalOperations (\_ _ -> modifyIORef' versionReads (+ 1) $> Just selected) (\_ _ -> pass)
            cache <- newMetadataCacheWithProvider (cacheProvider (ExternalStorage 100000) Nothing (Just full) (Just version) Nothing)
            let client = publicClient anonymous cache (unreachableFull originReads) (failingVersion originReads)
            fetchVersionMetadata client name (npmVersion "1.0.0") `shouldReturn` Right selected
            readIORef versionReads `shouldReturn` 1
            readIORef fullReads `shouldReturn` 0
            readIORef originReads `shouldReturn` 0

    describe "the default local policy" $
        it "fetches selected metadata after a full read, then retains only the selected result" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                client = publicClient anonymous cache (countingFull calls info) (countingVersion calls info)
            _ <- fetchFullManifest client name
            firstRead <- fetchVersionMetadata client name (npmVersion "1.0.0")
            fetchVersionMetadata client name (npmVersion "1.0.0") `shouldReturn` firstRead
            readIORef calls `shouldReturn` 2
            cachedMetadata noopMetricsPort cache source name `shouldReturn` Nothing

    describe "the caching policy each builder settles" $
        it "an uncached handle fetches on every call (the per-client private origin)" $ do
            calls <- newIORef (0 :: Int)
            let info = manifest name ["1.0.0"]
                client =
                    privateMetadataClient (newMetadataReads noopMetricsPort noLog noInvalidLog noFetchLog (const (countingFull calls info)) (const (countingVersion calls info)) perCaller)
            _ <- fetchFullManifest client name
            _ <- fetchFullManifest client name
            readIORef calls `shouldReturn` 2

    describe "withinRequestCap" $
        it "fails a read that outlives the serve-path cap with the transport timeout" $
            withSweeper $ \deadlines -> do
                -- A 0.5 s cap, far below the 20 s read.
                progress <- either (fail . show) pure (mkProgressFloor 0.5 0.25 1)
                let stalled = threadDelay 20_000_000 $> Left MetadataAbsent
                    client = privateMetadataClient (withinRequestCap deadlines progress (newMetadataReads noopMetricsPort noLog noInvalidLog noFetchLog (\_ _ -> stalled) (\_ _ _ -> stalled) perCaller))
                full <- fetchFullManifest client name
                single <- fetchVersionMetadata client name (npmVersion "1.0.0")
                map timeoutCause [void full, void single] `shouldBe` replicate 2 (Just TransportTimeout)

    describe "metadata read handles -- failure propagation" $ do
        for_ httpFailures $ \(refusal, expectedCause) ->
            it ("records and preserves " <> show refusal <> " on every read") $ do
                causes <- newIORef []
                failures <- newIORef []
                let port = noopMetricsPort{mpUpstreamFetchError = \upstream cause -> modifyIORef' causes ((upstream, cause) :)}
                    recordFailure who err = modifyIORef' failures ((who, err) :)
                    client = privateMetadataClient (newMetadataReads port recordFailure noInvalidLog noFetchLog (\_ _ -> pure (Left refusal)) (\_ _ _ -> pure (Left refusal)) perCaller)
                replicateM_ 2 $ do
                    full <- fetchFullManifest client name
                    void full `shouldBe` Left refusal
                    single <- fetchVersionMetadata client name (npmVersion "1.0.0")
                    void single `shouldBe` Left refusal
                readIORef causes `shouldReturn` replicate 4 (Metric.Private, expectedCause)
                readIORef failures `shouldReturn` replicate 4 (name, refusal)

        for_ httpFailures $ \(failure, _) ->
            it ("caches neither full nor selective " <> show failure <> " responses") $ do
                calls <- newIORef (0 :: Int)
                cache <- newMetadataCache defaultCacheConfig
                let failRead _ = modifyIORef' calls (+ 1) $> Left failure
                    client = publicClient anonymous cache failRead (\_ _ -> failRead ())
                replicateM_ 2 $ do
                    full <- fetchFullManifest client name
                    void full `shouldBe` Left failure
                    single <- fetchVersionMetadata client name (npmVersion "1.0.0")
                    void single `shouldBe` Left failure
                readIORef calls `shouldReturn` 4

        it "an unreachable upstream is not cached: the next resolve fetches afresh" $ do
            calls <- newIORef (0 :: Int)
            cache <- newMetadataCache defaultCacheConfig
            let info = manifest name ["1.0.0"]
                outage = unreachableFull calls
                recovered = countingFull calls info
            first' <- fetchFullManifest (publicClient anonymous cache outage (failingVersion calls)) name
            isUnreachable first' `shouldBe` True
            cachedMetadata noopMetricsPort cache source name `shouldReturn` Nothing
            second' <- fetchFullManifest (publicClient anonymous cache recovered (failingVersion calls)) name
            fmap (infoName . manifestInfo) second' `shouldBe` Right name
            readIORef calls `shouldReturn` 2

        for_ [(TransportTimeout, Metric.Timeout), (TransportUnreachable, Metric.Connection), (TransportTls, Metric.Connection), (TransportProtocol, Metric.Connection)] $ \(cause, expected) ->
            it ("records a " <> show cause <> " read as " <> show expected) $
                metadataErrorCause (MetadataFetch (FetchTransport (transportFault cause "refused"))) `shouldBe` expected

        it "records the public upstream and the Connection error cause for an unreachable upstream" $ do
            calls <- newIORef (0 :: Int)
            causes <- newIORef ([] :: [(Metric.Upstream, Metric.Cause)])
            cache <- newMetadataCache defaultCacheConfig
            let port = noopMetricsPort{mpUpstreamFetchError = \upstream cause -> atomicModifyIORef' causes (\cs -> ((upstream, cause) : cs, ()))}
                client =
                    publicMetadataClient cache source (newMetadataReads port noLog noInvalidLog noFetchLog (const (unreachableFull calls)) (const (failingVersion calls)) anonymous)
            _ <- fetchFullManifest client name
            readIORef causes `shouldReturn` [(Metric.Public, Metric.Connection)]

        it "logs a failure once per real fetch: coalesced followers never re-log" $ do
            completed <- timeout 5_000_000 $ do
                -- Coalesced followers share the failing leader's typed Left, and the failure log fires
                -- once inside the leader, never per follower.
                fetches <- newIORef (0 :: Int)
                failureLogs <- newIORef (0 :: Int)
                started <- newEmptyMVar
                release <- newEmptyMVar
                joined <- newEmptyMVar
                cache <- newMetadataCache defaultCacheConfig
                let blockingOutage _name = do
                        atomicModifyIORef' fetches (\n -> (n + 1, ()))
                        _ <- tryPutMVar started ()
                        takeMVar release
                        pure (Left (MetadataFetch (FetchTransport (transportFault TransportUnreachable "refused"))))
                    countingLog _name _err = atomicModifyIORef' failureLogs (\n -> (n + 1, ()))
                    metrics = noopMetricsPort{mpCacheRequest = \request -> when (request == Metric.Collapsed) (putMVar joined ())}
                    client =
                        publicMetadataClient cache source (newMetadataReads metrics countingLog noInvalidLog noFetchLog (const blockingOutage) (const (failingVersion fetches)) anonymous)
                (results, ()) <-
                    concurrently
                        (mapConcurrently (const (fetchFullManifest client name)) [1 .. 8 :: Int])
                        ( do
                            takeMVar started
                            replicateM_ 7 (takeMVar joined)
                            putMVar release ()
                        )
                map isUnreachable results `shouldBe` replicate 8 True
                readIORef fetches `shouldReturn` 1
                readIORef failureLogs `shouldReturn` 1
            completed `shouldBe` Just ()

selectVersionSpec :: Spec
selectVersionSpec = describe "selectVersion" $ do
    it "associates a native PyPI version with its canonical manifest entry" $ do
        let info = manifestInfo (sampleManifest requestsName [pypiVersion "1"])
        selectVersion (pypiVersion "1.0.0") info `shouldBe` Map.lookup "1" (infoVersions info)
        fmap pkgVersion (selectVersion (pypiVersion "1.0.0") info) `shouldBe` Just (pypiVersion "1")

    it "prefers an exact PyPI entry when both spellings exist" $ do
        let info = manifestInfo (sampleManifest requestsName (map pypiVersion ["1", "1.0.0"]))
        fmap pkgVersion (selectVersion (pypiVersion "1.0.0") info) `shouldBe` Just (pypiVersion "1.0.0")

    for_ ["2.0.0", "not-a-version", "1.0.0+local"] $ \rawVersion ->
        it ("leaves an unmatched PyPI version unavailable: " <> toString rawVersion) $ do
            let info = manifestInfo (sampleManifest requestsName [pypiVersion "1"])
            selectVersion (pypiVersion rawVersion) info `shouldBe` Nothing

    it "keeps exact lookup for an unparseable PyPI spelling" $ do
        let version = pypiVersion "nightly"
            info = manifestInfo (sampleManifest requestsName [version])
        fmap pkgVersion (selectVersion version info) `shouldBe` Just version

    it "leaves a version unavailable when the PyPI manifest has no releases" $ do
        let info = manifestInfo (sampleManifest requestsName [])
        selectVersion (pypiVersion "1.0.0") info `shouldBe` Nothing

    it "leaves npm spellings exact" $ do
        let info = manifest name ["1"]
        selectVersion (npmVersion "1.0.0") info `shouldBe` Nothing
        fmap pkgVersion (selectVersion (npmVersion "1") info) `shouldBe` Just (npmVersion "1")

httpFailures :: [(MetadataError, Metric.Cause)]
httpFailures =
    [(MetadataAuthorisationFailure code, Metric.OtherCause) | code <- [401, 403]]
        <> [(MetadataAbsent, Metric.NotFound)]
        <> [(MetadataHttpFailure code Nothing, Metric.UpstreamStatus) | code <- [301, 400, 408, 429, 500, 503]]
        <> [(MetadataUndecodable, Metric.Decode)]

preparationSpec :: Spec
preparationSpec = describe "origin preparation" $ do
    it "prepares only public full and selected cache leaders" $
        withStub status200 "{\"name\":\"is-odd\",\"versions\":{}}" $ \stub ->
            withExchangeClient (newManager defaultManagerSettings) $ \exchanges -> do
                prepared <- newIORef (0 :: Int)
                fullValues <- newIORef Map.empty
                versionValues <- newIORef Map.empty
                let fullStore = externalOperations (\_ key -> Map.lookup key <$> readIORef fullValues) (\key value -> modifyIORef' fullValues (Map.insert key value))
                    versionStore = externalOperations (\_ key -> Map.lookup key <$> readIORef versionValues) (\key value -> modifyIORef' versionValues (Map.insert key value))
                cache <- newMetadataCacheWithProvider (cacheProvider (ExternalStorage 100000) Nothing (Just fullStore) (Just versionStore) Nothing)
                let factory = PrepareRead $ \selectedOrigin -> do
                        ocToken selectedOrigin `shouldBe` Nothing
                        atomicModifyIORef' prepared (\count -> (count + 1, ()))
                        pure (Right npmRead)
                    origin = anonymousOrigin defaultLimits exchanges (mkBaseRequest (loopbackRegistryUrl (stubBaseUrl stub)))
                    preparedReads = ecosystemMetadataReads factory passthroughTracingPort noopMetricsPort noLog noInvalidLog noFetchLog origin
                    client = publicMetadataClient cache source preparedReads
                full <- mapConcurrently (const (fetchFullManifest client name)) [1 .. 8 :: Int]
                map void full `shouldBe` replicate 8 (Right ())
                single <- mapConcurrently (const (fetchVersionMetadata client name (npmVersion "1.0.0"))) [1 .. 8 :: Int]
                map void single `shouldBe` replicate 8 (Right ())
                void <$> fetchFullManifest client name `shouldReturn` Right ()
                void <$> fetchVersionMetadata client name (npmVersion "1.0.0") `shouldReturn` Right ()
                readIORef prepared `shouldReturn` 2
                length <$> allCaptured stub `shouldReturn` 2

    it "prepares private reads separately with each caller's actual credential" $
        withStub status200 "{\"name\":\"is-odd\",\"versions\":{}}" $ \stub ->
            withExchangeClient (newManager defaultManagerSettings) $ \exchanges -> do
                prepared <- newIORef []
                let firstToken = Just (bareCredential (mkSecret "first"))
                    secondToken = Just (bareCredential (mkSecret "second"))
                    factory = PrepareRead $ \selectedOrigin -> do
                        atomicModifyIORef' prepared (\tokens -> (ocToken selectedOrigin : tokens, ()))
                        pure (Right npmRead)
                    client token =
                        privateMetadataClient $
                            ecosystemMetadataReads
                                factory
                                passthroughTracingPort
                                noopMetricsPort
                                noLog
                                noInvalidLog
                                noFetchLog
                                (perCallerOrigin defaultLimits exchanges (mkBaseRequest (loopbackRegistryUrl (stubBaseUrl stub))) token)
                outcomes <-
                    mapConcurrently
                        (\token -> concurrently (void <$> fetchFullManifest (client token) name) (void <$> fetchVersionMetadata (client token) name (npmVersion "1.0.0")))
                        [firstToken, firstToken, secondToken, secondToken]
                outcomes `shouldBe` replicate 4 (Right (), Right ())
                tokens <- readIORef prepared
                length tokens `shouldBe` 8
                map (\token -> length (filter (== token) tokens)) [firstToken, secondToken] `shouldBe` [4, 4]
                sort . map (headerValue "Authorization") <$> allCaptured stub
                    `shouldReturn` (replicate 4 (Just "Bearer first") <> replicate 4 (Just "Bearer second"))

    it "preserves preparation failures without fetching or retaining metadata" $
        withStub status200 "{}" $ \stub ->
            withExchangeClient (newManager defaultManagerSettings) $ \exchanges -> do
                prepared <- newIORef (0 :: Int)
                cache <- newMetadataCache defaultCacheConfig
                let refusal = MetadataAuthorisationFailure 401
                    factory = PrepareRead $ \_ -> do
                        modifyIORef' prepared (+ 1)
                        pure (Left refusal)
                    origin = anonymousOrigin defaultLimits exchanges (mkBaseRequest (loopbackRegistryUrl (stubBaseUrl stub)))
                    client = publicMetadataClient cache source (ecosystemMetadataReads factory passthroughTracingPort noopMetricsPort noLog noInvalidLog noFetchLog origin)
                replicateM_ 2 $ do
                    void <$> fetchFullManifest client name `shouldReturn` Left refusal
                    void <$> fetchVersionMetadata client name (npmVersion "1.0.0") `shouldReturn` Left refusal
                readIORef prepared `shouldReturn` 4
                allCaptured stub `shouldReturn` []

    it "includes preparation in the raw read's request deadline" $
        withExchangeClient (newManager defaultManagerSettings) $ \exchanges -> withSweeper $ \deadlines -> do
            progress <- either (fail . show) pure (mkProgressFloor 0.5 0.25 1)
            let factory = PrepareRead (\_ -> threadDelay 20_000_000 $> Left MetadataAbsent)
                origin = perCallerOrigin defaultLimits exchanges (mkBaseRequest stubUrl) Nothing
                preparedReads = ecosystemMetadataReads factory passthroughTracingPort noopMetricsPort noLog noInvalidLog noFetchLog origin
                client = privateMetadataClient (withinRequestCap deadlines progress preparedReads)
            full <- fetchFullManifest client name
            single <- fetchVersionMetadata client name (npmVersion "1.0.0")
            map timeoutCause [void full, void single] `shouldBe` replicate 2 (Just TransportTimeout)

name :: PackageName
name = unscopedNpm "is-odd"

source :: Source
source = Source "https://public.example"

noLog :: PackageName -> MetadataError -> IO ()
noLog _ _ = pure ()

noInvalidLog :: PackageName -> PackageInfo -> IO ()
noInvalidLog _ _ = pure ()

noFetchLog :: PackageName -> IO ()
noFetchLog _ = pure ()

publicClient ::
    OriginFor Public ->
    MetadataCache ->
    (PackageName -> IO (Either MetadataError Manifest)) ->
    (PackageName -> Version -> IO (Either MetadataError VersionRead)) ->
    MetadataClient
publicClient = publicClientAt source

publicClientAt ::
    Source ->
    OriginFor Public ->
    MetadataCache ->
    (PackageName -> IO (Either MetadataError Manifest)) ->
    (PackageName -> Version -> IO (Either MetadataError VersionRead)) ->
    MetadataClient
publicClientAt at origin cache full version =
    publicMetadataClient cache at (newMetadataReads noopMetricsPort noLog noInvalidLog noFetchLog (const full) (const version) origin)

-- The raw object the fixtures mark each version with, so a case can tell which body it came from.
markedObject :: Text -> CachedDoc
markedObject marker = fst npmCached (object ["marker" .= marker])

-- A never-dialled loopback origin, so no fixture here reaches the network.
stubUrl :: RegistryUrl
stubUrl = loopbackRegistryUrl "http://localhost:1"

-- The full fetch's raw document marks every version object with its own key.
countingFull :: IORef Int -> PackageInfo -> PackageName -> IO (Either MetadataError Manifest)
countingFull calls info _name = do
    atomicModifyIORef' calls (\n -> (n + 1, ()))
    pure (Right Manifest{manifestInfo = info, manifestRaw = fst npmCached packument, manifestBodyBytes = 9, manifestRetainedEntries = noRetainedEntries, manifestDigest = digestOf "raw-bytes"})
  where
    packument :: Value
    packument = object ["versions" .= object [Key.fromText v .= object ["marker" .= v] | v <- Map.keys (infoVersions info)]]

-- The selective fetch marks its raw object as the cold path's.
countingVersion :: IORef Int -> PackageInfo -> PackageName -> Version -> IO (Either MetadataError VersionRead)
countingVersion calls info _name version = do
    atomicModifyIORef' calls (\n -> (n + 1, ()))
    pure . Right $
        VersionRead
            { vrVersion = (\selected -> VersionDoc{vdDetails = selected, vdRaw = Just (markedObject "cold")}) <$> selectVersion version info
            , vrBodyBytes = 17
            , vrUpstreamLatest = Map.lookup "latest" (infoDistTags info)
            , vrUnusable = False
            }

unreachableFull :: IORef Int -> PackageName -> IO (Either MetadataError Manifest)
unreachableFull calls _name = do
    atomicModifyIORef' calls (\n -> (n + 1, ()))
    pure (Left (MetadataFetch (FetchTransport (transportFault TransportUnreachable "refused"))))

isUnreachable :: Either MetadataError Manifest -> Bool
isUnreachable = \case
    Left (MetadataFetch (FetchTransport _)) -> True
    _ -> False

failingVersion :: IORef Int -> PackageName -> Version -> IO (Either MetadataError VersionRead)
failingVersion calls _name _version = do
    atomicModifyIORef' calls (\n -> (n + 1, ()))
    pure (Left MetadataUndecodable)

manifest :: PackageName -> [Text] -> PackageInfo
manifest who versions =
    PackageInfo
        { infoName = who
        , infoVersions = Map.fromList [(v, details who v) | v <- versions]
        , infoDistTags = Map.empty
        , infoInvalidEntries = []
        }

-- The same snapshot with a declared release tag, for the tag-carrying cases.
tagged :: PackageInfo -> Text -> PackageInfo
tagged info raw = info{infoDistTags = Map.singleton "latest" (npmVersion raw)}

details :: PackageName -> Text -> PackageDetails
details who rawVer =
    PackageDetails
        { pkgName = who
        , pkgVersion = npmVersion rawVer
        , pkgPublishedAt = Nothing
        , pkgInstallCode = NoCodeOnInstall
        , pkgDependencySources = RegistryDependencies
        , pkgAvailability = Available
        , pkgArtifacts = artifact :| []
        }
  where
    artifact =
        Artifact
            { artEntryKey = ObjectEntry rawVer
            , artFilename = "pkg-" <> rawVer <> ".tgz"
            , artUrl = "https://example.test/pkg-" <> rawVer <> ".tgz"
            , artHashes = []
            , artCoreMetadata = Nothing
            , artSize = Nothing
            }

timeoutCause :: Either MetadataError () -> Maybe TransportCause
timeoutCause = \case
    Left (MetadataFetch (FetchTransport fault)) -> Just (tfCause fault)
    _ -> Nothing
