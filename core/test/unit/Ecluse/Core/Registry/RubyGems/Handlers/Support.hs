-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Native RubyGems mounts over held fixtures, shared by the handler specs.
module Ecluse.Core.Registry.RubyGems.Handlers.Support (
    CoordinateSources (..),
    metadataPaths,
    compressing,
    responseTag,
    withDirectorySources,
    withDirectoryBodies,
    withDirectoryFaults,
    oversizedPublicDirectory,
    recordingDirectorySpans,
    recordingFetches,
    withNative,
    withNativeArchive,
    withAmbiguousNative,
    withCoordinateSources,
    withCoordinateSourceHeader,
    checkCoordinateResponse,
    coordinateListings,
    coordinateBudgetHeader,
    coordinatePrivateMetadataReads,
    missingDatabaseForVersion,
    metadataByteCap,
    countLimits,
    warmCoordinateCache,
    warmPublicDocuments,
    chargedAtResponse,
    capture,
    captureWithLog,
) where

import Data.ByteString qualified as BS
import Data.List (lookup)
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (UTCTime), fromGregorian)
import Katip (LogEnv)
import Network.HTTP.Types (Header, Method, Status, status200, status404)
import Network.Wai (Request (..), defaultRequest, pathInfo, responseLBS)
import Network.Wai.Handler.Warp (testWithApplication)
import Network.Wai.Test (SRequest (SRequest), SResponse (..), runSession, setPath, srequest)
import Test.Hspec

import Ecluse.Core.Registry.RubyGems.Adapter (rubyGemsAdapter)
import Ecluse.Core.Registry.RubyGems.Credential (rubyReadCredential)
import Ecluse.Core.Registry.RubyGems.FirstParty (projectFirstPartyEntry, rubyGemsFirstPartyName)
import Ecluse.Core.Registry.RubyGems.Project (projectName)
import Ecluse.Core.Registry.RubyGems.Route (rubyGemsRouter)
import Ecluse.Core.Rules (PreparedRule (prepEval), RuleEval (PerPackage, PerVersion), prepare)
import Ecluse.Core.Rules.Types (FailureAlignment (FailDeny), Inability (NoDatabaseLoaded), Rule (AllowIfOlderThan), RuleEvidence (evVersion), RuleVerdict (CannotVet))
import Ecluse.Core.Security (Limits (maxMetadataBytes, maxVersionCount))
import Ecluse.Core.Security.Egress (RegistryUrl, registryUrlText)
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Admission (newServeAdmissionTuned)
import Ecluse.Core.Server.Admission.Meter (MeterSettings (..), meterSnapshot, newMemoryMeter)
import Ecluse.Core.Server.Admission.Types (ChargeFactors (ChargeFactors), MeterSnapshot (snChargedBytes))
import Ecluse.Core.Server.Cache (Source (Source))
import Ecluse.Core.Server.Context (MountBinding (..), PackumentDeps (..), RequestCtx (RequestCtx), ResponseAction (..), RouteAction (RouteAction), ServeRuntime (srMemoryMeter, srMetadataCache, srMetrics, srTracing), pdPublicBaseUrl, runHandler)
import Ecluse.Core.Server.Contract (responseToWai)
import Ecluse.Core.Server.Encoding (MetadataCompression (GzipWhenAccepted))
import Ecluse.Core.Server.Upstream (MirrorServePlan (NoMirrorWrite))
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpUpstreamFetch, mpUpstreamFetchError))
import Ecluse.Core.Telemetry.Span (TracingPort (spanDirectoryDecode, spanDirectoryFetch))
import Ecluse.Core.Version (renderVersion)
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Log (newTestLogEnv)
import Ecluse.Test.Port (noopMetricsPort, passthroughTracingPort)
import Ecluse.Test.Registry.RubyGems.Fixtures (RubyRelease (..), loadRubyReleasesFrom, rubyRelease)
import Ecluse.Test.Rules (atDefaultPrecedence, inertRuleDeps)
import Ecluse.Test.Server.Cache (cachedMetadata, newRetainingMetadataCache)
import Ecluse.Test.Server.Handler (testServeRuntimeWith)
import Ecluse.Test.Server.Mount (serveDepsFor)
import Ecluse.Test.Support (expectRight)

metadataPaths :: [ByteString]
metadataPaths =
    [ "/versions"
    , "/info/ecluse-fixture-root"
    , "/quick/Marshal.4.8/ecluse-fixture-root-1.0.0.gemspec.rz"
    ]

compressing :: MountBinding -> MountBinding
compressing binding = binding{bindingPackumentDeps = (bindingPackumentDeps binding){pdMetadataCompression = GzipWhenAccepted}}

responseTag :: SResponse -> IO ByteString
responseTag response = maybe (expectationFailure "the admitted metadata response omitted its ETag" >> pure "") pure (lookup "ETag" (simpleHeaders response))

withDirectorySources :: (ServeRuntime -> MountBinding -> IORef [([Text], [Header])] -> IORef Status -> IO a) -> IO a
withDirectorySources = withDirectoryBodies "---\npublic-gem 1.0 \n" "---\nprivate-gem 1.0 \n"

-- | Serve the given public and private @/versions@ bodies to a merging mount.
withDirectoryBodies :: LByteString -> LByteString -> (ServeRuntime -> MountBinding -> IORef [([Text], [Header])] -> IORef Status -> IO a) -> IO a
withDirectoryBodies publicBody privateBody use =
    withDirectoryFaults publicBody privateBody (\runtime binding hits privateStatus _ -> use runtime binding hits privateStatus)

-- | 'withDirectoryBodies' with the private, then the public, directory status held for the test to change.
withDirectoryFaults :: LByteString -> LByteString -> (ServeRuntime -> MountBinding -> IORef [([Text], [Header])] -> IORef Status -> IORef Status -> IO a) -> IO a
withDirectoryFaults publicBody privateBody use = do
    hits <- newIORef []
    privateStatus <- newIORef status200
    publicStatus <- newIORef status200
    let answer variable body hinted = do
            status <- readIORef variable
            pure (responseLBS status [("Retry-After", "30") | hinted && status /= status200] body)
        upstream request respond = do
            modifyIORef' hits (<> [(pathInfo request, requestHeaders request)])
            case pathInfo request of
                -- Only a private failure carries a delay. A public one would start the public cooldown.
                ["private", "versions"] -> answer privateStatus privateBody True >>= respond
                ["public", "versions"] -> answer publicStatus publicBody False >>= respond
                _ -> respond (responseLBS status404 [] "")
    testWithApplication (pure upstream) $ \port -> do
        let base = "http://localhost:" <> show port
        withNativeOrigins (Just (loopbackRegistryUrl (base <> "/private/"))) (loopbackRegistryUrl (base <> "/public/")) $ \runtime binding ->
            use runtime binding hits privateStatus publicStatus

-- A public directory longer than the 40-byte cap its specs set, beside a private directory under it.
oversizedPublicDirectory :: LByteString
oversizedPublicDirectory = "---\n" <> mconcat (replicate 8 "public-gem 1.0 \n")

-- Record each directory fetch and decode span as it opens. Reading the record clears it.
recordingDirectorySpans :: ServeRuntime -> IO (ServeRuntime, IO [Text])
recordingDirectorySpans runtime = do
    seen <- newIORef []
    let opened :: Text -> IO a -> IO a
        opened name action = atomicModifyIORef' seen (\names -> (names <> [name], ())) *> action
        tracing = passthroughTracingPort{spanDirectoryFetch = opened "fetch", spanDirectoryDecode = opened "decode"}
    pure (runtime{srTracing = tracing}, atomicModifyIORef' seen ([],))

-- Record each upstream metadata fetch as its error cause or success status class, by upstream.
recordingFetches :: ServeRuntime -> IO (ServeRuntime, Metric.Upstream -> IO [Either Metric.Cause Metric.StatusClass])
recordingFetches runtime = do
    seen <- newIORef []
    let record event = atomicModifyIORef' seen (\events -> (events <> [event], ()))
        metrics = (srMetrics runtime){mpUpstreamFetch = \upstream status _ -> record (upstream, Right status), mpUpstreamFetchError = \upstream cause -> record (upstream, Left cause)}
    pure (runtime{srMetrics = metrics}, \upstream -> map snd . filter ((== upstream) . fst) <$> readIORef seen)

withNative :: (ServeRuntime -> MountBinding -> IORef [([Text], [Header])] -> IO a) -> IO a
withNative = withNativeArchive status200

-- | Serve the native fixtures with the given archive status.
withNativeArchive :: Status -> (ServeRuntime -> MountBinding -> IORef [([Text], [Header])] -> IO a) -> IO a
withNativeArchive archiveStatus use = do
    root <- BS.readFile "test/fixtures/rubygems/info/ecluse-fixture-root"
    leaf <- BS.readFile "test/fixtures/rubygems/info/ecluse-fixture-leaf"
    compact <- BS.readFile "test/fixtures/rubygems/quick/Marshal.4.8/ecluse-fixture-root-1.0.0.gemspec.rz"
    archive <- BS.readFile "test/fixtures/rubygems/gems/ecluse-fixture-root-1.0.0.gem"
    hits <- newIORef []
    let fixtures = Map.fromList [("ecluse-fixture-root", root), ("ecluse-fixture-leaf", leaf)]
        upstream request respond = do
            modifyIORef' hits (<> [(pathInfo request, requestHeaders request)])
            case pathInfo request of
                ["versions"] -> respond (responseLBS status200 [] "---\necluse-fixture-leaf 1.0.0 \necluse-fixture-root 1.0.0 \n")
                ["info", name] | Just body <- Map.lookup name fixtures -> respond (responseLBS status200 [] (fromStrict body))
                ["quick", "Marshal.4.8", "ecluse-fixture-root-1.0.0.gemspec.rz"] -> respond (responseLBS status200 [] (fromStrict compact))
                ["gems", "ecluse-fixture-root-1.0.0.gem"] -> respond (responseLBS archiveStatus [] (if archiveStatus == status200 then fromStrict archive else ""))
                _ -> respond (responseLBS status404 [] "")
    testWithApplication (pure upstream) $ \port -> do
        let origin = loopbackRegistryUrl ("http://localhost:" <> show port)
            -- One origin answers both legs, so first-party names keep each per-gem read to one request.
            owning binding = binding{bindingPackumentDeps = (bindingPackumentDeps binding){pdFirstParty = const True}}
        withNativeOrigins (Just origin) origin $ \runtime binding -> use runtime (owning binding) hits

withNativeOrigins :: Maybe RegistryUrl -> RegistryUrl -> (ServeRuntime -> MountBinding -> IO a) -> IO a
withNativeOrigins private public use = withSweeper $ \deadlines -> do
    admission <- newServeAdmissionTuned deadlines 1 0 0
    runtime <- testServeRuntimeWith deadlines admission noopMetricsPort
    let adapter = rubyGemsAdapter (ChargeFactors 1000 1000 1000)
        deps = serveDepsFor adapter private public NoMirrorWrite [] (pure (UTCTime (fromGregorian 2030 1 1) 0))
        binding = MountBinding ("rubygems" :| []) rubyGemsRouter rubyReadCredential deps Nothing
    use runtime binding

data CoordinateSources
    = OwnedCandidateSource Status
    | PublicCandidateSource
    | PublicMixedCandidateSource
    | MixedPolicyCandidateSource
    | CachedDeniedCandidateSource (IORef Status)
    | PublicDeniedPrivateCandidateSource Status
    | CheckedEmptyCandidateSource
    | InvalidInventoryCandidateSource
    | MixedPublicIntegrityCandidateSource
    | MixedTrustedIntegrityCandidateSource
    | PrivateCompactSource Status

withAmbiguousNative :: Status -> (ServeRuntime -> MountBinding -> IORef [[Text]] -> RubyRelease -> IO a) -> IO a
withAmbiguousNative = withCoordinateSources . OwnedCandidateSource

withCoordinateSources :: CoordinateSources -> (ServeRuntime -> MountBinding -> IORef [[Text]] -> RubyRelease -> IO a) -> IO a
withCoordinateSources = withCoordinateSourceHeader ""

withCoordinateSourceHeader :: ByteString -> CoordinateSources -> (ServeRuntime -> MountBinding -> IORef [[Text]] -> RubyRelease -> IO a) -> IO a
withCoordinateSourceHeader header sources use = do
    releases <- loadRubyReleasesFrom "test/fixtures/rubygems/coordinate-ambiguity"
    release <- rubyRelease releases "acme-1" "1.0" "ruby"
    hits <- newIORef []
    owned <- expectRight (projectFirstPartyEntry "acme")
    let age = case sources of OwnedCandidateSource _ -> 0; _ -> 604800
    rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowIfOlderThan age)]
    let (recent, admitted) = coordinateListings header release
        mixed = admitted <> BS.drop (BS.length header + 4) recent
        upstream request respond = do
            atomicModifyIORef' hits (\events -> (events <> [pathInfo request], ()))
            let answer status bytes = respond (responseLBS status [] (fromStrict bytes))
                answerBatchPrivate variable = do
                    status <- readIORef variable
                    answer status (if status == status200 then BS.drop (BS.length header) admitted else "")
            case pathInfo request of
                ["private", "info", "acme"] -> case sources of
                    OwnedCandidateSource status -> answer status ""
                    CachedDeniedCandidateSource variable -> answerBatchPrivate variable
                    _ -> answer status404 ""
                ["private", "info", "acme-1"] -> case sources of
                    MixedPolicyCandidateSource -> answer status200 admitted
                    CachedDeniedCandidateSource variable -> answerBatchPrivate variable
                    PublicDeniedPrivateCandidateSource status -> answer status ""
                    MixedPublicIntegrityCandidateSource -> answer status200 admitted
                    MixedTrustedIntegrityCandidateSource -> answer status200 recent
                    PrivateCompactSource _ -> answer status200 admitted
                    _ -> answer status404 ""
                ["public", "info", "acme"] -> case sources of
                    OwnedCandidateSource _ -> answer status200 recent
                    PublicCandidateSource -> answer status200 recent
                    CachedDeniedCandidateSource _ -> answer status200 recent
                    _ -> answer status404 ""
                ["public", "info", "acme-1"] -> answer status200 (case sources of PublicMixedCandidateSource -> mixed; MixedPolicyCandidateSource -> recent; CachedDeniedCandidateSource _ -> recent; PublicDeniedPrivateCandidateSource _ -> recent; CheckedEmptyCandidateSource -> "---\n"; PrivateCompactSource _ -> "---\n"; InvalidInventoryCandidateSource -> "---\n2.0 |checksum:invalid\n"; MixedPublicIntegrityCandidateSource -> mixed; _ -> admitted)
                ["public", "gems", "acme-1-1.0.gem"] -> respond (responseLBS status200 [("Content-Length", show (BS.length (releaseArchive release)))] (fromStrict (releaseArchive release)))
                ["public", "quick", "Marshal.4.8", "acme-1-1.0.gemspec.rz"] -> answer status200 (releaseCompact release)
                ["private", "quick", "Marshal.4.8", "acme-1-1.0.gemspec.rz"] -> case sources of
                    PrivateCompactSource status -> answer status ""
                    _ -> answer status404 ""
                _ -> answer status404 ""
    testWithApplication (pure upstream) $ \port -> do
        let base = "http://localhost:" <> show port
            private = case sources of
                OwnedCandidateSource _ -> Just privateBase
                MixedPolicyCandidateSource -> Just privateBase
                CachedDeniedCandidateSource _ -> Just privateBase
                PublicDeniedPrivateCandidateSource _ -> Just privateBase
                CheckedEmptyCandidateSource -> Just privateBase
                InvalidInventoryCandidateSource -> Just privateBase
                MixedPublicIntegrityCandidateSource -> Just privateBase
                MixedTrustedIntegrityCandidateSource -> Just privateBase
                PrivateCompactSource _ -> Just privateBase
                _ -> Nothing
            privateBase = loopbackRegistryUrl (base <> "/private/")
            firstParty = case sources of OwnedCandidateSource _ -> rubyGemsFirstPartyName (owned :| []); _ -> const False
        withNativeOrigins private (loopbackRegistryUrl (base <> "/public/")) $ \runtime binding -> do
            let deps = bindingPackumentDeps binding
                selected = binding{bindingPackumentDeps = deps{pdFirstParty = firstParty, pdRules = rules}}
            use runtime selected hits release

checkCoordinateResponse :: Method -> ByteString -> ByteString -> SResponse -> Expectation
checkCoordinateResponse method path body response = do
    simpleStatus response `shouldBe` status200
    simpleBody response `shouldBe` if method == "HEAD" then "" else fromStrict body
    let advertised = lookup "Content-Length" (simpleHeaders response)
        expected = show (BS.length body)
    if method == "HEAD" || path == "/gems/acme-1-1.0.gem"
        then advertised `shouldBe` Just expected
        else for_ advertised (`shouldBe` expected)

coordinateListings :: ByteString -> RubyRelease -> (ByteString, ByteString)
coordinateListings header release =
    ( header <> encodeUtf8 ("---\n2.0 |checksum:" <> releaseChecksum release <> ",ruby:>= 3.2,rubygems:>= 3.4,created_at:2029-12-31T00:00:00Z\n")
    , header <> encodeUtf8 ("---\n" <> releaseInfoRow release <> "\n")
    )

-- The native header is opaque. Its padding lets the source cap also fit an inflated compact specification.
coordinateBudgetHeader :: ByteString
coordinateBudgetHeader = "created_at: 2020-01-01T00:00:00Z\nx-test-padding: " <> BS.replicate 256 120 <> "\n"

coordinatePrivateMetadataReads :: [[Text]]
coordinatePrivateMetadataReads = [["private", "info", "acme"], ["private", "info", "acme-1"], ["public", "info", "acme"], ["public", "info", "acme-1"]]

missingDatabaseForVersion :: Text -> PreparedRule -> PreparedRule
missingDatabaseForVersion version rule = case prepEval rule of
    PerVersion evaluate -> rule{prepEval = PerVersion (\ctx evidence -> if renderVersion (evVersion evidence) == version then pure (CannotVet FailDeny NoDatabaseLoaded) else evaluate ctx evidence)}
    PerPackage _ -> rule

metadataByteCap :: Int -> MountBinding -> MountBinding
metadataByteCap cap binding =
    let deps = bindingPackumentDeps binding
     in binding{bindingPackumentDeps = deps{pdLimits = (pdLimits deps){maxMetadataBytes = cap}}}

countLimits :: Int -> MountBinding -> MountBinding
countLimits count binding =
    let deps = bindingPackumentDeps binding
     in binding{bindingPackumentDeps = deps{pdLimits = (pdLimits deps){maxVersionCount = count}}}

warmCoordinateCache :: ServeRuntime -> MountBinding -> IORef [[Text]] -> IO ServeRuntime
warmCoordinateCache uncached binding hits = warmPublicDocuments uncached binding hits [("acme", status404), ("acme-1", status200)]

warmPublicDocuments :: ServeRuntime -> MountBinding -> IORef [[Text]] -> [(Text, Status)] -> IO ServeRuntime
warmPublicDocuments uncached binding hits documents = do
    cache <- newRetainingMetadataCache
    let runtime = uncached{srMetadataCache = cache}
        source = Source (registryUrlText (pdPublicBaseUrl (bindingPackumentDeps binding)))
        listing name = capture runtime binding "GET" ("/info/" <> encodeUtf8 name) []
    responses <- forM documents $ \(name, expected) -> do
        response <- listing name
        simpleStatus response `shouldBe` expected
        pure response
    readIORef hits `shouldReturn` [["public", "info", name] | (name, _) <- documents]
    for_ documents $ \(raw, _) -> do
        name <- expectRight (projectName raw)
        retained <- cachedMetadata noopMetricsPort cache source name
        retained `shouldSatisfy` isJust
    writeIORef hits []
    for_ (zip documents responses) $ \((name, expected), original) -> do
        repeated <- listing name
        simpleStatus repeated `shouldBe` expected
        simpleBody repeated `shouldBe` simpleBody original
    readIORef hits `shouldReturn` []
    pure runtime

-- What the request holds when its response starts, under a meter that charges each byte.
chargedAtResponse :: ServeRuntime -> MountBinding -> ByteString -> IO (Int, SResponse)
chargedAtResponse runtime binding path = withSweeper $ \deadlines -> do
    meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = maxBound `div` 2, msStepBytes = 1, msEntryRoom = 1000, msEntryWaitMicros = 0}
    held <- newIORef 0
    logEnv <- newTestLogEnv
    let metered = runtime{srMemoryMeter = meter}
        observe = meterSnapshot meter >>= writeIORef held . snChargedBytes
    response <- runSession (srequest (SRequest (setPath defaultRequest path) "")) $ \incoming respond ->
        case rubyGemsRouter (requestMethod incoming) (requestHeaders incoming) (pathInfo incoming) of
            RouteAction contract (RunPipeline _ run) -> runHandler logEnv mempty (RequestCtx metered binding) (run incoming (\reply -> observe >> respond (responseToWai contract reply)))
            _ -> fail "expected a pipeline route"
    (,response) <$> readIORef held

capture :: ServeRuntime -> MountBinding -> Method -> ByteString -> [Header] -> IO SResponse
capture runtime binding method path headers = do
    logEnv <- newTestLogEnv
    captureWithLog logEnv runtime binding method path headers

captureWithLog :: LogEnv -> ServeRuntime -> MountBinding -> Method -> ByteString -> [Header] -> IO SResponse
captureWithLog logEnv runtime binding method path headers = do
    let request = setPath defaultRequest{requestMethod = method, requestHeaders = headers} path
    runSession (srequest (SRequest request "")) $ \incoming respond ->
        case rubyGemsRouter (requestMethod incoming) (requestHeaders incoming) (pathInfo incoming) of
            RouteAction contract action -> case action of
                AnswerLocally answer -> respond (responseToWai contract answer)
                AnswerRefusal answer -> respond (responseToWai contract (answer (pdHelp (bindingPackumentDeps binding))))
                RunPipeline _ run -> runHandler logEnv mempty (RequestCtx runtime binding) (run incoming (respond . responseToWai contract))
