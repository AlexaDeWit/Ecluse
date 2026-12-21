-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Matched native and managed listings through the measured HTTP proxy and state transport, one protocol per ecosystem.
module Ecluse.BenchLoad.ManagedMirror (
    ManagedProtocol,
    managedMirrorScenarios,
    pypiManaged,
    cargoManaged,
    rubyGemsManaged,
) where

import Data.Aeson (Value (Null, Object, String), encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString.Lazy qualified as LBS
import Data.List (lookup)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Text.IO qualified as TIO
import Network.HTTP.Client qualified as HTTP
import Network.HTTP.Types (Header, hContentType, status200, status304, status404)
import Network.HTTP.Types.Header (hETag, hIfNoneMatch)
import Network.Wai (Application, Request, Response, pathInfo, rawPathInfo, requestHeaders, responseLBS)
import Network.Wai.Handler.Warp (testWithApplication)
import System.Directory (createDirectoryIfMissing)
import System.Exit (ExitCode (ExitSuccess))
import System.IO.Temp (withTempDirectory)
import System.Process (readProcessWithExitCode)

import Ecluse.BenchLoad.Error (benchFail)
import Ecluse.BenchLoad.Fixture (delayUpstream, fetchChecked, httpTarget, longCacheTtl, withProxyPortsConfigured)
import Ecluse.BenchLoad.Harness (LoadKnobs (lkUpstreamLatencyMicros), Scenario (..), Target, scenario)
import Ecluse.BenchLoad.ProxyProcess (ProxySettings (..), mirrorStateBucket, privateStubHost)
import Ecluse.Core.Ecosystem (Ecosystem (Cargo, PyPI, RubyGems))
import Ecluse.Core.Mirror.State (StateTarget, encodeProjectRecord, stateTarget)
import Ecluse.Core.Mirror.State.Internal (projectKey)
import Ecluse.Core.Package (PackageName, infoVersions, mkPackageName, pkgArtifacts)
import Ecluse.Core.Registry.Cargo.Discovery (renderCargoDiscovery)
import Ecluse.Core.Registry.Cargo.Mirror (cargoStateFormat)
import Ecluse.Core.Registry.PyPI.Wire (simpleIndexMediaType)
import Ecluse.Core.Security (defaultLimits)
import Ecluse.Test.Mirror.Read (ReadFixture (..), makeReadFixtureFor, readLimits)
import Ecluse.Test.Mirror.RubyGems (RubyManagedRecords (..), makeRubyManagedRecords)
import Ecluse.Test.Mirror.State (cargoMirrorRecord, mirrorPackage)
import Ecluse.Test.Registry.Cargo.Fixtures (CargoRelease (releaseArchive), cargoIndexRecord, cargoShard, minimalCargoRelease)
import Ecluse.Test.Registry.Cargo.Reference (IndexLine (indexValue), referenceIndex)
import Ecluse.Test.Registry.PyPI.Metadata (projectPyPIIndex)
import Ecluse.Test.Registry.RubyGems.Reference (referenceInfo)
import Ecluse.Test.Wai (localhost, rebaseAuthority, selfBaseUrl)

data Mode = Native | ManagedWarm | ManagedReload
    deriving stock (Eq)

-- | Which of the two records the state stub serves when a listing is fetched.
data InForce = EarlierRecord | LaterRecord
    deriving stock (Eq)

{- | Two encoded records for one project and the private upstream's native listing of it. Replacing the earlier
record with the later one is the revision the reload row repeats.
-}
data ManagedFixture = ManagedFixture
    { mfEarlier :: ByteString
    , mfLater :: ByteString
    , mfPrivate :: ByteString
    }

-- | What one ecosystem contributes to the shared rows: its project, records, listing route and served-listing check.
data ManagedProtocol = ManagedProtocol
    { mpEcosystem :: Ecosystem
    , mpPackage :: PackageName
    , mpProject :: Text
    -- ^ The project as the baseline row's description names it.
    , mpRevision :: Text
    -- ^ What the later record adds, as the reload row's description names it.
    , mpFixture :: StateTarget -> IO ManagedFixture
    , mpListingPath :: Text
    -- ^ The proxy path of the project's listing, after the proxy's origin.
    , mpAccept :: [Header]
    , mpPrivate :: ManagedFixture -> Request -> Maybe Response
    -- ^ The private upstream's answer, 'Nothing' for a 404.
    , mpDiscovery :: Request -> Bool
    -- ^ A registry discovery request, which the per-listing request budget leaves out.
    , mpPublic :: Request -> Maybe Response
    -- ^ The public upstream's answer, 'Nothing' for a 404. No public listing names the project.
    , mpServed :: Mode -> InForce -> ByteString -> Either Text ()
    -- ^ Checks a served listing body, given the mode and which record is in force.
    }

-- | All rows use the same private payload, latency, concurrency, and pod limits.
managedMirrorScenarios :: ManagedProtocol -> [Scenario]
managedMirrorScenarios protocol = map (managedScenario protocol) [Native, ManagedWarm, ManagedReload]

managedScenario :: ManagedProtocol -> Mode -> Scenario
managedScenario protocol mode =
    (scenario name description (boot protocol mode))
        { scenarioPublicLegUnavailableReason = Just "This comparison includes private metadata and, for managed rows, a conditional state exchange. One public RTT does not isolate its service cost."
        }
  where
    (name, description) = case mode of
        Native -> ("mirror-native-baseline", "GET the private " <> mpProject protocol <> ", without durable mirror state.")
        ManagedWarm -> ("mirror-managed-warm", "GET the same native project with a primed durable record. Every request validates state over HTTP with 304 and restores source fields before rendering.")
        ManagedReload -> ("mirror-managed-revision", "GET the same project after its record adds " <> mpRevision protocol <> ". Every state GET returns that complete record under a fresh opaque revision, exercising replacement decode and rendering.")

boot :: ManagedProtocol -> Mode -> LoadKnobs -> (Target -> IO a) -> IO a
boot protocol mode knobs use = do
    fixture <- newIORef Nothing
    advanced <- newIORef False
    churn <- newIORef False
    counts <- newIORef Map.empty
    let latency = lkUpstreamLatencyMicros knobs
    testWithApplication (pure (stateApp protocol latency fixture advanced churn counts)) $ \statePort ->
        withProxyPortsConfigured
            (mpEcosystem protocol)
            knobs
            ( \privatePort _ -> do
                -- Records name the mirror target, which is the private stub, so they wait for its port.
                let target = stateTarget ("https://" <> privateStubHost <> ":" <> show privatePort)
                input <- mpFixture protocol target
                writeIORef fixture (Just (target, input))
                pure (\settings -> settings{psCacheTtlSeconds = longCacheTtl, psMirrorStatePort = statePort <$ guard (mode /= Native)})
            )
            (privateApp protocol latency fixture counts)
            (publicApp protocol latency counts)
            (\port -> [localhost port <> mpListingPath protocol])
            ( \proxy urls -> do
                url <- maybe (benchFail "managed mirror fixture has no proxy URL") pure (listToMaybe urls)
                preflight protocol mode counts advanced churn url
                measured mode counts (httpTarget use proxy urls)
            )

preflight :: ManagedProtocol -> Mode -> IORef (Map Text Int) -> IORef Bool -> IORef Bool -> Text -> IO ()
preflight protocol mode counts advanced churn url = do
    checked protocol mode counts url EarlierRecord
    when (mode /= Native) $ do
        writeIORef advanced True
        checked protocol mode counts url LaterRecord
        checked protocol mode counts url LaterRecord
        totals <- readIORef counts
        unless (Map.findWithDefault 0 "state304" totals == 1 && Map.findWithDefault 0 "state200" totals == 2) (benchFail "managed mirror preflight did not exercise cold, changed, and 304 responses")
    writeIORef churn (mode == ManagedReload)

measured :: Mode -> IORef (Map Text Int) -> IO a -> IO a
measured mode counts action = do
    before <- readIORef counts
    result <- action
    after <- readIORef counts
    let delta = Map.unionWith (-) after before
    TIO.hPutStrLn stderr ("managed-mirror-http-counts " <> decodeUtf8 (LBS.toStrict (encode (object ["managed" .= (mode /= Native), "replacement" .= (mode == ManagedReload), "requests" .= delta]))))
    when (mode /= Native && Map.findWithDefault 0 "state" delta == 0) (benchFail "managed mirror load made no HTTP state requests")
    when (Map.findWithDefault 0 "state" delta > Map.findWithDefault 0 "private" delta) (benchFail "managed mirror load made more state exchanges than private requests")
    pure result

privateApp :: ManagedProtocol -> Int -> IORef (Maybe (StateTarget, ManagedFixture)) -> IORef (Map Text Int) -> Application
privateApp protocol latency fixture counts request respond = do
    delayUpstream latency
    _ <- increment counts (if mpDiscovery protocol request then "discovery" else "private")
    (_, input) <- requireFixture fixture
    respond (fromMaybe (responseLBS status404 [] "") (mpPrivate protocol input request))

publicApp :: ManagedProtocol -> Int -> IORef (Map Text Int) -> Application
publicApp protocol latency counts request respond = do
    delayUpstream latency
    _ <- increment counts "public"
    respond (fromMaybe (responseLBS status404 [] "") (mpPublic protocol request))

stateApp :: ManagedProtocol -> Int -> IORef (Maybe (StateTarget, ManagedFixture)) -> IORef Bool -> IORef Bool -> IORef (Map Text Int) -> Application
stateApp protocol latency fixture advanced churn counts request respond = do
    delayUpstream latency
    sequenceNumber <- increment counts "state"
    (target, input) <- requireFixture fixture
    newer <- readIORef advanced
    changing <- readIORef churn
    let path = TE.encodeUtf8 ("/" <> mirrorStateBucket <> "/" <> projectKey target (mpPackage protocol) <> "/project.json")
        revision = TE.encodeUtf8 ("\"" <> (if changing then show sequenceNumber else if newer then "new" else "old") <> "\"")
        unchanged = lookup hIfNoneMatch (requestHeaders request) == Just revision
        body = if newer then mfLater input else mfEarlier input
    if rawPathInfo request /= path
        then respond (responseLBS status404 [] "")
        else
            if unchanged
                then increment counts "state304" >> respond (responseLBS status304 [(hETag, revision)] "")
                else increment counts "state200" >> respond (responseLBS status200 [(hETag, revision), (hContentType, "application/json")] (LBS.fromStrict body))

checked :: ManagedProtocol -> Mode -> IORef (Map Text Int) -> Text -> InForce -> IO ()
checked protocol mode counts url inForce = do
    before <- readIORef counts
    response <- fetchChecked status200 (mpAccept protocol) url
    after <- readIORef counts
    let delta name = Map.findWithDefault 0 name after - Map.findWithDefault 0 name before
    unless (delta "private" == 1 && delta "state" == if mode == Native then 0 else 1) $
        benchFail ("managed mirror preflight violated the one-state-exchange request budget: " <> show (Map.toList (Map.unionWith (-) after before)))
    either (benchFail . ("managed mirror preflight " <>)) pure (mpServed protocol mode inForce (LBS.toStrict (HTTP.responseBody response)))

requireFixture :: IORef (Maybe (StateTarget, ManagedFixture)) -> IO (StateTarget, ManagedFixture)
requireFixture fixture = readIORef fixture >>= maybe (benchFail "managed mirror fixture was requested before configuration") pure

increment :: IORef (Map Text Int) -> Text -> IO Int
increment counts name = atomicModifyIORef' counts $ \current ->
    let next = Map.findWithDefault 0 name current + 1
     in (Map.insert name next current, next)

{- | 1000 versions of three files, an added file on the first version and an unmanaged version. The earlier record
lacks the added file, so a managed read hides it until the later record lists it.
-}
pypiManaged :: ManagedProtocol
pypiManaged =
    ManagedProtocol
        { mpEcosystem = PyPI
        , mpPackage = mirrorPackage
        , mpProject = "1000-version, three-file project plus an added file and an unmanaged version"
        , mpRevision = "a file"
        , mpFixture = \target -> do
            input <- makeReadFixtureFor target 1000
            pure (ManagedFixture (fixtureOld input) (fixtureNew input) (fixturePrivate input))
        , mpListingPath = "/pypi/simple/demo"
        , mpAccept = [("Accept", simpleIndexMediaType)]
        , mpPrivate = \input request -> case filter (not . T.null) (pathInfo request) of
            ["simple", "demo"] -> Just (responseLBS status200 [(hContentType, simpleIndexMediaType)] (rebaseAuthority "https://private.test" (selfBaseUrl request) (LBS.fromStrict (mfPrivate input))))
            _ -> Nothing
        , mpDiscovery = const False
        , mpPublic = const Nothing
        , mpServed = \mode inForce body -> do
            (info, _) <- first show (projectPyPIIndex readLimits mirrorPackage body)
            let files = sum (map (length . pkgArtifacts) (Map.elems (infoVersions info)))
                expected = if mode == Native || inForce == LaterRecord then 3004 else 3003 :: Int
            unless (Map.size (infoVersions info) == 1001 && files == expected) (Left "lost a version or file")
        }

{- | 1000 versions, one index row each, plus an unmanaged version. The earlier record lacks the newest recorded
version, which the private index still lists. Record rows carry a marker the native rows lack, and a managed read
restores retained rows unchanged, so the served listing shows which rows came from the record.
-}
cargoManaged :: ManagedProtocol
cargoManaged =
    ManagedProtocol
        { mpEcosystem = Cargo
        , mpPackage = crate
        , mpProject = show cargoVersions <> "-version crate plus an unmanaged version"
        , mpRevision = "a version"
        , mpFixture = \target -> do
            let rows source = [cargoRowFrom source (cargoIndexRecord (minimalCargoRelease "demo" (show n <> ".0.0"))) | n <- [1 .. cargoVersions + 1]]
                recorded = zip [0 ..] (take cargoVersions (rows "record"))
                archive = releaseArchive (minimalCargoRelease "demo" "1.0.0")
                encoded record = either (benchFail . show) pure (encodeProjectRecord cargoStateFormat defaultLimits record)
            earlier <- encoded =<< cargoMirrorRecord target crate archive (take (cargoVersions - 1) recorded)
            later <- encoded =<< cargoMirrorRecord target crate archive recorded
            pure (ManagedFixture earlier later (foldMap (\row -> LBS.toStrict (encode row) <> "\n") (rows "native")))
        , mpListingPath = "/cargo/" <> cargoShard "demo"
        , mpAccept = []
        , mpPrivate = \input request -> case rawPathInfo request of
            "/config.json" -> Just (discovery request)
            path | path == TE.encodeUtf8 ("/" <> cargoShard "demo") -> Just (responseLBS status200 [] (LBS.fromStrict (mfPrivate input)))
            _ -> Nothing
        , mpDiscovery = (== "/config.json") . rawPathInfo
        , mpPublic = \request -> if rawPathInfo request == "/config.json" then Just (discovery request) else Nothing
        , mpServed = \mode inForce body -> do
            let rows = referenceIndex body
                fromRecord = length (filter ((== Right (Just "record")) . fmap cargoRowSource . indexValue) rows)
                expected = case (mode, inForce) of
                    (Native, _) -> 0
                    (_, EarlierRecord) -> cargoVersions - 1
                    (_, LaterRecord) -> cargoVersions
            unless (length rows == cargoVersions + 1) (Left ("served " <> show (length rows) <> " index rows, not " <> show (cargoVersions + 1)))
            unless (fromRecord == expected) (Left ("served " <> show fromRecord <> " rows from the record, not " <> show expected))
        }
  where
    crate = mkPackageName Cargo Nothing "demo"
    discovery request = responseLBS status200 [(hContentType, "application/json")] (LBS.fromStrict (renderCargoDiscovery (selfBaseUrl request <> "/crates/{crate}/{crate}-{version}.crate") Nothing False))

cargoVersions :: Int
cargoVersions = 1000

-- The fixture marker names where a row came from. The proxy serves a retained row unchanged.
cargoRowFrom :: Text -> Value -> Value
cargoRowFrom source = \case
    Object fields -> Object (KeyMap.insert "ecluse-fixture" (object ["retained" .= True, "nullable" .= Null, "source" .= source]) fields)
    other -> other

cargoRowSource :: KeyMap.KeyMap Value -> Maybe Text
cargoRowSource fields = case KeyMap.lookup "ecluse-fixture" fields of
    Just (Object marker) | Just (String source) <- KeyMap.lookup "source" marker -> Just source
    _ -> Nothing

{- | The generator's widest native gem: 256 versions, each published for four platforms. The newest version is
unmanaged. The earlier record lacks one platform file of the newest recorded version, so a managed read hides it
until the later record lists it, as PyPI's added file does.
-}
rubyGemsManaged :: ManagedProtocol
rubyGemsManaged =
    ManagedProtocol
        { mpEcosystem = RubyGems
        , mpPackage = gem
        , mpProject = show rubyVersions <> "-version gem published for four platforms, whose newest version is unmanaged"
        , mpRevision = "a platform file"
        , mpFixture = \target -> do
            createDirectoryIfMissing True "scratchpad"
            withTempDirectory "scratchpad" "rubygems-managed" $ \directory -> do
                ruby <- fromMaybe "ruby" <$> lookupEnv "ECLTEST_RUBY"
                (status, _, diagnostic) <- readProcessWithExitCode ruby ["test/fixtures/rubygems/generate.rb", "--output", directory, "--state-versions", show rubyVersions] ""
                unless (status == ExitSuccess) (benchFail ("RubyGems managed fixture generation failed: " <> toText diagnostic))
                records <- makeRubyManagedRecords directory gemName target
                unless (rubyManagedVersions records == rubyVersions && rubyManagedRows records == rubyVersions * 4) (benchFail "RubyGems managed fixture lost a version or platform")
                pure (ManagedFixture (rubyManagedEarlier records) (rubyManagedComplete records) (rubyManagedInfo records))
        , mpListingPath = "/rubygems/info/" <> gemName
        , mpAccept = []
        , mpPrivate = \input request -> case pathInfo request of
            ["info", name] | name == gemName -> Just (responseLBS status200 [] (LBS.fromStrict (mfPrivate input)))
            _ -> Nothing
        , mpDiscovery = const False
        , mpPublic = const Nothing
        , mpServed = \mode inForce body -> do
            rows <- referenceInfo body
            let expected = rubyVersions * 4 - if mode == Native || inForce == LaterRecord then 0 else 1
            unless (length rows == expected) (Left ("served " <> show (length rows) <> " info rows, not " <> show expected))
        }
  where
    gem = mkPackageName RubyGems Nothing gemName

gemName :: Text
gemName = "ecluse-fixture-platform"

rubyVersions :: Int
rubyVersions = 256
