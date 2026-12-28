-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.PilotSpec (spec) where

import Amazonka.S3 qualified as S3
import Data.ByteString.Lazy qualified as LBS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Database.SQLite.Simple (close, open, query_)
import Katip (KatipContextT, LogEnv)
import Network.HTTP.Types.Status (Status, status200, status404)
import System.Directory (doesFileExist, listDirectory)
import System.FilePath (takeDirectory, takeFileName, (</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import UnliftIO (withRunInIO)
import UnliftIO.Concurrent (threadDelay)
import UnliftIO.Exception (throwIO)

import Ecluse.Composition.Support (expectConfig)
import Ecluse.Config (Config)
import Ecluse.Core.Ecosystem (Ecosystem (Npm, PyPI))
import Ecluse.Core.Osv.Compile (PilotEpssRequired (perEcosystem))
import Ecluse.Core.Osv.Schema (EpssRequirement (EpssOptional))
import Ecluse.Core.Supervision (BackoffSchedule (BackoffSchedule, bsBaseMicros, bsCapMicros))
import Ecluse.Pilot (PilotCompileOptions (..), PilotUploadUnconfigured (..), UploadRequest (..), runPilotCompile, superviseExportCycles)
import Ecluse.Pilot.Plan (ExportTarget (ExportTarget, etEcosystem, etEpss))
import Ecluse.Runtime.Aws.Env.Internal (newAwsEnvWith)
import Ecluse.Runtime.Telemetry (telemetryDisabled)
import Ecluse.Runtime.Test.Aws (deliverRefreshFailure, holdsNoPlantedSecret, refreshFailures, refusedDiscovery)
import Ecluse.Test.Log (captureJsonLog, newTestLogEnv, runJsonLog, runQuietKatip)
import Ecluse.Test.OsvDb (denyIfEpssRules, epssFixtureFile, epssFreeRules, metaOf, scoresOf, withSourceStubs)
import Ecluse.Test.Poll (runUntil)
import Ecluse.Test.Stub (Captured (capPath), Stub, allCaptured, closedAuthority, requestSecrets)

spec :: Spec
spec = do
    describe "superviseExportCycles (one supervised cycle loop per ecosystem)" $ do
        it "keeps a faulting ecosystem's backoff off every other ecosystem's cadence" $ do
            -- The schedule is a five-second fixed retry, so a shared loop would hold the healthy
            -- ecosystem to one tick for each of those. Its own loop ticks throughout.
            faulted <- newIORef (0 :: Int)
            healthy <- newIORef (0 :: Int)
            let schedule = BackoffSchedule{bsBaseMicros = 5_000_000, bsCapMicros = 5_000_000}
                targetFor eco = ExportTarget{etEcosystem = eco, etEpss = EpssOptional}
                cycleFor target = case etEcosystem target of
                    Npm -> do
                        atomicModifyIORef' faulted (\n -> (n + 1, ()))
                        throwIO FeedDown
                    _ -> do
                        atomicModifyIORef' healthy (\n -> (n + 1, ()))
                        threadDelay 1_000
            runUntil 10_000_000 1_000 (runQuietKatip (superviseExportCycles schedule (targetFor Npm :| [targetFor PyPI]) cycleFor)) $
                liftA2 (\ticks faults -> ticks >= 5 && faults >= 1) (readIORef healthy) (readIORef faulted)
            -- The faulting pass spends its own cadence and nothing else's.
            readIORef faulted `shouldReturn` 1

        it "logs a cycle whose S3 env fails credential discovery at STS by its cause at the dialled host:port, never the request" $ do
            let schedule = BackoffSchedule{bsBaseMicros = 1_000, bsCapMicros = 8_000}
                targets = ExportTarget{etEcosystem = Npm, etEpss = EpssOptional} :| [ExportTarget{etEcosystem = PyPI, etEpss = EpssOptional}]
            logged <- runJsonLog (untilEveryRetry schedule targets (void (newAwsEnvWith refusedDiscovery Nothing Nothing S3.defaultService)))
            for_ ["npm", "pypi"] $ \eco ->
                logged `shouldSatisfy` T.isInfixOf ("pilot-export-" <> eco <> ": iteration faulted")
            logged `shouldSatisfy` T.isInfixOf ("AWS request failed at " <> closedAuthority <> ": ConnectionFailure")
            for_ requestSecrets $ \secret -> logged `shouldNotSatisfy` T.isInfixOf secret

        it "logs a credential refresh failure handed to a cycle's thread by its typed cause, never the request" $ do
            failures <- refreshFailures
            for_ failures $ \failure -> do
                let schedule = BackoffSchedule{bsBaseMicros = 1_000, bsCapMicros = 8_000}
                    targets = ExportTarget{etEcosystem = Npm, etEpss = EpssOptional} :| [ExportTarget{etEcosystem = PyPI, etEpss = EpssOptional}]
                logged <- runJsonLog (untilEveryRetry schedule targets (deliverRefreshFailure failure))
                for_ ["npm", "pypi"] $ \eco ->
                    logged `shouldSatisfy` T.isInfixOf ("pilot-export-" <> eco <> ": iteration faulted")
                logged `shouldSatisfy` T.isInfixOf "AWS request failed at "
                logged `shouldSatisfy` holdsNoPlantedSecret

    describe "runPilotCompile (one-shot compile mode)" $ do
        it "compiles the configured feeds into the requested directory and returns the artifact's path" $ do
            le <- newTestLogEnv
            withSystemTempDirectory "ecluse-pilot-compile" $ \outDir -> do
                dbFile <- withStubbedSources [] (status200, Nothing) $ \config _ ->
                    runPilotCompile le telemetryDisabled Nothing config (compileOptions outDir)
                takeDirectory dbFile `shouldBe` outDir
                exists <- doesFileExist dbFile
                exists `shouldBe` True
                conn <- open dbFile
                rows <- query_ conn "SELECT package_name, epss_score FROM package_vulnerability_ranges" :: IO [(Text, Maybe Double)]
                close conn
                -- The score the stubbed feed holds for the advisory's CVE alias, so the run
                -- read the configured feed rather than the shipped upstream.
                rows `shouldBe` [("hono", Just 0.75)]

        for_ [("with", Just denyIfEpssRules), ("without", Just epssFreeRules)] $ \(label, rule) ->
            it ("joins the feed's scores " <> label <> " an EPSS rule, fetching the feed once") $
                withSystemTempDirectory "ecluse-pilot-policy" $ \outDir ->
                    withPolicyCompile outDir rule (status200, Nothing) $ \compile epssStub -> do
                        dbFile <- newTestLogEnv >>= compile
                        scoresOf dbFile `shouldReturn` [Just 0.75]
                        Map.lookup "epss_status" <$> metaOf dbFile `shouldReturn` Just "available"
                        map capPath <$> allCaptured epssStub `shouldReturn` ["/epss.csv.gz"]

        for_ [("an EPSS deny", Just denyIfEpssRules), ("the shipped differential remediation", Nothing)] $ \(label, rule) ->
            it ("publishes nothing and fails when a mount with " <> label <> " meets a failed feed") $
                withSystemTempDirectory "ecluse-pilot-policy" $ \outDir -> do
                    dbFile <- withPolicyCompile outDir rule (status200, Nothing) $ \compile _ -> newTestLogEnv >>= compile
                    published <- readFileBS dbFile
                    withPolicyCompile outDir rule (status404, Just "") $ \failing epssStub -> do
                        (newTestLogEnv >>= failing) `shouldThrow` (\refusal -> perEcosystem refusal == "npm")
                        map capPath <$> allCaptured epssStub `shouldReturn` ["/epss.csv.gz"]
                    readFileBS dbFile `shouldReturn` published
                    listDirectory outDir `shouldReturn` [takeFileName dbFile]

        it "publishes OSV data with unavailable enrichment, and returns, when no rule of the mount reads EPSS" $
            withSystemTempDirectory "ecluse-pilot-policy" $ \outDir ->
                withPolicyCompile outDir (Just epssFreeRules) (status404, Just "") $ \compile epssStub -> do
                    (dbFile, logged) <- captureJsonLog compile
                    scoresOf dbFile `shouldReturn` [Nothing]
                    Map.lookup "epss_status" <$> metaOf dbFile `shouldReturn` Just "unavailable"
                    map capPath <$> allCaptured epssStub `shouldReturn` ["/epss.csv.gz"]
                    filter (T.isInfixOf "EPSS enrichment unavailable for npm") (lines logged)
                        `shouldSatisfy` \warned -> length warned == 1 && all (T.isInfixOf "\"sev\":\"Warning\"") warned
                    logged `shouldSatisfy` (not . T.isInfixOf "\"sev\":\"Error\"")

        it "requires the feed, and warns, for an ecosystem the configuration does not mount" $
            withSystemTempDirectory "ecluse-pilot-unmounted" $ \outDir ->
                withStubbedSources [] (status404, Just "") $ \config _ -> do
                    (_, logged) <- captureJsonLog $ \logEnv ->
                        runPilotCompile logEnv telemetryDisabled Nothing config (compileOptions outDir)
                            `shouldThrow` (\refusal -> perEcosystem refusal == "npm")
                    filter (T.isInfixOf "mounts no npm ecosystem") (lines logged)
                        `shouldSatisfy` \warned -> length warned == 1 && all (T.isInfixOf "\"sev\":\"Warning\"") warned
                    doesFileExist (outDir </> "npm-osv-schema5.db") `shouldReturn` False

        it "requires the feed for a mounted ecosystem with no advisory store, whose artifact may serve a policy that reads EPSS" $
            withSystemTempDirectory "ecluse-pilot-source-free" $ \outDir ->
                withStubbedSources [("ECLUSE_SERVER__PUBLIC_URL", "https://proxy.example.test"), ("ECLUSE_MOUNTS__NPM__ENABLED", "true"), ("ECLUSE_MOUNTS__NPM__RULES", epssFreeRules)] (status404, Just "") $ \config _ -> do
                    newTestLogEnv >>= \logEnv ->
                        runPilotCompile logEnv telemetryDisabled Nothing config (compileOptions outDir)
                            `shouldThrow` (\refusal -> perEcosystem refusal == "npm")
                    doesFileExist (outDir </> "npm-osv-schema5.db") `shouldReturn` False

        it "fails loudly when an upload is requested without a configured advisory store" $ do
            le <- newTestLogEnv
            withSystemTempDirectory "ecluse-pilot-compile" $ \outDir ->
                withStubbedSources [] (status200, Nothing) $ \config _ ->
                    runPilotCompile le telemetryDisabled Nothing config (compileOptions outDir){pcoUpload = Upload}
                        `shouldThrow` (== PilotUploadUnconfigured)

        it "refuses that upload before it compiles anything" $ do
            le <- newTestLogEnv
            withSystemTempDirectory "ecluse-pilot-compile" $ \dir ->
                withStubbedSources [] (status200, Nothing) $ \config epssStub -> do
                    -- A file stands where the output directory's parent would be, so the
                    -- compile's createDirectoryIfMissing fails if the run reaches it.
                    writeFileText (dir </> "blocker") ""
                    let outDir = dir </> "blocker" </> "out"
                    runPilotCompile le telemetryDisabled Nothing config (compileOptions outDir){pcoUpload = Upload}
                        `shouldThrow` (== PilotUploadUnconfigured)
                    allCaptured epssStub `shouldReturn` []

-- The upstream outage one ecosystem's cycle suffers while the other keeps compiling.
data FeedDown = FeedDown
    deriving stock (Show)

instance Exception FeedDown

-- Run a cycle that always throws until every target has begun a second, so the fault of its first is logged.
untilEveryRetry :: BackoffSchedule -> NonEmpty ExportTarget -> IO () -> KatipContextT IO ()
untilEveryRetry schedule targets failing = do
    begun <- newIORef []
    let cycleFor target = liftIO (atomicModifyIORef' begun (\ecos -> (etEcosystem target : ecos, ())) >> failing)
        retried ecos = all ((>= 2) . (\eco -> length (filter (== eco) ecos)) . etEcosystem) targets
    withRunInIO $ \run ->
        runUntil 10_000_000 1_000 (run (superviseExportCycles schedule targets cycleFor)) (retried <$> readIORef begun)

-- Hand the case a compile of npm into @outDir@, against an npm mount carrying these rules.
withPolicyCompile :: FilePath -> Maybe String -> (Status, Maybe LByteString) -> ((LogEnv -> IO FilePath) -> Stub -> IO a) -> IO a
withPolicyCompile outDir rule feed use =
    withStubbedSources policyEnv feed $ \config epssStub ->
        use (\logEnv -> runPilotCompile logEnv telemetryDisabled Nothing config (compileOptions outDir)) epssStub
  where
    policyEnv =
        [ ("ECLUSE_SERVER__PUBLIC_URL", "https://proxy.example.test")
        , ("ECLUSE_MOUNTS__NPM__ENABLED", "true")
        , -- The store the artifact's consumers sync from, which activates the shipped advisory rules.
          ("ECLUSE_ADVISORIES__URL", "s3://advisories.example.test")
        , -- A century, so the fixture's fixed advisory dates never raise the quiet-time ERROR.
          ("ECLUSE_ADVISORIES__QUIET_TIME__NPM", "3153600000")
        ]
            <> [("ECLUSE_MOUNTS__NPM__RULES", r) | Just r <- [rule]]

{- Hand the case the configuration @env@ loads with both feeds pointed at stubs: the sample OSV
archive, and the EPSS feed answering this status and body (the fixture feed when 'Nothing'). -}
withStubbedSources :: [(String, String)] -> (Status, Maybe LByteString) -> (Config -> Stub -> IO a) -> IO a
withStubbedSources env (feedStatus, feedBody) use = do
    zipData <- LBS.readFile "test/unit/fixtures/osv/sample.zip"
    epssData <- maybe (LBS.readFile epssFixtureFile) pure feedBody
    withSourceStubs zipData (feedStatus, epssData) $ \sources epssStub -> do
        config <- expectConfig (env <> sources) Nothing
        use config epssStub

compileOptions :: FilePath -> PilotCompileOptions
compileOptions outDir = PilotCompileOptions{pcoEcosystem = "npm", pcoOutDir = outDir, pcoUpload = NoUpload}
