-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Core.Server.Admission.MeterSpec (spec) where

import Control.Concurrent.STM (check)
import Data.List (lookup)
import Network.HTTP.Types (statusCode)
import Network.HTTP.Types.Header (hETag, hIfNoneMatch)
import Network.Wai (Request (rawPathInfo), defaultRequest, responseHeaders, responseStatus)
import Network.Wai.Handler.Warp (testWithApplication)
import Test.Hspec
import UnliftIO (Async, async, cancel, concurrently_, forConcurrently_, poll, wait, waitCatch, withAsync)
import UnliftIO.Exception (throwIO, try)

import Ecluse.Core.Deadline (Deadlines)
import Ecluse.Core.Registry.Metadata (VersionDoc (vdRaw), VersionRead (vrVersion))
import Ecluse.Core.Registry.Npm.Route.Internal (npmPackumentContract, npmPackumentReplies, npmTarballContract, npmTarballReplies)
import Ecluse.Core.Security.Egress (registryUrlText)
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Admission.Meter (MemoryMeter, MemoryTicket, MeterSettings (..), awaitingFlight, charge, chargePart, meterFigures, meterSnapshot, newChargePart, newChargeRegion, newMemoryMeter, servingFlight, steerMeter, stepDown, takeLargestCharge, withMemoryEntry)
import Ecluse.Core.Server.Admission.Types (BrakeLevel (Braking, Calm), FlightKey (FlightKey), MeterSnapshot (..), Shed (..))
import Ecluse.Core.Server.Cache (Source (Source))
import Ecluse.Core.Server.Cache.VersionWeight (weighVersion)
import Ecluse.Core.Server.Context (PackumentDeps (pdRules), ServeRuntime (srMemoryMeter, srMetadataCache, srMetrics), pdPublicBaseUrl)
import Ecluse.Core.Server.Pipeline (servePackument, serveTarball)
import Ecluse.Core.Server.Pipeline.Shared (hRetryAfter)
import Ecluse.Core.Server.Pipeline.Support
import Ecluse.Core.Telemetry.Metrics (CacheStore (FullStore))
import Ecluse.Core.Telemetry.Record (MetricsPort (..))
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Package (leftpadName, npmVersion, unsafeFilename)
import Ecluse.Test.Port (noopMetricsPort)
import Ecluse.Test.Server.Cache (cachedVersion)
import Ecluse.Test.Server.Handler (MissingFixtureResponse (MissingFixtureResponse), captureServe, testServeRuntime)
import Ecluse.Test.Server.Mount (withPrivateBaseUrl)
import Ecluse.Test.Wai (countingUpstream)

-- | The typed escape one case throws inside a metered request.
data RequestEscaped = RequestEscaped
    deriving stock (Eq, Show)

instance Exception RequestEscaped

-- | What the meter reported through its metrics port.
data Counted = Counted
    { cQueued :: Int
    , cShed :: Int
    , cPauses :: Int
    , cOverdraws :: Int
    }
    deriving stock (Eq, Show)

-- | A meter with a 10-byte step, a room of two and a long wait, and what it reports.
newMeter :: Deadlines -> Int -> IO (MemoryMeter, MetricsPort, IO Counted)
newMeter deadlines = newMeterWaiting deadlines 10_000_000

newMeterWaiting :: Deadlines -> Int -> Int -> IO (MemoryMeter, MetricsPort, IO Counted)
newMeterWaiting deadlines waitMicros budget = do
    meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = budget, msStepBytes = 10, msEntryRoom = 2, msEntryWaitMicros = waitMicros}
    counts <- newIORef (Counted 0 0 0 0)
    let bump f = atomicModifyIORef' counts (\c -> (f c, ()))
        port =
            noopMetricsPort
                { mpMemoryAdmissionQueued = bump (\c -> c{cQueued = cQueued c + 1})
                , mpMemoryAdmissionShed = bump (\c -> c{cShed = cShed c + 1})
                , mpMemoryAdmissionPause = bump (\c -> c{cPauses = cPauses c + 1})
                , mpMemoryAdmissionOverdraw = bump (\c -> c{cOverdraws = cOverdraws c + 1})
                }
    pure (meter, port, readIORef counts)

charged :: MemoryMeter -> IO Int
charged meter = snChargedBytes <$> meterSnapshot meter

-- Block until the meter's figures satisfy the condition.
awaitFigures :: MemoryMeter -> (MeterSnapshot -> Bool) -> IO ()
awaitFigures meter holds = atomically (meterFigures meter >>= check . holds)

spec :: Spec
spec = do
    memoryAdmissionSpec
    meterSpec

meterSpec :: Spec
meterSpec = around withSweeper $ describe "Ecluse.Core.Server.Admission.Meter" $ do
    it "does not remember an unpaid high-water request after cancellation" $ \_ -> do
        entered <- newEmptyMVar
        blocked <- newEmptyMVar
        firstPayment <- newIORef True
        paid <- newIORef (0 :: Int)
        chargeRegion <- newChargeRegion $ \cost -> do
            initial <- atomicModifyIORef' firstPayment (False,)
            if initial then putMVar entered () >> takeMVar blocked else modifyIORef' paid (+ cost)
        withAsync (chargeRegion 1024) $ \worker -> takeMVar entered >> cancel worker
        chargeRegion 1024
        readIORef paid `shouldReturn` 1024

    it "keeps repeated workspace peaks separate from simultaneously retained regions" $ \_ -> do
        paid <- newIORef (0 :: Int)
        workspace <- newChargeRegion (\cost -> modifyIORef' paid (+ cost))
        retained <- newChargeRegion (\cost -> modifyIORef' paid (+ cost))
        traverse_ workspace [32, 64, 16, 64]
        retained 8
        readIORef paid `shouldReturn` 72

    it "charges the entry step, pays small charges from it, and returns everything at the end" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 100
        inside <- withMemoryEntry port meter $ \ticket -> do
            charge ticket 4
            charge ticket 6
            charged meter
        inside `shouldBe` Right 10
        charged meter `shouldReturn` 0

    it "takes whole steps for charges past the headroom" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 100
        inside <- withMemoryEntry port meter $ \ticket -> do
            charge ticket 25
            charged meter
        inside `shouldBe` Right 30
        charged meter `shouldReturn` 0

    it "sheds a new request, as a value, when the entry step does not fit within the wait" $ \deadlines -> do
        (meter, port, counted) <- newMeterWaiting deadlines 0 10
        held <- withMemoryEntry port meter $ \_ -> withMemoryEntry port meter (\_ -> pure ())
        held `shouldBe` Right (Left WaitExpired)
        counted `shouldReturn` Counted{cQueued = 0, cShed = 1, cPauses = 0, cOverdraws = 0}

    it "frees a queued request's place when its wait expires, without running it" $ \deadlines -> do
        (meter, port, _) <- newMeterWaiting deadlines 20_000 10
        (release, holder) <- holdEntry port meter
        withMemoryEntry port meter (\_ -> throwIO RequestEscaped) `shouldReturn` (Left WaitExpired :: Either Shed ())
        snWaiting <$> meterSnapshot meter `shouldReturn` 0
        release
        wait holder `shouldReturn` Right ()
        withMemoryEntry port meter (\_ -> pure ()) `shouldReturn` Right ()

    it "frees a queued request's place when it is cancelled" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 10
        (release, holder) <- holdEntry port meter
        cancelled <- async (withMemoryEntry port meter (\_ -> pure ()))
        awaitFigures meter ((== 1) . snWaiting)
        cancel cancelled
        awaitFigures meter ((== 0) . snWaiting)
        release
        wait holder `shouldReturn` Right ()
        withMemoryEntry port meter (\_ -> pure ()) `shouldReturn` Right ()

    it "returns the charge when the request throws" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 100
        outcome <- try (withMemoryEntry port meter (\ticket -> charge ticket 40 >> throwIO RequestEscaped))
        outcome `shouldBe` (Left RequestEscaped :: Either RequestEscaped (Either Shed ()))
        charged meter `shouldReturn` 0

    it "lets the oldest paused request overdraw so a full meter still moves" $ \deadlines -> do
        (meter, port, counted) <- newMeter deadlines 20
        peak <- withMemoryEntry port meter $ \ticket -> charge ticket 60 >> charged meter
        peak `shouldBe` Right 60
        cOverdraws <$> counted `shouldReturn` 1
        charged meter `shouldReturn` 0

    it "lets one of three requests on a full meter overdraw, and pauses the other two" $ \deadlines -> do
        (meter, port, counted) <- newMeter deadlines 30
        done <- newTVarIO (0 :: Int)
        release <- newEmptyMVar
        chargers <- replicateM 3 . enteredCharger port meter $ \ticket -> do
            charge ticket 15
            atomically (modifyTVar' done (+ 1))
            readMVar release
        traverse_ snd chargers
        awaitFigures meter ((== 2) . snPaused)
        atomically (readTVar done >>= check . (== 1))
        counted >>= \c -> (cOverdraws c, cPauses c) `shouldBe` (1, 2)
        putMVar release ()
        traverse_ (\(running, _) -> wait running `shouldReturn` Right ()) chargers
        charged meter `shouldReturn` 0

    it "keeps a second request paused until the token holder's request ends, not its read" $ \deadlines -> do
        (meter, port, counted) <- newMeter deadlines 30
        (paused, go) <- enteredCharger port meter (`charge` 15)
        (finish, holder) <- startTokenHolder port meter
        go
        awaitFigures meter ((== 1) . snPaused)
        (isNothing <$> poll paused) `shouldReturn` True
        cPauses <$> counted `shouldReturn` 1
        finish
        wait holder `shouldReturn` Right ()
        wait paused `shouldReturn` Right ()
        charged meter `shouldReturn` 0

    it "moves shared work the token holder waits on after its own read ends early" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 30
        let flight = FlightKey FullStore "typescript"
        (served, goServed) <- enteredCharger port meter (\ticket -> charge (servingFlight flight ticket) 15)
        (unserved, goUnserved) <- enteredCharger port meter (\ticket -> charge (servingFlight (FlightKey FullStore "react") ticket) 15)
        holderWaits <- newEmptyMVar
        (finish, holder) <- startTokenHolderWith port meter $ \ticket -> awaitingFlight ticket flight (takeMVar holderWaits)
        goServed
        goUnserved
        wait served `shouldReturn` Right ()
        awaitFigures meter ((== 1) . snPaused)
        (isNothing <$> poll unserved) `shouldReturn` True
        putMVar holderWaits ()
        finish
        wait holder `shouldReturn` Right ()
        wait unserved `shouldReturn` Right ()
        charged meter `shouldReturn` 0

    it "lets a queued request in once the sampler grows the budget" $ \deadlines -> do
        (meter, port, counted) <- newMeter deadlines 10
        (release, holder) <- holdEntry port meter
        entrant <- async (withMemoryEntry port meter (\_ -> pure ()))
        awaitFigures meter ((== 1) . snWaiting)
        steerMeter meter 20 Calm
        wait entrant `shouldReturn` Right ()
        cQueued <$> counted `shouldReturn` 1
        release
        wait holder `shouldReturn` Right ()

    it "reports the steered budget and the brake level that moved it" $ \deadlines -> do
        (meter, _, _) <- newMeter deadlines 100
        meterSnapshot meter `shouldReturn` MeterSnapshot{snBudgetBytes = 100, snChargedBytes = 0, snWaiting = 0, snPaused = 0, snBrakeLevel = Calm}
        steerMeter meter 50 Braking
        meterSnapshot meter `shouldReturn` MeterSnapshot{snBudgetBytes = 50, snChargedBytes = 0, snWaiting = 0, snPaused = 0, snBrakeLevel = Braking}

    it "reports the largest total one request reached, once" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 100
        _ <- withMemoryEntry port meter (`charge` 35)
        _ <- withMemoryEntry port meter (`charge` 5)
        takeLargestCharge meter `shouldReturn` 40
        takeLargestCharge meter `shouldReturn` 0

    it "cancels a paused request without leaking its charge" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 30
        (paused, go) <- enteredCharger port meter (`charge` 15)
        (finish, holder) <- startTokenHolder port meter
        go
        awaitFigures meter ((== 1) . snPaused)
        cancel paused
        void (waitCatch paused)
        awaitFigures meter ((== 0) . snPaused)
        finish
        wait holder `shouldReturn` Right ()
        charged meter `shouldReturn` 0

    it "steps a part down to what it keeps, and gives each payment back once" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 100
        inside <- withMemoryEntry port meter $ \ticket -> do
            part <- newChargePart ticket
            chargePart part 25
            paid <- charged meter
            stepDown part 10
            kept <- charged meter
            stepDown part 10
            again <- charged meter
            stepDown part 0
            drained <- charged meter
            stepDown part 0
            (paid,kept,again,drained,) <$> charged meter
        inside `shouldBe` Right (30, 15, 15, 5, 5)
        charged meter `shouldReturn` 0

    it "gives back only the part's own payments" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 100
        inside <- withMemoryEntry port meter $ \ticket -> do
            own <- newChargePart ticket
            other <- newChargePart ticket
            unpaid <- newChargePart ticket
            chargePart own 20
            chargePart other 30
            stepDown unpaid 0
            stepDown own 0
            stepDown own 0
            charged meter
        inside `shouldBe` Right 30
        charged meter `shouldReturn` 0

    it "keeps the meter and its tickets in step while parts give back at once" $ \deadlines -> do
        meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = 1_000_000, msStepBytes = 1, msEntryRoom = 2, msEntryWaitMicros = 0}
        inside <- withMemoryEntry noopMetricsPort meter $ \ticket -> do
            parts <- replicateM 64 (newChargePart ticket)
            forConcurrently_ parts $ \part -> do
                chargePart part 100
                stepDown part 30
                stepDown part 30
            charged meter
        inside `shouldBe` Right (64 * 30)
        charged meter `shouldReturn` 0

    it "gives back nothing once the part's request has ended" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 100
        escaped <- newEmptyMVar
        _ <- withMemoryEntry port meter $ \ticket -> do
            part <- newChargePart ticket
            chargePart part 25
            putMVar escaped part
        (release, holder) <- holdEntry port meter
        part <- takeMVar escaped
        stepDown part 0
        charged meter `shouldReturn` 10
        release
        wait holder `shouldReturn` Right ()
        charged meter `shouldReturn` 0

    it "returns every charge when cancelled between two phases" $ \deadlines -> do
        (meter, port, _) <- newMeter deadlines 100
        stepped <- newEmptyMVar
        blocked <- newEmptyMVar
        worker <- async . withMemoryEntry port meter $ \ticket -> do
            fullRead <- newChargePart ticket
            chargePart fullRead 45
            stepDown fullRead 20
            output <- newChargePart ticket
            chargePart output 30
            putMVar stepped ()
            takeMVar blocked
        takeMVar stepped
        charged meter `shouldReturn` 55
        cancel worker
        charged meter `shouldReturn` 0
        putMVar blocked ()

    it "lets a paused request move once another gives back what its read no longer holds" $ \deadlines -> do
        (meter, port, counted) <- newMeter deadlines 30
        (paused, go) <- enteredCharger port meter (`charge` 15)
        overdrawn <- newEmptyMVar
        giveBack <- newEmptyMVar
        ends <- newEmptyMVar
        holder <- async . withMemoryEntry port meter $ \ticket -> do
            part <- newChargePart ticket
            chargePart part 25
            putMVar overdrawn ()
            takeMVar giveBack
            stepDown part 0
            takeMVar ends
        takeMVar overdrawn
        go
        awaitFigures meter ((== 1) . snPaused)
        putMVar giveBack ()
        wait paused `shouldReturn` Right ()
        (isNothing <$> poll holder) `shouldReturn` True
        cOverdraws <$> counted `shouldReturn` 1
        putMVar ends ()
        wait holder `shouldReturn` Right ()
        charged meter `shouldReturn` 0

-- A request that holds its entry step, filling a 10-byte meter, until the returned signal.
holdEntry :: MetricsPort -> MemoryMeter -> IO (IO (), Async (Either Shed ()))
holdEntry port meter = do
    release <- newEmptyMVar
    holder <- async . withMemoryEntry port meter $ \_ -> takeMVar release
    awaitFigures meter ((>= 10) . snChargedBytes)
    pure (putMVar release (), holder)

-- A request that has taken its entry step and runs its body only on the returned signal.
enteredCharger :: MetricsPort -> MemoryMeter -> (MemoryTicket -> IO ()) -> IO (Async (Either Shed ()), IO ())
enteredCharger port meter body = do
    entered <- newEmptyMVar
    go <- newEmptyMVar
    started <- async . withMemoryEntry port meter $ \ticket -> putMVar entered () >> takeMVar go >> body ticket
    takeMVar entered
    pure (started, putMVar go ())

-- A request that overdraws a 30-byte meter, taking the token, and ends on the returned signal.
startTokenHolder :: MetricsPort -> MemoryMeter -> IO (IO (), Async (Either Shed ()))
startTokenHolder port meter = startTokenHolderWith port meter (const pass)

-- As 'startTokenHolder', running @afterwards@ once it holds the token and its read has ended.
startTokenHolderWith :: MetricsPort -> MemoryMeter -> (MemoryTicket -> IO ()) -> IO (IO (), Async (Either Shed ()))
startTokenHolderWith port meter afterwards = do
    overdrawn <- newEmptyMVar
    ends <- newEmptyMVar
    holder <- async . withMemoryEntry port meter $ \ticket -> do
        charge ticket 45
        putMVar overdrawn ()
        concurrently_ (afterwards ticket) (takeMVar ends)
    takeMVar overdrawn
    pure (putMVar ends (), holder)

memoryAdmissionSpec :: Spec
memoryAdmissionSpec = describe "memory admission on live request paths" $ do
    for_ [("1.0.0", 200), ("9.0.0", 404)] $ \(version, expectedStatus) ->
        it ("serves pinned selected reuse, including absence, with no second lookup and fresh rules: " <> toString version) $ do
            lookupCalls <- newIORef (0 :: Int)
            let upstream req respond = do
                    when (rawPathInfo req == "/leftpad") (modifyIORef' lookupCalls (+ 1))
                    upstreamApp req respond
            testWithApplication (pure upstream) $ \port -> withSweeper $ \deadlines -> do
                rt <- testServeRuntime deadlines noopMetricsPort
                deps <- depsFor port
                let serve rules selected =
                        captureServe
                            npmTarballContract
                            rt
                            (mountWith deps{pdRules = rules})
                            (serveTarball npmTarballReplies leftpadName (npmVersion selected) (unsafeFilename ("leftpad-" <> selected <> ".tgz")) defaultRequest)
                warm <- serve (pdRules deps) version
                statusCode (responseStatus warm) `shouldBe` expectedStatus
                retained <- serve (pdRules deps) version
                statusCode (responseStatus retained) `shouldBe` expectedStatus
                when (expectedStatus == 200) $ do
                    denied <- serve [] version
                    statusCode (responseStatus denied) `shouldBe` 403
                readIORef lookupCalls `shouldReturn` 1

    it "reads both origins for assembled hits and conditional responses" $ do
        privateCalls <- newIORef (0 :: Int)
        publicCalls <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream privateCalls upstreamApp)) $ \privatePort ->
            testWithApplication (pure (countingUpstream publicCalls upstreamApp)) $ \publicPort -> withSweeper $ \deadlines -> do
                rt <- testServeRuntime deadlines noopMetricsPort
                base <- depsFor publicPort
                let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show privatePort))) base
                    serve request = captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName request)
                initial <- serve defaultRequest
                statusCode (responseStatus initial) `shouldBe` 200
                validator <- maybe (throwIO MissingFixtureResponse) pure (lookup hETag (responseHeaders initial))
                reused <- serve defaultRequest
                statusCode (responseStatus reused) `shouldBe` 200
                unchanged <- serve (requestWith [(hIfNoneMatch, validator)])
                statusCode (responseStatus unchanged) `shouldBe` 304
                readIORef privateCalls `shouldReturn` 3
                readIORef publicCalls `shouldReturn` 3

    it "sheds a listing at a full memory gate before either origin starts" $ do
        lookups <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream lookups upstreamApp)) $ \port -> withSweeper $ \deadlines -> do
            (rt, meter) <- fullDoorRuntime deadlines noopMetricsPort
            base <- depsFor port
            let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show port))) base
            held <- withMemoryEntry noopMetricsPort meter $ \_ ->
                captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
            response <- either (const (throwIO MissingFixtureResponse)) pure held
            statusCode (responseStatus response) `shouldBe` 503
            (snd <$> find ((== hRetryAfter) . fst) (responseHeaders response)) `shouldBe` Just "1"
            readIORef lookups `shouldReturn` 0

    it "sheds a public artifact decision at a full memory gate before any lookup" $ do
        lookups <- newIORef (0 :: Int)
        testWithApplication (pure (countingUpstream lookups upstreamApp)) $ \port -> withSweeper $ \deadlines -> do
            (rt, meter) <- fullDoorRuntime deadlines noopMetricsPort
            deps <- depsFor port
            held <- withMemoryEntry noopMetricsPort meter $ \_ ->
                captureServe
                    npmTarballContract
                    rt
                    (mountWith deps)
                    (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
            (statusCode . responseStatus <$> held) `shouldBe` Right 503
            readIORef lookups `shouldReturn` 0

    it "charges a public artifact decision for its retained selected facts before evaluation" $
        testWithApplication (pure upstreamApp) $ \port -> withSweeper $ \deadlines -> do
            overdraws <- newIORef (0 :: Int)
            atGate <- newIORef Nothing
            let port' = noopMetricsPort{mpMemoryAdmissionOverdraw = atomicModifyIORef' overdraws (\n -> (n + 1, ()))}
            (rt, meter) <- fullDoorRuntime deadlines port'
            deps <- depsFor port
            let metrics = port'{mpRuleEvalDuration = \_ _ -> meterSnapshot meter >>= writeIORef atGate . Just . snChargedBytes}
                runtime = rt{srMetrics = metrics}
            response <-
                captureServe
                    npmTarballContract
                    runtime
                    (mountWith deps)
                    (serveTarball npmTarballReplies leftpadName (npmVersion "1.0.0") (unsafeFilename "leftpad-1.0.0.tgz") defaultRequest)
            statusCode (responseStatus response) `shouldBe` 200
            selected <- cachedVersion noopMetricsPort (srMetadataCache runtime) (Source (registryUrlText (pdPublicBaseUrl deps))) leftpadName (npmVersion "1.0.0") >>= maybe (fail "public artifact metadata was not retained") pure
            let served = selected{vrVersion = fmap (\document -> document{vdRaw = Nothing}) (vrVersion selected)}
                required = weighVersion served
            required `shouldSatisfy` (> 1)
            readIORef atGate `shouldReturn` Just required
            readIORef overdraws `shouldReturn` 1
            snChargedBytes <$> meterSnapshot meter `shouldReturn` 0

    it "lets a listing larger than the whole budget finish by overdrawing, then returns its charge" $
        testWithApplication (pure upstreamApp) $ \port -> withSweeper $ \deadlines -> do
            overdraws <- newIORef (0 :: Int)
            let port' = noopMetricsPort{mpMemoryAdmissionOverdraw = atomicModifyIORef' overdraws (\n -> (n + 1, ()))}
            (rt, meter) <- fullDoorRuntime deadlines port'
            base <- depsFor port
            let deps = withPrivateBaseUrl (Just (loopbackRegistryUrl ("http://localhost:" <> show port))) base
            response <- captureServe npmPackumentContract rt (mountWith deps) (servePackument npmPackumentReplies leftpadName defaultRequest)
            statusCode (responseStatus response) `shouldBe` 200
            readIORef overdraws >>= (`shouldSatisfy` (> 0))
            snChargedBytes <$> meterSnapshot meter `shouldReturn` 0

-- The zero waiting room makes a held step refuse the next request at once.
fullDoorRuntime :: Deadlines -> MetricsPort -> IO (ServeRuntime, MemoryMeter)
fullDoorRuntime deadlines metricsPort = do
    rt <- testServeRuntime deadlines metricsPort
    meter <- newMemoryMeter deadlines MeterSettings{msBudgetBytes = 1, msStepBytes = 1, msEntryRoom = 0, msEntryWaitMicros = 0}
    pure (rt{srMemoryMeter = meter}, meter)
