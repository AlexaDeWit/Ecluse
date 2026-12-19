-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Native coordinates resolve only against admitted inventory, and record each refusal once.
module Ecluse.Core.Registry.RubyGems.Handlers.CoordinateSpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (lookup)
import Data.Text qualified as T
import Network.HTTP.Types (status200, status302, status400, status401, status403, status404, status410, status429, status500, status502, status503)
import Network.Wai.Test (SResponse (simpleBody, simpleHeaders, simpleStatus))
import Test.Hspec

import Ecluse.Core.Cve.Types (DbEtag (DbEtag))
import Ecluse.Core.Package (HashAlg (SHA512))
import Ecluse.Core.Package.Integrity (mkMinIntegrity, mkMinTrustedIntegrity)
import Ecluse.Core.Registry.RubyGems.FirstParty (projectFirstPartyEntry, rubyGemsFirstPartyName)
import Ecluse.Core.Registry.RubyGems.Handlers.Support
import Ecluse.Core.Server.Context (MountBinding (bindingPackumentDeps), PackumentDeps (pdAdvisoryEtag, pdFirstParty, pdMinIntegrity, pdMinTrustedIntegrity, pdRules), ServeRuntime (srMetadataCache, srMetrics))
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Test.Log (captureJsonLog, lineMessage)
import Ecluse.Test.Port (recordingDenials, recordingMetricsPort)
import Ecluse.Test.Registry.RubyGems.Fixtures (RubyRelease (releaseArchive, releaseCompact))
import Ecluse.Test.Server.Cache (newRetainingMetadataCache)
import Ecluse.Test.Server.Mount (withPrivateBaseUrl)
import Ecluse.Test.Support (expectRight)

spec :: Spec
spec = do
    describe "native private refusals" $ do
        for_ ["GET", "HEAD"] $ \method ->
            it ("answers a private archive 401 with a local 403 for " <> show method) $
                withNativeArchive status401 $ \runtime binding _ -> do
                    response <- capture runtime binding method "/gems/ecluse-fixture-root-1.0.0.gem" []
                    simpleStatus response `shouldBe` status403
                    lookup "WWW-Authenticate" (simpleHeaders response) `shouldBe` Nothing
        it "answers a private compact specification 401 with a local 403" $
            withCoordinateSources (PrivateCompactSource status401) $ \runtime binding hits _ -> do
                response <- capture runtime binding "GET" "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz" []
                simpleStatus response `shouldBe` status403
                lookup "WWW-Authenticate" (simpleHeaders response) `shouldBe` Nothing
                readIORef hits >>= (`shouldSatisfy` elem ["private", "quick", "Marshal.4.8", "acme-1-1.0.gemspec.rz"])
        for_ [(status302, status502), (status410, status502), (status429, status503), (status500, status503)] $ \(failed, expected) ->
            it ("answers a private compact specification " <> show failed <> " with " <> show expected) $
                withCoordinateSources (PrivateCompactSource failed) $ \runtime binding hits _ -> do
                    response <- capture runtime binding "GET" "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz" []
                    simpleStatus response `shouldBe` expected
                    readIORef hits >>= (`shouldSatisfy` elem ["private", "quick", "Marshal.4.8", "acme-1-1.0.gemspec.rz"])

    describe "coordinate serve decisions" $ do
        let sources =
                [ ("private", \use -> withNative (\runtime binding _ -> use runtime binding), "ecluse-fixture-root-1.0.0")
                , ("public", \use -> withCoordinateSources PublicCandidateSource (\runtime binding _ _ -> use runtime binding), "acme-1-1.0")
                ]
        for_ sources $ \(origin, withSource, stem) ->
            for_ ["GET", "HEAD"] $ \method ->
                for_ ["/gems/" <> stem <> ".gem", "/quick/Marshal.4.8/" <> stem <> ".gemspec.rz"] $ \path ->
                    it ("records one admit for a served " <> origin <> " coordinate for " <> show (method, path)) $
                        withSource $ \runtime binding -> do
                            (metrics, decisions) <- recordingMetricsPort
                            response <- capture runtime{srMetrics = metrics} binding method path []
                            simpleStatus response `shouldBe` status200
                            decisions `shouldReturn` [Metric.Admit]
        for_ [(status401, status403, Metric.Deny), (status503, status503, Metric.Unavailable)] $ \(archive, expected, decision) ->
            for_ ["GET", "HEAD"] $ \method ->
                it ("records only the artifact relay's decision for a gem archive it refuses for " <> show (archive, method)) $
                    withNativeArchive archive $ \runtime binding _ -> do
                        (metrics, decisions) <- recordingMetricsPort
                        response <- capture runtime{srMetrics = metrics} binding method "/gems/ecluse-fixture-root-1.0.0.gem" []
                        simpleStatus response `shouldBe` expected
                        decisions `shouldReturn` [decision]
        let unavailable = [(Nothing, Metric.ReasonUnavailable)]
        for_ [(status401, status403, Metric.Deny, []), (status302, status502, Metric.Unavailable, unavailable), (status200, status502, Metric.Unavailable, unavailable), (status404, status404, Metric.Unavailable, unavailable), (status503, status503, Metric.Unavailable, unavailable)] $ \(failed, expected, decision, counted) ->
            it ("records one decision and its denial for a private compact specification " <> show failed) $
                withCoordinateSources (PrivateCompactSource failed) $ \runtime binding _ _ -> do
                    (recording, decisions) <- recordingMetricsPort
                    (metrics, denials) <- recordingDenials recording
                    response <- capture runtime{srMetrics = metrics} binding "GET" "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz" []
                    simpleStatus response `shouldBe` expected
                    decisions `shouldReturn` [decision]
                    denials `shouldReturn` counted

    describe "examined per-gem source documents" $ do
        for_ [False, True] $ \warm ->
            for_ [False, True] $ \exact ->
                for_ ["GET", "HEAD"] $ \method ->
                    it ("bounds denied public documents beside private survivors for " <> show (warm, exact, method)) $ do
                        privateStatus <- newIORef status200
                        withCoordinateSourceHeader coordinateBudgetHeader (CachedDeniedCandidateSource privateStatus) $ \uncached original hits release -> do
                            let (denied, paddedPrivate) = coordinateListings coordinateBudgetHeader release
                                private = BS.drop (BS.length coordinateBudgetHeader) paddedPrivate
                                oneNameBytes = BS.length denied + BS.length private
                                cap = oneNameBytes - if exact then 0 else 1
                                binding = metadataByteCap cap original
                                deps = bindingPackumentDeps binding
                                public = binding{bindingPackumentDeps = withPrivateBaseUrl Nothing deps}
                            runtime <- if warm then warmPublicDocuments uncached public hits [("acme-1", status404)] else pure uncached
                            response <- capture runtime binding method "/info/acme-1" []
                            simpleStatus response `shouldBe` if exact then status200 else status502
                            when exact $
                                if method == "HEAD"
                                    then simpleBody response `shouldBe` ""
                                    else simpleBody response `shouldBe` fromStrict private
                            sort <$> readIORef hits `shouldReturn` if warm then [["private", "info", "acme-1"]] else [["private", "info", "acme-1"], ["public", "info", "acme-1"]]
        for_ [status401, status403] $ \refused ->
            for_ ["GET", "HEAD"] $ \method ->
                it ("rechecks private authority after warm info success for " <> show (refused, method)) $ do
                    privateStatus <- newIORef status200
                    withCoordinateSourceHeader coordinateBudgetHeader (CachedDeniedCandidateSource privateStatus) $ \uncached binding hits release -> do
                        let public = binding{bindingPackumentDeps = withPrivateBaseUrl Nothing (bindingPackumentDeps binding)}
                        runtime <- warmPublicDocuments uncached public hits [("acme-1", status404)]
                        allowed <- capture runtime binding "GET" "/info/acme-1" []
                        simpleStatus allowed `shouldBe` status200
                        simpleBody allowed `shouldBe` fromStrict (BS.drop (BS.length coordinateBudgetHeader) (snd (coordinateListings coordinateBudgetHeader release)))
                        sort <$> readIORef hits `shouldReturn` [["private", "info", "acme-1"]]
                        writeIORef hits []
                        writeIORef privateStatus refused
                        let cap = BS.length (fst (coordinateListings coordinateBudgetHeader release)) - 1
                        denied <- capture runtime (metadataByteCap cap binding) method "/info/acme-1" []
                        simpleStatus denied `shouldBe` status403
                        readIORef hits `shouldReturn` [["private", "info", "acme-1"]]
        for_ ["GET", "HEAD"] $ \method ->
            it ("does not use a cached public document for owned private absence for " <> show method) $ do
                privateStatus <- newIORef status200
                withCoordinateSourceHeader coordinateBudgetHeader (CachedDeniedCandidateSource privateStatus) $ \uncached original hits release -> do
                    let public = original{bindingPackumentDeps = withPrivateBaseUrl Nothing (bindingPackumentDeps original)}
                    runtime <- warmPublicDocuments uncached public hits [("acme", status404), ("acme-1", status404)]
                    owned <- expectRight (projectFirstPartyEntry "acme")
                    let deps = bindingPackumentDeps original
                        binding = original{bindingPackumentDeps = deps{pdFirstParty = rubyGemsFirstPartyName (owned :| [])}}
                    writeIORef privateStatus status404
                    let cap = BS.length (fst (coordinateListings coordinateBudgetHeader release)) - 1
                    response <- capture runtime (metadataByteCap cap binding) method "/info/acme" []
                    simpleStatus response `shouldBe` status404
                    readIORef hits `shouldReturn` [["private", "info", "acme"]]

    describe "first-party coordinate candidates" $ do
        for_ ["GET", "HEAD"] $ \method ->
            for_ ["/gems/acme-1-1.0.gem", "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz"] $ \path ->
                it ("continues after an absent owned candidate for " <> show method <> " " <> show path) $
                    withAmbiguousNative status404 $ \runtime binding hits release -> do
                        response <- capture runtime binding method path []
                        let body = if path == "/gems/acme-1-1.0.gem" then releaseArchive release else releaseCompact release
                        checkCoordinateResponse method path body response
                        observed <- readIORef hits
                        observed `shouldSatisfy` elem ["private", "info", "acme"]
                        observed `shouldSatisfy` elem ["public", "info", "acme-1"]
                        observed `shouldSatisfy` notElem ["public", "info", "acme"]
        for_ ["GET", "HEAD"] $ \method ->
            for_ ["/gems/acme-1.0.gem", "/quick/Marshal.4.8/acme-1.0.gemspec.rz"] $ \path -> do
                it ("keeps actual owned absence as a 404 for " <> show method <> " " <> show path) $
                    withAmbiguousNative status404 $ \runtime binding hits _ -> do
                        response <- capture runtime binding method path []
                        simpleStatus response `shouldBe` status404
                        readIORef hits `shouldReturn` [["private", "info", "acme"]]
                it ("records the first-party decision and denial once for an absent owned coordinate for " <> show method <> " " <> show path) $
                    withAmbiguousNative status404 $ \runtime binding _ _ -> do
                        (recording, decisions) <- recordingMetricsPort
                        (metrics, denials) <- recordingDenials recording
                        response <- capture runtime{srMetrics = metrics} binding method path []
                        simpleStatus response `shouldBe` status404
                        decisions `shouldReturn` [Metric.Deny]
                        denials `shouldReturn` [(Just "first-party", Metric.ReasonPolicy)]
        for_ [(status401, status403), (status403, status403), (status502, status503), (status503, status503)] $ \(upstream, expected) ->
            for_ ["GET", "HEAD"] $ \method ->
                for_ ["/gems/acme-1-1.0.gem", "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz"] $ \path ->
                    it ("preserves an owned candidate refusal " <> show upstream <> " for " <> show method <> " " <> show path) $
                        withAmbiguousNative upstream $ \runtime binding hits _ -> do
                            response <- capture runtime binding method path []
                            simpleStatus response `shouldBe` expected
                            readIORef hits `shouldReturn` [["private", "info", "acme"]]

    describe "policy-denied coordinate candidates" $ do
        for_ ["GET", "HEAD"] $ \method ->
            for_ ["/gems/acme-1-1.0.gem", "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz"] $ \path ->
                it ("admits the longer gem beside an unrelated denied candidate for " <> show method <> " " <> show path) $
                    withCoordinateSources PublicCandidateSource $ \runtime binding hits release -> do
                        response <- capture runtime binding method path []
                        let body = if path == "/gems/acme-1-1.0.gem" then releaseArchive release else releaseCompact release
                        checkCoordinateResponse method path body response
                        observed <- readIORef hits
                        observed `shouldSatisfy` elem ["public", "info", "acme"]
                        observed `shouldSatisfy` elem ["public", "info", "acme-1"]
                        observed `shouldSatisfy` all (\parts -> take 1 parts == ["public"])
                        observed `shouldSatisfy` notElem ["public", "gems", "acme-2.0.gem"]
                        observed `shouldSatisfy` notElem ["public", "quick", "Marshal.4.8", "acme-2.0.gemspec.rz"]
        for_ ["GET", "HEAD"] $ \method ->
            for_ ["/gems/acme-2.0.gem", "/quick/Marshal.4.8/acme-2.0.gemspec.rz"] $ \path ->
                for_ [False, True] $ \warm ->
                    it ("retains denial for the actual recent coordinate for " <> show (warm, method, path)) $
                        withCoordinateSources PublicCandidateSource $ \uncached original hits _ -> do
                            let binding = metadataByteCap 200 original
                            runtime <- if warm then warmCoordinateCache uncached binding hits else pure uncached
                            response <- capture runtime binding method path []
                            simpleStatus response `shouldBe` status403
                            readIORef hits `shouldReturn` [["public", "info", "acme"] | not warm]

    describe "partially denied coordinate inventory" $ do
        for_ ["GET", "HEAD"] $ \method -> do
            for_ ["/gems/acme-1-2.0.gem", "/quick/Marshal.4.8/acme-1-2.0.gemspec.rz"] $ \path ->
                it ("retains the denied coordinate beside an admitted sibling for " <> show (method, path)) $
                    withCoordinateSources PublicMixedCandidateSource $ \runtime binding hits _ -> do
                        response <- capture runtime binding method path []
                        simpleStatus response `shouldBe` status403
                        readIORef hits `shouldReturn` [["public", "info", "acme"], ["public", "info", "acme-1"]]
            for_ ["/gems/acme-1-1.0.gem", "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz"] $ \path ->
                it ("serves the admitted sibling beside a denied coordinate for " <> show (method, path)) $
                    withCoordinateSources PublicMixedCandidateSource $ \runtime binding hits release -> do
                        response <- capture runtime binding method path []
                        let body = if path == "/gems/acme-1-1.0.gem" then releaseArchive release else releaseCompact release
                        checkCoordinateResponse method path body response
                        observed <- readIORef hits
                        observed `shouldSatisfy` all (\parts -> take 1 parts == ["public"])
                        observed `shouldSatisfy` notElem ["public", "gems", "acme-1-2.0.gem"]
                        observed `shouldSatisfy` notElem ["public", "quick", "Marshal.4.8", "acme-1-2.0.gemspec.rz"]
            for_ ["/gems/acme-1-2.0-java.gem", "/quick/Marshal.4.8/acme-1-2.0-java.gemspec.rz", "/gems/acme-1-3.0.gem", "/quick/Marshal.4.8/acme-1-3.0.gemspec.rz"] $ \path -> do
                it ("keeps an absent native coordinate absent beside a denied version for " <> show (method, path)) $
                    withCoordinateSources PublicMixedCandidateSource $ \runtime binding hits _ -> do
                        response <- capture runtime binding method path []
                        simpleStatus response `shouldBe` status404
                        observed <- readIORef hits
                        observed `shouldSatisfy` all (\parts -> take 2 parts == ["public", "info"])
                it ("records one unavailable decision and its denial for a coordinate its admitted document lacks for " <> show (method, path)) $
                    withCoordinateSources PublicMixedCandidateSource $ \runtime binding _ _ -> do
                        (recording, decisions) <- recordingMetricsPort
                        (metrics, denials) <- recordingDenials recording
                        response <- capture runtime{srMetrics = metrics} binding method path []
                        simpleStatus response `shouldBe` status404
                        decisions `shouldReturn` [Metric.Unavailable]
                        denials `shouldReturn` [(Nothing, Metric.ReasonUnavailable)]

        let loggedCases =
                [("public", PublicMixedCandidateSource, "GET", "/quick/Marshal.4.8/acme-1-2.0.gemspec.rz", status403, 1, False), ("public", PublicMixedCandidateSource, "GET", "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz", status200, 0, False)]
                    <> [(label, sources, method, path, status403, 1, False) | (label, sources) <- [("private sibling", MixedPolicyCandidateSource), ("settled private absence", PublicDeniedPrivateCandidateSource status404)], method <- ["GET", "HEAD"], path <- ["/gems/acme-1-2.0.gem", "/quick/Marshal.4.8/acme-1-2.0.gemspec.rz"]]
                    <> [("absent raw coordinate", PublicDeniedPrivateCandidateSource status404, method, path, status404, 0, False) | method <- ["GET", "HEAD"], path <- ["/gems/acme-1-3.0.gem", "/quick/Marshal.4.8/acme-1-3.0.gemspec.rz", "/gems/acme-1-2.0-java.gem", "/quick/Marshal.4.8/acme-1-2.0-java.gemspec.rz"]]
                    <> [("checked zero-version inventory", CheckedEmptyCandidateSource, method, path, status404, 0, False) | method <- ["GET", "HEAD"], path <- ["/gems/acme-1-2.0.gem", "/quick/Marshal.4.8/acme-1-2.0.gemspec.rz"]]
                    <> [("matching transient inability", PublicDeniedPrivateCandidateSource status404, method, path, status503, 1, True) | method <- ["GET", "HEAD"], path <- ["/gems/acme-1-2.0.gem", "/quick/Marshal.4.8/acme-1-2.0.gemspec.rz"]]
        for_ loggedCases $ \(label, sources, method, path, expected, count, missingDatabase) ->
            it ("logs only the final matching rejected coordinate with its gate tag for " <> toString (label :: Text) <> " " <> show (method, path)) $
                withCoordinateSources sources $ \originalRuntime original hits _ -> do
                    tags <- newIORef (0 :: Int)
                    (metrics, denials) <- recordingDenials (srMetrics originalRuntime)
                    let deps = bindingPackumentDeps original
                        tag = atomicModifyIORef' tags (\previous -> let next = previous + 1 in (next, Just (DbEtag ("gate-" <> show next))))
                        binding = original{bindingPackumentDeps = deps{pdAdvisoryEtag = tag, pdRules = if missingDatabase then map (missingDatabaseForVersion "2.0") (pdRules deps) else pdRules deps}}
                        runtime = originalRuntime{srMetrics = metrics}
                    (response, logged) <- captureJsonLog (\logEnv -> captureWithLog logEnv runtime binding method path [])
                    simpleStatus response `shouldBe` expected
                    let rejected = filter ((== Just "denied") . lineMessage) (T.lines logged)
                    length rejected `shouldBe` count
                    readIORef tags `shouldReturn` 2
                    -- An absent coordinate records the denial an absent Cargo or PyPI artifact records.
                    denials `shouldReturn` (replicate count (if missingDatabase then (Nothing, Metric.ReasonUnavailable) else (Just "BlockedByDefault", Metric.ReasonPolicy)) <> [(Nothing, Metric.ReasonUnavailable) | expected == status404])
                    for_ rejected $ \line -> do
                        line `shouldSatisfy` T.isInfixOf "\"package\":\"acme-1\""
                        line `shouldSatisfy` T.isInfixOf "\"version\":\"2.0\""
                        line `shouldSatisfy` T.isInfixOf "\"active_advisory_db_etag\":\"gate-2\""
                    observed <- readIORef hits
                    case sources of
                        MixedPolicyCandidateSource -> sort observed `shouldBe` coordinatePrivateMetadataReads
                        PublicDeniedPrivateCandidateSource _ -> sort observed `shouldBe` coordinatePrivateMetadataReads
                        CheckedEmptyCandidateSource -> sort observed `shouldBe` coordinatePrivateMetadataReads
                        _ -> observed `shouldSatisfy` notElem ["public", "gems", "acme-1-2.0.gem"]
        for_ ["GET", "HEAD"] $ \method ->
            for_ ["/gems/acme-1-2.0.gem", "/quick/Marshal.4.8/acme-1-2.0.gemspec.rz"] $ \path ->
                it ("preserves a transient missing-database inability beside an admitted sibling for " <> show (method, path)) $
                    withCoordinateSources PublicMixedCandidateSource $ \runtime original hits _ -> do
                        let deps = bindingPackumentDeps original
                            binding = original{bindingPackumentDeps = deps{pdRules = map (missingDatabaseForVersion "2.0") (pdRules deps)}}
                        response <- capture runtime binding method path []
                        simpleStatus response `shouldBe` status503
                        when (method == "GET") (simpleBody response `shouldSatisfy` BS.isInfixOf "no advisory database loaded" . LBS.toStrict)
                        readIORef hits `shouldReturn` [["public", "info", "acme"], ["public", "info", "acme-1"]]

    describe "checked no-survivor native admission" $ do
        let unconfigured binding = binding{bindingPackumentDeps = withPrivateBaseUrl Nothing (bindingPackumentDeps binding)}
        for_ [("after settled private absence", id, [["private", "info", "acme-1"], ["public", "info", "acme-1"]]), ("with no private origin", unconfigured, [["public", "info", "acme-1"]])] $ \(label, configure, expectedReads) ->
            it ("answers 404 naming the denial for a listing the gate denies in full " <> label) $
                withCoordinateSources (PublicDeniedPrivateCandidateSource status404) $ \original binding hits _ -> do
                    (recording, decisions) <- recordingMetricsPort
                    (metrics, denials) <- recordingDenials recording
                    let runtime = original{srMetrics = metrics}
                    response <- capture runtime (configure binding) "GET" "/info/acme-1" []
                    headed <- capture runtime (configure binding) "HEAD" "/info/acme-1" []
                    map simpleStatus [response, headed] `shouldBe` [status404, status404]
                    LBS.toStrict (simpleBody response) `shouldSatisfy` BS.isInfixOf "was denied (no rule allowed it)"
                    decisions `shouldReturn` [Metric.Deny, Metric.Deny]
                    denials `shouldReturn` replicate 2 (Just "BlockedByDefault", Metric.ReasonPolicy)
                    sort . ordNub <$> readIORef hits `shouldReturn` expectedReads
        for_ ["GET", "HEAD"] $ \method ->
            for_ ["/gems/acme-1-2.0.gem", "/quick/Marshal.4.8/acme-1-2.0.gemspec.rz"] $ \path -> do
                it ("answers 502 when the only public row is malformed beside a private 404 for " <> show (method, path)) $
                    withCoordinateSources InvalidInventoryCandidateSource $ \runtime binding hits _ -> do
                        response <- capture runtime binding method path []
                        simpleStatus response `shouldBe` status502
                        sort <$> readIORef hits `shouldReturn` coordinatePrivateMetadataReads
                it ("logs the dropped public rows on their read and the refusal on each request when the only public row is malformed beside a private 404 for " <> show (method, path)) $
                    withCoordinateSources InvalidInventoryCandidateSource $ \original binding _ _ -> do
                        cache <- newRetainingMetadataCache
                        let runtime = original{srMetadataCache = cache}
                        (responses, logged) <- captureJsonLog (\logEnv -> replicateM 2 (captureWithLog logEnv runtime binding method path []))
                        map simpleStatus responses `shouldBe` [status502, status502]
                        let messagesWhere matches = mapMaybe lineMessage (filter matches (T.lines logged))
                        messagesWhere (T.isInfixOf "droppedByKind") `shouldBe` ["dropped 2 malformed entries from an upstream packument (none of its versions remain)"]
                        messagesWhere (T.isInfixOf "refused the request") `shouldBe` replicate 2 "refused the request: the public upstream's packument kept no version after dropping 2 malformed entries"
                for_ [(status401, status403), (status403, status403), (status502, status503), (status503, status503)] $ \(upstream, expected) ->
                    it ("preserves the actual private refusal beside an all-denied public source for " <> show (upstream, method, path)) $
                        withCoordinateSources (PublicDeniedPrivateCandidateSource upstream) $ \runtime binding hits _ -> do
                            response <- capture runtime binding method path []
                            simpleStatus response `shouldBe` expected
                            sort <$> readIORef hits `shouldReturn` coordinatePrivateMetadataReads
                it ("keeps owned private absence without public fallback for " <> show (method, path)) $
                    withCoordinateSources (PublicDeniedPrivateCandidateSource status404) $ \runtime original hits _ -> do
                        owned <- expectRight (projectFirstPartyEntry "acme-1")
                        let deps = bindingPackumentDeps original
                            binding = original{bindingPackumentDeps = deps{pdFirstParty = rubyGemsFirstPartyName (owned :| [])}}
                        response <- capture runtime binding method path []
                        simpleStatus response `shouldBe` status404
                        sort <$> readIORef hits `shouldReturn` [["private", "info", "acme"], ["private", "info", "acme-1"], ["public", "info", "acme"]]

    describe "partial coordinate integrity exclusions" $ do
        for_ [False, True] $ \trusted ->
            for_ ["GET", "HEAD"] $ \method ->
                for_ ["/gems/acme-1-2.0.gem", "/quick/Marshal.4.8/acme-1-2.0.gemspec.rz"] $ \path ->
                    it ("retains an excluded checked file beside a surviving contribution for " <> show (trusted, method, path)) $
                        withCoordinateSources (if trusted then MixedTrustedIntegrityCandidateSource else MixedPublicIntegrityCandidateSource) $ \runtime original hits _ -> do
                            publicFloor <- expectRight (mkMinIntegrity SHA512)
                            trustedFloor <- expectRight (mkMinTrustedIntegrity SHA512)
                            let deps = bindingPackumentDeps original
                                selected = if trusted then deps{pdMinTrustedIntegrity = trustedFloor} else deps{pdMinIntegrity = publicFloor}
                                binding = original{bindingPackumentDeps = selected}
                            response <- capture runtime binding method path []
                            simpleStatus response `shouldBe` status403
                            observed <- readIORef hits
                            sort observed `shouldBe` coordinatePrivateMetadataReads

    describe "coordinate source document limits" $ do
        for_ ["GET", "HEAD"] $ \method ->
            for_ ["/gems/acme-1-1.0.gem", "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz"] $ \path -> do
                it ("counts warm denied source bytes for " <> show method <> " " <> show path) $
                    withCoordinateSources PublicCandidateSource $ \uncached original hits release -> do
                        let binding = metadataByteCap 200 original
                            (recent, admitted) = coordinateListings "" release
                        map BS.length [recent, admitted] `shouldSatisfy` all (<= 200)
                        BS.length recent + BS.length admitted `shouldSatisfy` (> 200)
                        runtime <- warmCoordinateCache uncached binding hits
                        response <- capture runtime binding method path []
                        simpleStatus response `shouldBe` status400
                        readIORef hits `shouldReturn` []
                for_ [False, True] $ \warm -> do
                    it ("refuses one byte below the source total for " <> show (warm, method, path)) $
                        withCoordinateSourceHeader coordinateBudgetHeader PublicCandidateSource $ \uncached original hits release -> do
                            let (recent, admitted) = coordinateListings coordinateBudgetHeader release
                                cap = BS.length recent + BS.length admitted - 1
                                binding = metadataByteCap cap original
                            map BS.length [recent, admitted] `shouldSatisfy` all (<= cap)
                            runtime <- if warm then warmCoordinateCache uncached binding hits else pure uncached
                            response <- capture runtime binding method path []
                            simpleStatus response `shouldBe` if warm then status400 else status502
                            observed <- readIORef hits
                            if warm
                                then observed `shouldBe` []
                                else sort observed `shouldBe` [["public", "info", "acme"], ["public", "info", "acme-1"]]
                    it ("accepts the exact input total for " <> show (warm, method, path)) $
                        withCoordinateSourceHeader coordinateBudgetHeader PublicCandidateSource $ \uncached original hits release -> do
                            let (recent, admitted) = coordinateListings coordinateBudgetHeader release
                                compact = path == "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz"
                                body = if compact then releaseCompact release else releaseArchive release
                                sourceTotal = BS.length recent + BS.length admitted
                                cap = sourceTotal + if compact && not warm then BS.length body else 0
                                binding = metadataByteCap cap original
                            runtime <- if warm then warmCoordinateCache uncached binding hits else pure uncached
                            response <- capture runtime binding method path []
                            checkCoordinateResponse method path body response
                            observed <- readIORef hits
                            let listings = filter (\parts -> take 2 parts == ["public", "info"]) observed
                            let selectedRead = [["public", "info", "acme-1"] | not compact]
                                candidateReads = if warm then [] else [["public", "info", "acme"], ["public", "info", "acme-1"]]
                            sort listings `shouldBe` sort (candidateReads <> selectedRead)

        for_ ["GET", "HEAD"] $ \method ->
            it ("refuses the final cold compact bytes one byte below the wire total for " <> show method) $
                withCoordinateSourceHeader coordinateBudgetHeader PublicCandidateSource $ \runtime original hits release -> do
                    let (recent, admitted) = coordinateListings coordinateBudgetHeader release
                        sourceTotal = BS.length recent + BS.length admitted
                        cap = sourceTotal + BS.length (releaseCompact release) - 1
                        binding = metadataByteCap cap original
                    sourceTotal `shouldSatisfy` (<= cap)
                    response <- capture runtime binding method "/quick/Marshal.4.8/acme-1-1.0.gemspec.rz" []
                    simpleStatus response `shouldBe` status502
                    readIORef hits
                        `shouldReturn` [ ["public", "info", "acme"]
                                       , ["public", "info", "acme-1"]
                                       , ["public", "quick", "Marshal.4.8", "acme-1-1.0.gemspec.rz"]
                                       ]
