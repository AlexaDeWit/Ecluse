-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Compact Index directories keep their authority, fault and observability contracts.
module Ecluse.Core.Registry.RubyGems.Handlers.CompactIndexSpec (spec) where

import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (lookup)
import Data.Text qualified as T
import Network.HTTP.Types (Status, status200, status206, status304, status400, status401, status403, status404, status405, status410, status429, status500, status502, status503)
import Network.Wai.Test (SResponse (simpleBody, simpleHeaders, simpleStatus))
import Test.Hspec

import Ecluse.Core.Registry.RubyGems.Directory (GemDirectory (GemDirectory), directoryWeight)
import Ecluse.Core.Registry.RubyGems.FirstParty (projectFirstPartyEntry, rubyGemsFirstPartyName)
import Ecluse.Core.Registry.RubyGems.Handlers.Support
import Ecluse.Core.Security (authorityLabel)
import Ecluse.Core.Security.Egress (registryUrlText)
import Ecluse.Core.Server.Context (MountBinding (bindingPackumentDeps), PackumentDeps (pdFirstParty), ServeRuntime (srMetrics), pdPublicBaseUrl)
import Ecluse.Core.Telemetry.Metrics qualified as Metric
import Ecluse.Core.Telemetry.Record (MetricsPort (mpDirectoryCacheRequest))
import Ecluse.Test.Log (captureJsonLog)
import Ecluse.Test.Port (recordingDenials, recordingMetricsPort)
import Ecluse.Test.Server.Mount (withPrivateBaseUrl)
import Ecluse.Test.Support (expectRight)

spec :: Spec
spec = do
    describe "current Compact Index authority" $ do
        it "authorises private reads before304 while reusing the public snapshot" $
            withDirectorySources $ \runtime binding hits privateStatus -> do
                let auth = [("Authorization", "Basic YWxpY2U6c2VjcmV0")]
                firstReply <- capture runtime binding "GET" "/versions" auth
                simpleStatus firstReply `shouldBe` status200
                validator <- maybe (expectationFailure "missing directory ETag" >> fail "missing directory ETag") pure (lookup "ETag" (simpleHeaders firstReply))
                unchanged <- capture runtime binding "GET" "/versions" (("If-None-Match", validator) : auth)
                simpleStatus unchanged `shouldBe` status304
                events <- readIORef hits
                map fst events `shouldBe` [["private", "versions"], ["public", "versions"], ["private", "versions"]]
                map (lookup "Authorization" . snd) events `shouldBe` [Just "Basic YWxpY2U6c2VjcmV0", Nothing, Just "Basic YWxpY2U6c2VjcmV0"]
                writeIORef privateStatus status403
                refused <- capture runtime binding "GET" "/versions" (("If-None-Match", validator) : auth)
                simpleStatus refused `shouldBe` status403
                finalEvents <- readIORef hits
                map fst finalEvents `shouldBe` [["private", "versions"], ["public", "versions"], ["private", "versions"], ["private", "versions"]]
        it "honours matching validators before replacing modified Range responses" $
            withDirectorySources $ \runtime binding _ _ -> do
                original <- capture runtime binding "GET" "/versions" []
                validator <- maybe (expectationFailure "missing directory ETag" >> fail "missing directory ETag") pure (lookup "ETag" (simpleHeaders original))
                unchanged <- capture runtime binding "GET" "/versions" [("Range", "bytes=10-"), ("If-None-Match", validator)]
                simpleStatus unchanged `shouldBe` status304
                simpleBody unchanged `shouldBe` ""
                replacement <- capture runtime binding "GET" "/versions" [("Range", "bytes=10-"), ("If-None-Match", "\"old-directory\"")]
                simpleStatus replacement `shouldBe` status200
                simpleBody replacement `shouldBe` simpleBody original
                lookup "Content-Range" (simpleHeaders replacement) `shouldBe` Nothing
                lookup "Repr-Digest" (simpleHeaders replacement) `shouldBe` Just "sha-256=\"xaNf1tjTCVlsE8k7j2wsswDnodbM0L3OP3+Q1vuN02c=\""
        it "gives back its directory read charges before it writes the merged body" $
            withDirectorySources $ \runtime binding _ _ -> do
                (held, response) <- chargedAtResponse runtime binding "/versions"
                simpleStatus response `shouldBe` status200
                -- The merge charge over the packed public and private views, which share no name.
                held `shouldBe` 2 * (directoryWeight (GemDirectory "public-gem 1.0 \n") + BS.length "private-gem 1.0 \n") + 4096
        it "refuses a merged directory one byte over the metadata bound" $
            withDirectorySources $ \runtime binding _ _ -> do
                -- The header and the packed public and private rows take 37 bytes.
                simpleStatus <$> capture runtime (metadataByteCap 37 binding) "GET" "/versions" [] `shouldReturn` status200
                simpleStatus <$> capture runtime (metadataByteCap 36 binding) "GET" "/versions" [] `shouldReturn` status502
        it "refuses colliding directories over the metadata bound before they merge" $
            withDirectoryBodies "---\na 1.0 \n" "---\na 2.0 \n" $ \runtime binding _ _ -> do
                -- The header and packed rows take 18 bytes before the merge and 15 after it, so only the pre-merge check refuses 17.
                simpleStatus <$> capture runtime (metadataByteCap 18 binding) "GET" "/versions" [] `shouldReturn` status200
                simpleStatus <$> capture runtime (metadataByteCap 17 binding) "GET" "/versions" [] `shouldReturn` status502
        it "serves discovery whatever the per-package count limits" $
            withDirectoryBodies "---\na 1.0 \nb 1.0 \n" "---\nprivate-gem 1.0 \n" $ \runtime binding _ _ -> do
                response <- capture runtime (countLimits 1 binding) "GET" "/versions" []
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` "---\na 1.0 \nb 1.0 \nprivate-gem 1.0 \n"
        it "shares one public directory snapshot across per-package count limits" $
            withDirectorySources $ \runtime binding hits _ -> do
                simpleStatus <$> capture runtime binding "GET" "/versions" [] `shouldReturn` status200
                simpleStatus <$> capture runtime (countLimits 2 binding) "GET" "/versions" [] `shouldReturn` status200
                filter (== ["public", "versions"]) . map fst <$> readIORef hits `shouldReturn` [["public", "versions"]]
        it "keeps a native400 directory limit failure at the capability boundary" $
            withDirectorySources $ \runtime binding hits privateStatus -> do
                writeIORef privateStatus status400
                response <- capture runtime binding "GET" "/versions" []
                simpleStatus response `shouldBe` status502
                LBS.toStrict (simpleBody response) `shouldSatisfy` BS.isInfixOf "5,000"
                map fst <$> readIORef hits `shouldReturn` [["private", "versions"]]
        for_ [status401, status403] $ \refused ->
            it ("answers a private directory refusal " <> show refused <> " with a local 403 before any public read") $
                withDirectorySources $ \runtime binding hits privateStatus -> do
                    writeIORef privateStatus refused
                    response <- capture runtime binding "GET" "/versions" []
                    simpleStatus response `shouldBe` status403
                    lookup "WWW-Authenticate" (simpleHeaders response) `shouldBe` Nothing
                    map fst <$> readIORef hits `shouldReturn` [["private", "versions"]]
        for_ [(status429, status503, Just "30"), (status500, status503, Just "30"), (status503, status503, Just "30"), (status405, status502, Nothing), (status410, status502, Nothing)] $ \(failed, expected, retry) ->
            it ("refuses discovery with " <> show expected <> " after private directory " <> show failed <> ", keeping its Retry-After only on a 503, without reading the public directory") $
                withDirectorySources $ \runtime binding hits privateStatus -> do
                    writeIORef privateStatus failed
                    response <- capture runtime binding "GET" "/versions" []
                    simpleStatus response `shouldBe` expected
                    lookup "Retry-After" (simpleHeaders response) `shouldBe` retry
                    map fst <$> readIORef hits `shouldReturn` [["private", "versions"]]
        it "fails private discovery on a malformed private row before any public read" $
            withDirectoryBodies "---\npublic-gem 1.0 \n" "---\nprivate-gem 1.0 \nbroken\n" $ \runtime binding hits _ -> do
                simpleStatus <$> capture runtime binding "GET" "/versions" [] `shouldReturn` status502
                map fst <$> readIORef hits `shouldReturn` [["private", "versions"]]
        for_ [status206, status304] $ \originStatus ->
            it ("rejects an unsolicited directory response with " <> show originStatus) $
                withDirectorySources $ \runtime binding _ privateStatus -> do
                    writeIORef privateStatus originStatus
                    response <- capture runtime binding "GET" "/versions" []
                    simpleStatus response `shouldBe` status502
        it "serves exact admitted info rows without acquiring a directory" $
            withNative $ \runtime binding hits -> do
                original <- BS.readFile "test/fixtures/rubygems/info/ecluse-fixture-root"
                response <- capture runtime binding "GET" "/info/ecluse-fixture-root" []
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` fromStrict original
                map fst <$> readIORef hits `shouldReturn` [["info", "ecluse-fixture-root"]]

    describe "public directory faults" $ do
        for_ [status500, status503] $ \outage ->
            it ("serves caller-authorised private discovery during a public outage " <> show outage) $
                withDirectoryFaults "---\npublic-gem 1.0 \n" "---\nprivate-gem 1.0 \n" $ \runtime binding _ _ publicStatus -> do
                    writeIORef publicStatus outage
                    response <- capture runtime binding "GET" "/versions" []
                    simpleStatus response `shouldBe` status200
                    simpleBody response `shouldBe` "---\nprivate-gem 1.0 \n"
        it "degrades an undecodable public directory to private discovery" $
            withDirectoryBodies "public-gem 1.0 \n" "---\nprivate-gem 1.0 \n" $ \runtime binding _ _ -> do
                response <- capture runtime binding "GET" "/versions" []
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` "---\nprivate-gem 1.0 \n"
        it "answers 503 rather than an empty 200 when the public directory fails and the private directory has no rows" $
            withDirectoryFaults "---\npublic-gem 1.0 \n" "---\n" $ \runtime binding _ _ publicStatus -> do
                writeIORef publicStatus status503
                simpleStatus <$> capture runtime binding "GET" "/versions" [] `shouldReturn` status503
        it "answers 502 and retains nothing when no public row is well formed and the private directory has no rows" $
            withDirectoryBodies "---\nbroken\n" "---\n" $ \original binding _ _ -> do
                (runtime, fetches) <- recordingFetches original
                replicateM_ 2 (simpleStatus <$> capture runtime binding "GET" "/versions" [] `shouldReturn` status502)
                fetches Metric.Public `shouldReturn` [Left Metric.Decode, Left Metric.Decode]
        it "degrades a public directory with no well-formed row to private discovery" $
            withDirectoryBodies "---\nbroken\n" "---\nprivate-gem 1.0 \n" $ \runtime binding _ _ -> do
                response <- capture runtime binding "GET" "/versions" []
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` "---\nprivate-gem 1.0 \n"
        it "refuses a public directory over its byte bound with 502 beside private rows" $
            withDirectoryBodies oversizedPublicDirectory "---\nprivate-gem 1.0 \n" $ \runtime binding _ _ ->
                simpleStatus <$> capture runtime (metadataByteCap 40 binding) "GET" "/versions" [] `shouldReturn` status502
        it "drops one malformed public row, serves the rest and logs it once" $
            withDirectoryBodies "---\npublic-gem 1.0 \nbroken\n" "---\nprivate-gem 1.0 \n" $ \runtime binding _ _ -> do
                let authority = authorityLabel (registryUrlText (pdPublicBaseUrl (bindingPackumentDeps binding)))
                    drops = filter (T.isInfixOf "droppedByKind") . T.lines
                    serve = captureJsonLog (\logEnv -> captureWithLog logEnv runtime binding "GET" "/versions" [])
                (response, logged) <- serve
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` "---\nprivate-gem 1.0 \npublic-gem 1.0 \n"
                case drops logged of
                    [line] -> do
                        line `shouldSatisfy` T.isInfixOf "\"sev\":\"Warning\""
                        line `shouldSatisfy` T.isInfixOf "\"droppedByKind\":{\"version-listing\":1}"
                        line `shouldSatisfy` T.isInfixOf ("\"upstream\":\"" <> authority <> "\"")
                        line `shouldSatisfy` (not . T.isInfixOf "\"package\"")
                    other -> expectationFailure ("expected one dropped-row line, got " <> show other)
                (cached, again) <- serve
                simpleBody cached `shouldBe` simpleBody response
                drops again `shouldBe` []
        for_ [("---\npublic-gem 1.0 \n", Nothing, status503, Metric.UpstreamStatus), ("---\npublic-gem 1.0 \n", Nothing, status404, Metric.UpstreamStatus), (oversizedPublicDirectory, Just 40, status200, Metric.OtherCause), ("public-gem 1.0 \n", Nothing, status200, Metric.Decode)] $ \(body, cap, status, cause) ->
            it ("records a public directory fault on the upstream fetch error metric as " <> show cause <> " after HTTP " <> show status) $
                withDirectoryFaults body "---\nprivate-gem 1.0 \n" $ \original binding _ _ publicStatus -> do
                    (runtime, fetches) <- recordingFetches original
                    writeIORef publicStatus status
                    _ <- capture runtime (maybe binding (`metadataByteCap` binding) cap) "GET" "/versions" []
                    fetches Metric.Public `shouldReturn` [Left cause]
        it "records one public directory fetch for a cached directory" $
            withDirectorySources $ \original binding _ _ -> do
                (runtime, fetches) <- recordingFetches original
                replicateM_ 2 (capture runtime binding "GET" "/versions" [])
                fetches Metric.Public `shouldReturn` [Right Metric.Status2xx]

    describe "directory observability" $ do
        it "records one serve decision for each directory reply" $ do
            let decided :: (LByteString, LByteString) -> Status -> (IORef Status -> IORef Status -> IO ()) -> (ServeRuntime -> MountBinding -> IO Status) -> IO [Metric.Decision]
                decided bodies status adjust serve = do
                    (port, decisions) <- recordingMetricsPort
                    uncurry withDirectoryFaults bodies $ \original binding _ privateStatus publicStatus -> do
                        let runtime = original{srMetrics = port}
                        adjust privateStatus publicStatus
                        serve runtime binding `shouldReturn` status
                    decisions
                served runtime binding = do
                    initial <- capture runtime binding "GET" "/versions" []
                    validator <- maybe (expectationFailure "missing directory ETag" >> fail "missing directory ETag") pure (lookup "ETag" (simpleHeaders initial))
                    simpleStatus <$> capture runtime binding "GET" "/versions" [("If-None-Match", validator)]
                once runtime binding = simpleStatus <$> capture runtime binding "GET" "/versions" []
                rows = ("---\npublic-gem 1.0 \n", "---\nprivate-gem 1.0 \n")
            decided rows status304 (\_ _ -> pass) served `shouldReturn` [Metric.Admit, Metric.Admit]
            decided rows status403 (\private _ -> writeIORef private status403) once `shouldReturn` [Metric.Deny]
            decided ("---\npublic-gem 1.0 \n", "---\n") status503 (\_ public -> writeIORef public status503) once `shouldReturn` [Metric.Unavailable]
            decided (oversizedPublicDirectory, "---\nprivate-gem 1.0 \n") status502 (\_ _ -> pass) (\runtime -> once runtime . metadataByteCap 40) `shouldReturn` [Metric.Unavailable]
        it "brackets each directory read in the metadata fetch and decode spans" $ do
            withDirectorySources $ \original binding _ _ -> do
                (runtime, spans) <- recordingDirectorySpans original
                _ <- capture runtime binding "GET" "/versions" []
                spans `shouldReturn` ["fetch", "decode", "fetch", "decode"]
                _ <- capture runtime binding "GET" "/versions" []
                spans `shouldReturn` ["fetch", "decode"]
            withDirectoryFaults "---\npublic-gem 1.0 \n" "---\nprivate-gem 1.0 \n" $ \original binding _ _ publicStatus -> do
                (runtime, spans) <- recordingDirectorySpans original
                writeIORef publicStatus status503
                _ <- capture runtime binding "GET" "/versions" []
                spans `shouldReturn` ["fetch", "decode", "fetch"]
        it "logs a public directory fault once per fetch" $
            withDirectoryFaults "---\npublic-gem 1.0 \n" "---\nprivate-gem 1.0 \n" $ \runtime binding _ _ publicStatus -> do
                writeIORef publicStatus status503
                (response, logged) <- captureJsonLog (\logEnv -> captureWithLog logEnv runtime binding "GET" "/versions" [])
                simpleStatus response `shouldBe` status200
                let authority = authorityLabel (registryUrlText (pdPublicBaseUrl (bindingPackumentDeps binding)))
                case filter (T.isInfixOf "\"status\":503") (T.lines logged) of
                    [line] -> do
                        line `shouldSatisfy` T.isInfixOf "\"sev\":\"Warning\""
                        line `shouldSatisfy` T.isInfixOf ("\"upstream\":\"" <> authority <> "\"")
                        line `shouldSatisfy` (not . T.isInfixOf "\"package\"")
                    other -> expectationFailure ("expected one directory failure line, got " <> show other)
        it "reports directory cache outcomes under the directory store" $
            withDirectorySources $ \original binding _ _ -> do
                outcomes <- newIORef []
                let runtime = original{srMetrics = (srMetrics original){mpDirectoryCacheRequest = \result -> modifyIORef' outcomes (<> [result])}}
                replicateM_ 2 (capture runtime binding "GET" "/versions" [])
                readIORef outcomes `shouldReturn` [Metric.Miss, Metric.Hit]
        it "records no upstream fetch metric for private discovery" $
            withDirectorySources $ \original binding _ privateStatus -> do
                (runtime, fetches) <- recordingFetches original
                simpleStatus <$> capture runtime binding "GET" "/versions" [] `shouldReturn` status200
                writeIORef privateStatus status503
                simpleStatus <$> capture runtime binding "GET" "/versions" [] `shouldReturn` status503
                fetches Metric.Private `shouldReturn` []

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
