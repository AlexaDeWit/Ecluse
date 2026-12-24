-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}

-- | Managed mirrors preserve private authorisation and complete visibility through HTTP routes.
module Ecluse.Core.Server.MirrorViewIntegrationSpec (spec) where

import Data.Aeson (Object, Value (Array, Object, String), eitherDecode, encode, object, (.=))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.List (dropWhileEnd, lookup)
import Data.Text qualified as T
import Data.Time (UTCTime (UTCTime), fromGregorian)
import Network.HTTP.Types (Status, methodGet, methodHead, status200, status304, status403, status404, status429, status500, status502, status503)
import Network.Wai (Application, defaultRequest, pathInfo, rawPathInfo, requestHeaders, responseLBS)
import Network.Wai.Test (SResponse (simpleBody, simpleHeaders, simpleStatus))
import Test.Hspec

import Ecluse.Core.Ecosystem (Ecosystem (Cargo, PyPI, RubyGems), ecosystemName)
import Ecluse.Core.Mirror.Documents (MirrorDocuments)
import Ecluse.Core.Mirror.State
import Ecluse.Core.Mirror.State.Codec (chargedDecodeProjectRecord)
import Ecluse.Core.Mirror.State.Format (MirrorStateFormat)
import Ecluse.Core.Mirror.State.Internal (StateRevision (StateRevision), VerifiedCompanionBytes (VerifiedCompanionBytes))
import Ecluse.Core.Package (Artifact (artHashes), HashAlg (SHA256), PackageDetails (pkgArtifacts), mkHash, mkPackageName)
import Ecluse.Core.Queue (MirrorJob (jobPackage, jobTriggerFilename, jobVersion), MirrorQueue (enqueue))
import Ecluse.Core.Registry.Adapter (RegistryAdapter)
import Ecluse.Core.Registry.Cargo.Mirror (cargoMirrorDocuments, cargoStateFormat)
import Ecluse.Core.Registry.MirrorUpload (inventoryDetails, inventoryFiles, inventoryReadData)
import Ecluse.Core.Registry.MirrorUpload.Internal (restoreMirrorInventory)
import Ecluse.Core.Registry.Npm.Mirror (pattern NpmMirrorRead)
import Ecluse.Core.Registry.PyPI.Adapter (pypiAdapter)
import Ecluse.Core.Registry.PyPI.Document (simpleEnvelope, simpleFiles)
import Ecluse.Core.Registry.PyPI.Mirror (pypiMirrorDocuments, pypiStateFormat, pattern PyPIMirrorRead)
import Ecluse.Core.Registry.RubyGems.Mirror (rubyGemsMirrorDocuments, rubyGemsStateFormat)
import Ecluse.Core.Rules (prepare)
import Ecluse.Core.Rules.Types (DenyIfCveParams (DenyIfCveParams), FailureAlignment (FailDeny), Rule (AllowByIdentity, DenyByIdentity, DenyIfCve), RuleVerdict (Deny))
import Ecluse.Core.Security (Limits (maxMetadataBytes), defaultLimits)
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Cache.Backend.Local (newLocalPool)
import Ecluse.Core.Server.Cache.Types (StoreBudget (StoreBudget))
import Ecluse.Core.Server.Context (PackumentDeps (..))
import Ecluse.Core.Server.MirrorView
import Ecluse.Core.Server.Path (unFilename)
import Ecluse.Core.Server.Upstream (MirrorServePlan (MirrorOnAdmit, NoMirrorWrite))
import Ecluse.Runtime.Server (application, mkServerConfig)
import Ecluse.Server.Pipeline.TestSupport (getPath, getPathWith, newTestEnvWithQueue, requestAt, truncatedResponse, withUpstreams)
import Ecluse.Service (mountBindingFor)
import Ecluse.Test.Contract.Catalogue (caseLabel)
import Ecluse.Test.Mirror.RubyGems (RubyStateProbeFixture (..), makeRubyStateProbeFixture, rubyStateProbeFixture)
import Ecluse.Test.Mirror.State
import Ecluse.Test.Queue (newTestMemoryQueue)
import Ecluse.Test.Registry.Cargo.Fixtures qualified as Cargo
import Ecluse.Test.Registry.Cargo.Reference qualified as Reference
import Ecluse.Test.Registry.RubyGems.Fixtures (RubyRelease (..), loadRubyReleasesFrom, rubyRelease)
import Ecluse.Test.Registry.RubyGems.Reference (RubyInfoRow (rowPosition), referenceInfo)
import Ecluse.Test.Rules (atDefaultPrecedence, inertRuleDeps, packageRule, revocation)
import Ecluse.Test.Server.Mount (requiredAdapter, serveDepsFor, withMirrorPlan)
import Ecluse.Test.Support (expectRight)
import Ecluse.Test.Wai (localhost, lookupAuth, selfBaseUrl)

spec :: Spec
spec = do
    pypiReads
    halfCopies
    cargoReads
    rubyGemsReads

pypiReads :: Spec
pypiReads = describe "managed PyPI mirror reads" $ do
    it (caseLabel "integration/mirror-view/native-001" "keeps the admitted project envelope on cold and hot reads through public outage") $ do
        inventory <- mirrorSample [1, 2] False "https://public.test/" "source" >>= withMirrorEnvelope sourceEnvelope
        record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
        absent <- testView (pure (Right StateAbsent))
        rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowByIdentity "demo")]
        queue <- newTestMemoryQueue
        control <- withManagedProxyOver (queue, \deps -> deps{pdRules = rules}) absent False (native status404 []) (projectWithEnvelope sourceEnvelope False) $ \app -> do
            response <- getPath "/pypi/simple/demo/" app
            simpleStatus response `shouldBe` status200
            responseEnvelope response `shouldBe` Right (KeyMap.insert "versions" (fromListValue [String "1"]) sourceEnvelope)
            pure (responseEnvelope response)
        -- The store answers a read that names its revision as unchanged, as the production store does,
        -- so the second read serves the record the first one retained.
        stateReads <- newIORef []
        present <- mirrorViewWith pypiStateFormat pypiMirrorDocuments target $ \_ held -> do
            modifyIORef' stateReads (<> [held])
            pure $ Right $ case held of
                Just seen | seen == revision -> StateUnchanged revision
                _ -> StateLoaded revision record
        withManagedProxy present False (projectWithEnvelope privateEnvelope False) (native status503 []) $ \app -> do
            replicateM_ 2 $ do
                response <- getPath "/pypi/simple/demo/" app
                simpleStatus response `shouldBe` status200
                responseEnvelope response `shouldBe` control
        readIORef stateReads `shouldReturn` [Nothing, Just revision]

    it (caseLabel "integration/mirror-view/native-002" "keeps the private project envelope when an unmanaged private version is present") $ do
        inventory <- mirrorSample [1, 2] False "https://public.test/" "source" >>= withMirrorEnvelope sourceEnvelope
        record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
        absent <- testView (pure (Right StateAbsent))
        control <- withManagedProxy absent False (projectWithEnvelope privateEnvelope True) (native status503 []) $ \app -> do
            response <- getPath "/pypi/simple/demo/" app
            simpleStatus response `shouldBe` status200
            responseEnvelope response `shouldBe` Right (KeyMap.insert "versions" (fromListValue [String "1", String "2"]) privateEnvelope)
            pure (responseEnvelope response)
        view <- testView (pure (Right (StateLoaded revision record)))
        withManagedProxy view False (projectWithEnvelope privateEnvelope True) (native status503 []) $ \app -> do
            response <- getPath "/pypi/simple/demo/" app
            simpleStatus response `shouldBe` status200
            responseEnvelope response `shouldBe` control

    it (caseLabel "integration/mirror-view/native-003" "refuses private access before consulting retained source fields") $ do
        calls <- newIORef (0 :: Int)
        view <- testView (modifyIORef' calls (+ 1) $> Right StateAbsent)
        withManagedProxy view False (native status403 [1]) (native status200 [1]) $ \app -> do
            response <- getPath "/pypi/simple/demo/" app
            simpleStatus response `shouldBe` status403
            artifact <- getPath artifactPath app
            simpleStatus artifact `shouldBe` status403
            for_ newFilePaths $ \path -> getPath path app >>= \fileResponse -> simpleStatus fileResponse `shouldBe` status403
        readIORef calls `shouldReturn` 0

    it (caseLabel "integration/mirror-view/native-004" "bypasses state entirely for first-party private names") $ do
        calls <- newIORef (0 :: Int)
        view <- testView (modifyIORef' calls (+ 1) $> Left (StateInvalid "unavailable"))
        withManagedProxy view True (nativeWith True "private" status200 [1]) (native status503 []) $ \app -> do
            response <- getPath "/pypi/simple/demo/" app
            simpleStatus response `shouldBe` status200
            for_ [artifactPath, artifactPath <> ".metadata"] $ \path -> do
                served <- getPath path app
                simpleStatus served `shouldBe` status200
                simpleBody served `shouldBe` "private"
        readIORef calls `shouldReturn` 0

    it (caseLabel "integration/mirror-view/native-005" "preserves unmanaged private handling on conclusive project absence") $ do
        view <- testView (pure (Right StateAbsent))
        withManagedProxy view False (native status200 [1]) (native status503 []) $ \app -> do
            response <- getPath "/pypi/simple/demo/" app
            simpleStatus response `shouldBe` status200
            artifact <- getPath artifactPath app
            simpleStatus artifact `shouldBe` status200

    it (caseLabel "integration/mirror-view/native-006" "cannot serve A and B while unread state may retain expected C") $ do
        view <- testView (pure (Left (StateInvalid "state outage")))
        withManagedProxy view False (native status200 [1, 2]) (native status200 [1, 2]) $ \app -> do
            response <- getPath "/pypi/simple/demo/" app
            simpleStatus response `shouldBe` status503
            artifact <- getPath artifactPath app
            simpleStatus artifact `shouldBe` status503
            for_ newFilePaths $ \path -> getPath path app >>= \fileResponse -> simpleStatus fileResponse `shouldBe` status503

    it (caseLabel "integration/mirror-view/native-007" "serves completed artifacts without public reads, policy evaluation, or enqueue after fresh proxy construction") $ do
        inventory <- mirrorSample [1, 2, 3] False "https://public.test/" "original"
        record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
        calls <- newIORef (0 :: Int)
        publicCalls <- newIORef (0 :: Int)
        view <- testView (modifyIORef' calls (+ 1) $> Right (StateLoaded revision record))
        let public request respond = modifyIORef' publicCalls (+ 1) >> native status503 [] request respond
        withManagedProxy view False (native status200 [1, 2, 3]) public $ \app -> do
            for_ [1, 2, 3] $ \number -> do
                response <- getPath ("/pypi/simple/demo/" <> encodeUtf8 (mirrorFilename number)) app
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` "wheel"
        readIORef calls `shouldReturn` 3
        readIORef publicCalls `shouldReturn` 0

    it (caseLabel "integration/mirror-view/native-008" "does not reuse a successful caller's authorisation for a refused credential") $ do
        calls <- newIORef (0 :: Int)
        view <- testView (modifyIORef' calls (+ 1) $> Right StateAbsent)
        let private request = native (if lookupAuth (requestHeaders request) == Just "Basic dXNlcjpnb29k" then status200 else status403) [1] request
        withManagedProxy view False private (native status503 []) $ \app -> do
            accepted <- getPathWith [("Authorization", "Basic dXNlcjpnb29k")] artifactPath app
            simpleStatus accepted `shouldBe` status200
            refused <- getPathWith [("Authorization", "Basic dXNlcjpiYWQ=")] artifactPath app
            simpleStatus refused `shouldBe` status403
        readIORef calls `shouldReturn` 1

    it (caseLabel "integration/mirror-view/native-009" "serves retained companions with HEAD and validators after the native target drops the declaration") $ do
        inventory <- mirrorSample [1] True "https://public.test/" "source"
        initial <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
        let expected :| _ = inventoryFiles inventory
        verified <- expectRight (verifyCompanionBytes defaultLimits expected "retained metadata")
        let VerifiedCompanionBytes _ reference _ = verified
        record <- expectRight (retainCompanionReference mirrorVersion verified reference initial)
        view <- testViewWith (pure (Right (StateLoaded revision record))) (\_ -> pure (Right "retained metadata"))
        publicCalls <- newIORef (0 :: Int)
        let public request respond = modifyIORef' publicCalls (+ 1) >> native status503 [] request respond
            path = artifactPath <> ".metadata"
        withManagedProxy view False (native status200 [1]) public $ \app -> do
            initialResponse <- getPath path app
            simpleStatus initialResponse `shouldBe` status200
            simpleBody initialResponse `shouldBe` "retained metadata"
            headed <- requestAt methodHead path defaultRequest app
            simpleStatus headed `shouldBe` status200
            simpleBody headed `shouldBe` ""
            etag <- maybe (fail "missing companion validator") pure (lookup "ETag" (simpleHeaders initialResponse))
            unchanged <- getPathWith [("If-None-Match", etag)] path app
            simpleStatus unchanged `shouldBe` status304
        readIORef publicCalls `shouldReturn` 0

    for_ [("unavailable-public", status503), ("absent-public", status404)] $ \(identifier, publicStatus) ->
        it (caseLabel ("integration/mirror-view/native-010/" <> identifier) "lists and serves the files a recorded copy still holds when one disappears") $ do
            inventory <- mirrorSample [1, 2, 3] False "https://public.test/" "original"
            record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
            view <- testView (pure (Right (StateLoaded revision record)))
            withManagedProxy view False (native status200 [1, 2]) (native publicStatus []) $ \app -> do
                listedFiles app `shouldReturn` map mirrorFilename [1, 2]
                recordedPathAnswers status200 artifactPath app
                recordedPathAnswers publicStatus (filePath 3) app

    it (caseLabel "integration/mirror-view/native-011" "lists, admits and queues a later public file that a complete copy lacks") $ do
        old <- mirrorSample [1, 2] False "https://public.test/" "original"
        record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target old Nothing)
        view <- testView (pure (Right (StateLoaded revision record)))
        withMirroringProxy view (nativeWith True "private" status200 [1, 2]) (nativeWith True "public" status200 [1, 2, 3]) $ \queued app -> do
            listedFiles app `shouldReturn` map mirrorFilename [1, 2, 3]
            hot <- getPath artifactPath app
            simpleBody hot `shouldBe` "private"
            readIORef queued `shouldReturn` []
            for_ newFilePaths $ \path -> do
                response <- getPath path app
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` "public"
            jobs <- readIORef queued
            map jobPackage jobs `shouldBe` [mirrorPackage]
            map jobVersion jobs `shouldBe` [mirrorVersion]
            map (fmap unFilename . jobTriggerFilename) jobs `shouldBe` [Just (mirrorFilename 3)]

    it (caseLabel "integration/mirror-view/native-012" "lists and serves a held file its record does not name") $ do
        old <- mirrorSample [1, 2] False "https://public.test/" "original"
        record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target old Nothing)
        view <- testView (pure (Right (StateLoaded revision record)))
        for_ [nativeWith True "public" status200 [1, 2], native status404 [], native status503 []] $ \public ->
            withMirroringProxy view (nativeWith True "private" status200 [1, 2, 3]) public $ \queued app -> do
                sort <$> listedFiles app `shouldReturn` map mirrorFilename [1, 2, 3]
                for_ newFilePaths $ \path -> do
                    response <- getPath path app
                    simpleStatus response `shouldBe` status200
                    simpleBody response `shouldBe` "private"
                readIORef queued `shouldReturn` []

    it (caseLabel "integration/mirror-view/native-013" "denies a later artifact while serving its declared companion") $ do
        old <- mirrorSample [1, 2] False "https://public.test/" "original"
        record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target old Nothing)
        view <- testView (pure (Right (StateLoaded revision record)))
        withManagedProxy view False (nativeWith True "private" status200 [1, 2]) (nativeWith True "public" status200 [1, 2, 3]) $ \app -> do
            artifact <- getPath (filePath 3) app
            simpleStatus artifact `shouldBe` status403
            companion <- getPath (filePath 3 <> ".metadata") app
            simpleStatus companion `shouldBe` status200
            simpleBody companion `shouldBe` "public"

    for_
        [ ("without-public-admission", "without an admitted public version", [DenyByIdentity "demo@1"])
        , ("with-public-sibling", "with an admitted public sibling", [DenyByIdentity "demo@1", AllowByIdentity "demo"])
        ]
        $ \(identifier, label, policy) ->
            it (caseLabel ("integration/mirror-view/native-014/" <> identifier) ("serves the sibling of a denied missing version " <> label)) $ do
                inventory <- mirrorSample [1, 2] False "https://public.test/" "source"
                record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
                view <- testView (pure (Right (StateLoaded revision record)))
                rules <- prepare inertRuleDeps (map atDefaultPrecedence policy)
                queue <- newTestMemoryQueue
                withManagedProxyOver (queue, \deps -> deps{pdRules = rules}) view False (projectVersions sourceEnvelope ["2.0"]) (projectVersions sourceEnvelope ["1.0", "2.0"]) $ \app -> do
                    response <- getPath "/pypi/simple/demo/" app
                    simpleStatus response `shouldBe` status200
                    fmap (KeyMap.lookup "versions") (responseEnvelope response) `shouldBe` Right (Just (fromListValue [String "2"]))
                    sibling <- getPath "/pypi/simple/demo/demo-2.0-1-py3-none-any.whl" app
                    simpleStatus sibling `shouldBe` status200
                    simpleBody sibling `shouldBe` "wheel"
                    denied <- getPath artifactPath app
                    simpleStatus denied `shouldBe` status403

    for_
        [ ("absent-public", "absent public metadata", [DenyByIdentity "demo@1"], native status404 [], [])
        , ("unavailable-public", "unavailable public metadata", [DenyByIdentity "demo@1"], native status503 [], [])
        , ("malformed-public", "malformed public metadata", [DenyByIdentity "demo@1"], native status200 [], [])
        , ("default-denial", "default denial", [], native status200 [1, 2], [])
        , ("undecidable-policy", "undecidable policy", [DenyIfCve (DenyIfCveParams 8 FailDeny)], native status200 [1, 2], [])
        , ("incomplete-inventory", "an admitted shorter inventory", [AllowByIdentity "demo"], native status200 [1], [mirrorFilename 1])
        ]
        $ \(identifier, label, policy, public, offered) ->
            it (caseLabel ("integration/mirror-view/native-015/" <> identifier) ("keeps serving a release beside a recorded one the private registry lost, with " <> label)) $ do
                view <- recordedDemoView
                rules <- prepare inertRuleDeps (map atDefaultPrecedence policy)
                queue <- newTestMemoryQueue
                withManagedProxyOver (queue, \deps -> deps{pdRules = rules}) view False (projectVersions sourceEnvelope ["2.0"]) public $ \app ->
                    sort <$> listedFiles app `shouldReturn` offered <> ["demo-2.0-1-py3-none-any.whl", "demo-2.0-2-py3-none-any.whl"]

    for_ [("incomplete", [1], 2), ("later-file", [1, 2], 3)] $ \(identifier, privateFiles, number) ->
        it (caseLabel ("integration/mirror-view/native-017/" <> identifier) "serves managed public companions without policy reads or queue writes") $ do
            old <- mirrorSample [1, 2] False "https://public.test/" "original"
            record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target old Nothing)
            view <- testView (pure (Right (StateLoaded revision record)))
            advisoryReads <- newIORef (0 :: Int)
            policyReads <- newIORef (0 :: Int)
            queued <- newIORef []
            queue <- newTestMemoryQueue
            let rules = [packageRule "deny-companion-control" 0 FailDeny Nothing (modifyIORef' policyReads (+ 1)) (Deny Nothing revocation)]
                observing = queue{enqueue = \job -> modifyIORef' queued (<> [job]) $> Right ()}
                configure deps =
                    (withMirrorPlan (MirrorOnAdmit (loopbackRegistryUrl "http://localhost:1")) deps)
                        { pdRules = rules
                        , pdAdvisoryEtag = modifyIORef' advisoryReads (+ 1) $> Nothing
                        }
                path = "/pypi/simple/demo/" <> encodeUtf8 (mirrorFilename number)
            withManagedProxyOver (observing, configure) view False (nativeWith True "private" status200 privateFiles) (nativeWith True "public" status200 [1, 2, 3]) $ \app -> do
                artifact <- getPath path app
                simpleStatus artifact `shouldBe` status403
                readIORef advisoryReads >>= (`shouldSatisfy` (> 0))
                readIORef policyReads >>= (`shouldSatisfy` (> 0))
                writeIORef advisoryReads 0
                writeIORef policyReads 0
                companion <- getPath (path <> ".metadata") app
                simpleStatus companion `shouldBe` status200
                simpleBody companion `shouldBe` "public"
                headed <- requestAt methodHead (path <> ".metadata") defaultRequest app
                simpleStatus headed `shouldBe` status200
                simpleBody headed `shouldBe` ""
            readIORef advisoryReads `shouldReturn` 0
            readIORef policyReads `shouldReturn` 0
            readIORef queued `shouldReturn` []

    for_ [("partial", nativeWith True "public" status200 [1]), ("absent", native status404 []), ("unavailable", native status503 [])] $ \(identifier, public) ->
        it (caseLabel ("integration/mirror-view/native-018/" <> identifier) "serves a held companion whatever the public registry lists") $ do
            inventory <- mirrorSample [1, 2] False "https://public.test/" "original"
            record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
            view <- testView (pure (Right (StateLoaded revision record)))
            withManagedProxy view False (nativeWith True "private" status200 [1]) public $ \app -> do
                response <- getPath (artifactPath <> ".metadata") app
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` "private"

    it (caseLabel "integration/mirror-view/native-021" "refuses a failing private origin before reading retained state, even when public covers the record") $ do
        inventory <- mirrorSample [1, 2] False "https://public.test/" "source"
        record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
        calls <- newIORef (0 :: Int)
        view <- testView (modifyIORef' calls (+ 1) $> Right (StateLoaded revision record))
        rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowByIdentity "demo")]
        queue <- newTestMemoryQueue
        withManagedProxyOver (queue{enqueue = \_ -> fail "unexpected mirror enqueue"}, \deps -> deps{pdRules = rules}) view False (native status503 []) (native status200 [1, 2]) $ \app ->
            for_ (["/pypi/simple/demo/", artifactPath] <> newFilePaths) $ \path ->
                getPath path app >>= \response -> simpleStatus response `shouldBe` status503
        readIORef calls `shouldReturn` 0

    for_ [("absent-public", status404, status404), ("unavailable-public", status503, status503)] $ \(identifier, publicStatus, expected) ->
        it (caseLabel ("integration/mirror-view/native-022/" <> identifier) "answers a recorded project 404 only when both origins answer 404 and no recorded version survives") $ do
            inventory <- mirrorSample [1, 2] False "https://public.test/" "source"
            record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
            view <- testView (pure (Right (StateLoaded revision record)))
            withManagedProxy view False (native status404 []) (native publicStatus []) $ \app ->
                recordedPathAnswers expected "/pypi/simple/demo/" app

    for_ [("absent-public", status404, status404), ("unavailable-public", status503, status503)] $ \(identifier, publicStatus, expected) -> do
        it (caseLabel ("integration/mirror-view/native-025/" <> identifier) "answers a recorded distribution and its companion 404 only when both origins answer 404 for the project") $ do
            inventory <- mirrorSample [1, 2] False "https://public.test/" "source"
            record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
            view <- testView (pure (Right (StateLoaded revision record)))
            withManagedProxy view False (native status404 []) (native publicStatus []) $ \app ->
                for_ [artifactPath, artifactPath <> ".metadata"] $ \path -> recordedPathAnswers expected path app
        it (caseLabel ("integration/mirror-view/native-026/" <> identifier) "answers a recorded distribution 404 only when the private file and the public version are both gone") $ do
            inventory <- mirrorSample [1, 2] False "https://public.test/" "source"
            record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
            view <- testView (pure (Right (StateLoaded revision record)))
            withManagedProxy view False (withoutFiles (native status200 [1, 2])) (native publicStatus []) $
                recordedPathAnswers expected artifactPath

    it (caseLabel "integration/mirror-view/native-030" "answers a recorded distribution and its companion 404 when the public project lacks the version beside a private 404") $ do
        view <- recordedDemoView
        withManagedProxy view False (native status404 []) (projectVersions sourceEnvelope ["2.0"]) $ \app ->
            for_ [artifactPath, artifactPath <> ".metadata"] $ \path -> recordedPathAnswers status404 path app

    for_ [("covered", [1, 2]), ("uncovered", [1])] $ \(identifier, offered) ->
        it (caseLabel ("integration/mirror-view/native-033/" <> identifier) "serves public bytes for a recorded file the private archive lost") $ do
            view <- recordedDemoView
            rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowByIdentity "demo")]
            queue <- newTestMemoryQueue
            withManagedProxyOver (queue, \deps -> deps{pdRules = rules}) view False (withoutFiles (native status200 [1, 2])) (native status200 offered) $ \app -> do
                recordedPathAnswers status200 artifactPath app
                response <- getPath artifactPath app
                simpleBody response `shouldBe` "wheel"

    it (caseLabel "integration/mirror-view/native-034" "refuses a recorded distribution and its companion with 502 when the public index names another project") $ do
        view <- recordedDemoView
        withManagedProxy view False (native status404 []) otherProjectIndex $ \app ->
            for_ [artifactPath, artifactPath <> ".metadata"] $ \path -> recordedPathAnswers status502 path app

    it (caseLabel "integration/mirror-view/native-039/held" "serves the public versions of a recorded project whose recorded version the public lacks beside a private 404") $ do
        view <- recordedDemoView
        rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowByIdentity "demo")]
        queue <- newTestMemoryQueue
        withManagedProxyOver (queue, \deps -> deps{pdRules = rules}) view False (native status404 []) (projectVersions sourceEnvelope ["2.0"]) $ \app -> do
            recordedPathAnswers status200 "/pypi/simple/demo/" app
            response <- getPath "/pypi/simple/demo/" app
            filenames <- either fail pure (servedFilenames response)
            filenames `shouldSatisfy` (not . null)
            filenames `shouldSatisfy` all (T.isPrefixOf "demo-2.0-")
    it (caseLabel "integration/mirror-view/native-039/empty" "answers a recorded project 404 when the public project lists no version beside a private 404") $ do
        view <- recordedDemoView
        withManagedProxy view False (native status404 []) (projectVersions sourceEnvelope []) $
            recordedPathAnswers status404 "/pypi/simple/demo/"
  where
    otherProjectIndex _ respond =
        respond (responseLBS status200 [("Content-Type", "application/vnd.pypi.simple.v1+json")] (encode (object ["meta" .= object ["api-version" .= ("1.0" :: Text)], "name" .= ("other" :: Text), "files" .= ([] :: [Value])])))

newFilePaths :: [ByteString]
newFilePaths = [filePath 3, filePath 3 <> ".metadata"]

filePath :: Int -> ByteString
filePath number = "/pypi/simple/demo/" <> encodeUtf8 (mirrorFilename number)

-- The record of a release that carries files 1 and 2.
recordedDemoView :: IO MirrorView
recordedDemoView = do
    inventory <- mirrorSample [1, 2] False "https://public.test/" "source"
    record <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
    testView (pure (Right (StateLoaded revision record)))

unrecordedView :: IO MirrorView
unrecordedView = testView (pure (Right StateAbsent))

-- The files the demo project's listing names, in order.
listedFiles :: Application -> IO [Text]
listedFiles app = do
    response <- getPath "/pypi/simple/demo/" app
    simpleStatus response `shouldBe` status200
    either fail pure (servedFilenames response)

-- What one listing answer tells a client and any cache between: its files, whether it may be kept, and its tag.
data Answer = Answer
    { answerFiles :: [Text]
    , answerKeepable :: Bool
    , answerTag :: Maybe ByteString
    }
    deriving stock (Eq, Show)

listingAnswer :: Application -> IO Answer
listingAnswer app = do
    response <- getPath "/pypi/simple/demo/" app
    simpleStatus response `shouldBe` status200
    files <- either fail pure (servedFilenames response)
    pure (Answer files (lookup "Cache-Control" (simpleHeaders response) /= Just "no-store") (lookup "ETag" (simpleHeaders response)))

{- | A half copy: the private registry holds file 1 of a release whose public listing has three. The outage
tests cut and restore the public registry at each step an install or a mirror job depends on.
-}
halfCopies :: Spec
halfCopies = describe "half copies and public outages" $ do
    for_ [("recorded", recordedDemoView), ("unrecorded", unrecordedView)] $ \(identifier, newView) -> do
        it (caseLabel ("integration/mirror-view/half-001/" <> identifier) "lists every public file of a half copy, and queues the rest on the first download of one") $ do
            view <- newView
            withMirroringProxy view (native status200 [1]) (nativeWith False "public" status200 [1, 2, 3]) $ \queued app -> do
                answer <- listingAnswer app
                (answerFiles answer, answerKeepable answer) `shouldBe` (map mirrorFilename [1, 2, 3], True)
                simpleBody <$> getPath (filePath 1) app `shouldReturn` "wheel"
                readIORef queued `shouldReturn` []
                simpleBody <$> getPath (filePath 2) app `shouldReturn` "public"
                map (fmap unFilename . jobTriggerFilename) <$> readIORef queued `shouldReturn` [Just (mirrorFilename 2)]

        for_
            [ ("status-500", respondWith status500)
            , ("status-503", respondWith status503)
            , ("status-429", respondWith status429)
            , ("not-json", \_ respond -> respond (responseLBS status200 [("Content-Type", simpleJson)] "<html>"))
            , ("cut-body", cutBody)
            , ("no-usable-file", \_ respond -> respond (responseLBS status200 [("Content-Type", simpleJson)] "{\"meta\":{\"api-version\":\"1.0\"},\"name\":\"demo\",\"files\":[{\"filename\":\"demo-1.0-1-py3-none-any.whl\"}]}"))
            , ("unreadable-names", \_ respond -> respond (responseLBS status200 [("Content-Type", simpleJson)] "{\"meta\":{\"api-version\":\"1.0\"},\"name\":\"demo\",\"files\":[{\"filename\":\"unavailable\",\"url\":\"https://public.test/unavailable\",\"hashes\":{}},{\"url\":\"https://public.test/nameless\",\"hashes\":{}}]}"))
            ]
            $ \(cut, failing) ->
                it (caseLabel ("integration/mirror-view/half-002/" <> identifier <> "/" <> cut) "lists only the held files while the public registry fails, as an answer no cache may keep") $ do
                    view <- newView
                    withMirroringProxy view (native status200 [1]) failing $ \queued app -> do
                        answer <- listingAnswer app
                        (answerFiles answer, answerKeepable answer) `shouldBe` ([mirrorFilename 1], False)
                        recordedPathAnswers status200 (filePath 1) app
                        -- An unread registry is not one that lacks the file.
                        missing <- getPath (filePath 2) app
                        simpleStatus missing `shouldSatisfy` (`elem` [status502, status503])
                        headed <- requestAt methodHead "/pypi/simple/demo/" defaultRequest app
                        lookup "Cache-Control" (simpleHeaders headed) `shouldBe` Just "no-store"
                        for_ (answerTag answer) $ \tag -> do
                            unchanged <- getPathWith [("If-None-Match", tag)] "/pypi/simple/demo/" app
                            simpleStatus unchanged `shouldBe` status304
                            lookup "Cache-Control" (simpleHeaders unchanged) `shouldBe` Just "no-store"
                        readIORef queued `shouldReturn` []

    for_
        [ ("denied", "keeps listing and serving the held file of a release policy now denies, and nothing else of it", [DenyByIdentity "demo"], status403, True)
        , ("undecided/pypi", "keeps no cache on a listing that omits a release a rule could not decide yet", [DenyIfCve (DenyIfCveParams 8 FailDeny)], status503, False)
        ]
        $ \(identifier, label, policy, missing, keepable) ->
            it (caseLabel ("integration/mirror-view/half-018/" <> identifier) label) $ do
                view <- recordedDemoView
                withPolicyProxies policy view (native status200 [1]) (nativeWith False "public" status200 [1, 2, 3]) $ \newProxy -> do
                    app <- newProxy
                    answer <- listingAnswer app
                    (answerFiles answer, answerKeepable answer) `shouldBe` ([mirrorFilename 1], keepable)
                    recordedPathAnswers status200 (filePath 1) app
                    recordedPathAnswers missing (filePath 2) app

    it (caseLabel "integration/mirror-view/half-018/undecided/rubygems" "keeps no cache on a gem's versions while a rule could not decide the public ones yet") $ do
        view <- viewAt rubyGemsStateFormat rubyGemsMirrorDocuments (stateTarget "https://private.test/rubygems") (pure (Right StateAbsent)) (\_ -> pure (Left StateMissingCompanion))
        adapter <- requiredAdapter RubyGems
        rules <- prepare inertRuleDeps [atDefaultPrecedence (DenyIfCve (DenyIfCveParams 8 FailDeny))]
        releases <- filter ((== "ecluse-fixture-platform") . releaseName) <$> loadRubyReleasesFrom "test/fixtures/rubygems"
        let infoOf shown = encodeUtf8 ("---\n" <> unlines (map releaseInfoRow shown))
        withMountProxy RubyGems adapter (\deps -> deps{pdRules = rules}) view (gemInfo (infoOf (take 1 releases))) (gemInfo (infoOf releases)) $ \app -> do
            response <- getPath "/rubygems/info/ecluse-fixture-platform" app
            rows <- either (fail . toString) pure (referenceInfo (toStrict (simpleBody response)))
            (length rows, lookup "Cache-Control" (simpleHeaders response)) `shouldBe` (1, Just "no-store")

    it (caseLabel "integration/mirror-view/half-003" "never validates an outage's shorter listing as the complete one, and restores the complete one after") $ do
        view <- unrecordedView
        up <- newIORef True
        let public request respond = do
                reachable <- readIORef up
                (if reachable then nativeWith False "public" status200 [1, 2, 3] else respondWith status503) request respond
            refetched app tag = getPathWith [("If-None-Match", tag)] "/pypi/simple/demo/" app
        withMirroringProxies view (native status200 [1]) public $ \newProxy -> do
            complete <- listingAnswer =<< newProxy
            answerFiles complete `shouldBe` map mirrorFilename [1, 2, 3]
            writeIORef up False
            -- Each new proxy holds no public metadata, as after a restart, and reads the registry as it now stands.
            during <- newProxy
            short <- listingAnswer during
            (answerFiles short, answerKeepable short) `shouldBe` ([mirrorFilename 1], False)
            for_ (answerTag complete) $ \tag -> simpleStatus <$> refetched during tag `shouldReturn` status200
            writeIORef up True
            restored <- newProxy
            for_ (answerTag short) $ \tag -> simpleStatus <$> refetched restored tag `shouldReturn` status200
            listingAnswer restored `shouldReturn` complete
            for_ (answerTag complete) $ \tag -> simpleStatus <$> refetched restored tag `shouldReturn` status304

    it (caseLabel "integration/mirror-view/half-004" "answers a flapping registry with the complete listing or an unkeepable shorter one, never a mix") $ do
        view <- unrecordedView
        up <- newIORef True
        let public request respond = do
                reachable <- readIORef up
                (if reachable then nativeWith False "public" status200 [1, 2, 3] else cutBody) request respond
            short = ([mirrorFilename 1], False)
            complete = (map mirrorFilename [1, 2, 3], True)
            seen answer = (answerFiles answer, answerKeepable answer)
        withMirroringProxies view (native status200 [1]) public $ \newProxy -> do
            long <- newProxy
            for_ [False, True, False, True, True, False, False, True] $ \reachable -> do
                writeIORef up reachable
                cold <- newProxy
                seen <$> listingAnswer cold `shouldReturn` if reachable then complete else short
                -- A proxy that stays up may answer from the last complete read, and never from a cut one.
                listingAnswer long >>= (`shouldSatisfy` (`elem` [complete, short]) . seen)

    it (caseLabel "integration/mirror-view/half-005" "fails a download cut between listing and body, then serves it whole once the registry returns") $ do
        view <- unrecordedView
        up <- newIORef False
        let public request respond = case dropWhileEnd T.null (pathInfo request) of
                ["simple", _] -> native status200 [1, 2, 3] request respond
                _ -> do
                    reachable <- readIORef up
                    (if reachable then nativeWith False "public" status200 [1, 2, 3] else respondWith status503) request respond
        withMirroringProxy view (native status200 [1]) public $ \_ app -> do
            failed <- getPath (filePath 2) app
            simpleStatus failed `shouldSatisfy` (`elem` [status502, status503])
            recordedPathAnswers status200 (filePath 1) app
            writeIORef up True
            served <- getPath (filePath 2) app
            (simpleStatus served, simpleBody served) `shouldBe` (status200, "public")

    it (caseLabel "integration/mirror-view/half-006" "never adds a public namesake's files to a private release that shares none of them") $ do
        view <- unrecordedView
        withMirroringProxy view (native status200 [9]) (native status200 [1, 2]) $ \queued app -> do
            listedFiles app `shouldReturn` [mirrorFilename 9]
            -- A lock file written before the private release existed can still name the public file.
            recordedPathAnswers status404 (filePath 1) app
            readIORef queued `shouldReturn` []

    it (caseLabel "integration/mirror-view/half-007" "installs a fully mirrored crate with the public registry off") $ do
        adapter <- requiredAdapter Cargo
        view <- viewAt cargoStateFormat cargoMirrorDocuments (stateTarget "https://private.test/cargo") (pure (Right StateAbsent)) (\_ -> pure (Left StateMissingCompanion))
        let release = Cargo.minimalCargoRelease "thing" "1.0.0"
            archivePath = "/cargo/crates/thing/1.0.0/thing-1.0.0.crate"
            private request respond = case pathInfo request of
                segments | any (".crate" `T.isSuffixOf`) segments || "download" `elem` segments -> respond (responseLBS status200 [] (toLazy (Cargo.releaseArchive release)))
                _ -> crateIndex [Cargo.cargoIndexRecord release] request respond
        withMountProxy Cargo adapter (\deps -> deps{pdEgressUrl = Right . loopbackRegistryUrl}) view private unavailable $ \app -> do
            index <- getPath "/cargo/th/in/thing" app
            (simpleStatus index, lookup "Cache-Control" (simpleHeaders index)) `shouldBe` (status200, Just "no-store")
            archive <- getPath archivePath app
            (simpleStatus archive, simpleBody archive == toLazy (Cargo.releaseArchive release)) `shouldBe` (status200, True)

    describe "gems" $ do
        let gemName = "ecluse-fixture-platform"
            infoPath = "/rubygems/info/" <> encodeUtf8 gemName
            gemPath release = "/rubygems/gems/" <> encodeUtf8 (releaseFilename release)
            compactPath release = "/rubygems/quick/Marshal.4.8/" <> encodeUtf8 (compactName release)
            infoOf releases = encodeUtf8 ("---\n" <> unlines (map releaseInfoRow releases))
            holding releases = gemOrigin (infoOf releases) releases
            withoutCompact origin request respond = case pathInfo request of
                "quick" : _ -> respond (responseLBS status404 [] "")
                _ -> origin request respond
            platforms = filter ((== gemName) . releaseName) <$> loadRubyReleasesFrom "test/fixtures/rubygems"
            withGems = withGemsUnder id
            withGemsUnder configure private public action = do
                view <- viewAt rubyGemsStateFormat rubyGemsMirrorDocuments (stateTarget "https://private.test/rubygems") (pure (Right StateAbsent)) (\_ -> pure (Left StateMissingCompanion))
                rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowByIdentity gemName)]
                adapter <- requiredAdapter RubyGems
                withMountProxy RubyGems adapter (\deps -> configure deps{pdRules = rules}) view private public action
            -- An origin that holds the gems and answers for their specifications as told.
            compactAnswers answer origin request respond = case pathInfo request of
                "quick" : _ -> respond answer
                _ -> origin request respond
            bounded deps = deps{pdLimits = (pdLimits deps){maxMetadataBytes = 2 * 1024 * 1024}}
            oversized = responseLBS status200 [] (toLazy (BS.replicate (3 * 1024 * 1024) 0))
            rowsOf app = do
                response <- getPath infoPath app
                rows <- either (fail . toString) pure (referenceInfo (toStrict (simpleBody response)))
                pure (length rows, lookup "Cache-Control" (simpleHeaders response))
        it (caseLabel "integration/mirror-view/half-008" "installs every platform of a fully mirrored gem with the public registry off, compact specification included") $ do
            releases <- platforms
            withGems (holding releases) unavailable $ \app -> do
                rowsOf app `shouldReturn` (length releases, Just "no-store")
                for_ releases $ \release -> do
                    gem <- getPath (gemPath release) app
                    (simpleStatus gem, simpleBody gem == toLazy (releaseArchive release)) `shouldBe` (status200, True)
                    compact <- getPath (compactPath release) app
                    (simpleStatus compact, simpleBody compact == toLazy (releaseCompact release)) `shouldBe` (status200, True)
        it (caseLabel "integration/mirror-view/half-009" "lists every platform of a half-copied gem, and never calls an unlisted one absent while the public registry is off") $ do
            releases <- platforms
            case releases of
                held : missing : _ -> do
                    withGems (holding [held]) (holding releases) $ \app -> do
                        rowsOf app `shouldReturn` (length releases, Nothing)
                        for_ [gemPath held, compactPath held, compactPath missing] $ \path -> recordedPathAnswers status200 path app
                    withGems (holding [held]) unavailable $ \app -> do
                        rowsOf app `shouldReturn` (1, Just "no-store")
                        for_ [gemPath held, compactPath held] $ \path -> recordedPathAnswers status200 path app
                        for_ [gemPath missing, compactPath missing] $ \path -> recordedPathAnswers status503 path app
                _ -> expectationFailure "the platform fixture needs two releases"
        it (caseLabel "integration/mirror-view/half-010" "reads a compact specification the private registry lacks from the public release it copied, and waits for it during an outage") $ do
            releases <- platforms
            withGems (withoutCompact (holding releases)) (holding releases) $ \app ->
                for_ releases $ \release -> do
                    compact <- getPath (compactPath release) app
                    (simpleStatus compact, simpleBody compact == toLazy (releaseCompact release)) `shouldBe` (status200, True)
            withGems (withoutCompact (holding releases)) unavailable $ \app ->
                for_ releases $ \release -> recordedPathAnswers status503 (compactPath release) app
        it (caseLabel "integration/mirror-view/half-013" "never answers for a private gem's missing compact specification with a public namesake's") $ do
            releases <- platforms
            let own = [release{releaseInfoRow = T.replace (releaseChecksum release) (T.replicate 64 "b") (releaseInfoRow release)} | release <- releases]
            withGems (withoutCompact (holding own)) (holding releases) $ \app ->
                for_ releases $ \release -> recordedPathAnswers status404 (compactPath release) app

        for_
            [ ("private-refused", responseLBS status403 [] "", status403)
            , ("private-error", responseLBS status500 [] "", status503)
            , ("private-cut", truncatedResponse status200 "cut", status503)
            , ("private-oversize", oversized, status502)
            ]
            $ \(identifier, answer, expected) ->
                it (caseLabel ("integration/mirror-view/half-015/" <> identifier) "refuses a compact specification by the private registry's fault, and never reads the public one in its place") $ do
                    releases <- platforms
                    withGemsUnder bounded (compactAnswers answer (holding releases)) (holding releases) $ \app ->
                        for_ releases $ \release -> recordedPathAnswers expected (compactPath release) app
        for_
            [ ("public-absent", responseLBS status404 [] "", status404)
            , ("public-error", responseLBS status500 [] "", status503)
            , ("public-cut", truncatedResponse status200 "cut", status503)
            , ("public-oversize", oversized, status502)
            ]
            $ \(identifier, answer, expected) ->
                it (caseLabel ("integration/mirror-view/half-015/" <> identifier) "calls a compact specification absent only when both registries say so") $ do
                    releases <- platforms
                    withGemsUnder bounded (withoutCompact (holding releases)) (compactAnswers answer (holding releases)) $ \app ->
                        for_ (take 1 releases) $ \release -> recordedPathAnswers expected (compactPath release) app
        it (caseLabel "integration/mirror-view/half-016" "answers with the retained compact specification while both registries lack it") $ do
            release <- loadRubyReleasesFrom "test/fixtures/rubygems" >>= \releases -> rubyRelease releases gemName "1.0.0" "ruby"
            fixture <- rubyStateProbeFixture
            record <- chargedDecodeProjectRecord rubyGemsStateFormat (const pass) defaultLimits (rubyStateTarget fixture) (rubyStatePackage fixture) (rubyStateEncodedRecord fixture) >>= expectRight
            view <- viewAt rubyGemsStateFormat rubyGemsMirrorDocuments (rubyStateTarget fixture) (pure (Right (StateLoaded (StateRevision (rubyStateTarget fixture) (rubyStatePackage fixture) "complete") record))) (\_ -> pure (Right (releaseCompact release)))
            original <- readFileBS "test/fixtures/rubygems/info/ecluse-fixture-platform"
            adapter <- requiredAdapter RubyGems
            withMountProxy RubyGems adapter id view (gemInfo original) unavailable $ \app -> do
                compact <- getPath (compactPath release) app
                (simpleStatus compact, simpleBody compact == toLazy (releaseCompact release)) `shouldBe` (status200, True)

    it (caseLabel "integration/mirror-view/half-011/pypi" "never calls a companion absent when the mirror retained it and its store cannot return it") $ do
        inventory <- mirrorSample [1] True "https://public.test/" "source"
        initial <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target inventory Nothing)
        let expected :| _ = inventoryFiles inventory
        verified <- expectRight (verifyCompanionBytes defaultLimits expected "retained metadata")
        let VerifiedCompanionBytes _ reference _ = verified
        record <- expectRight (retainCompanionReference mirrorVersion verified reference initial)
        view <- testView (pure (Right (StateLoaded revision record)))
        withManagedProxy view False (withoutFiles (nativeWith True "wheel" status200 [1])) (native status404 []) $
            recordedPathAnswers status503 (artifactPath <> ".metadata")

    it (caseLabel "integration/mirror-view/half-011/rubygems" "never calls a compact specification absent when the mirror retained it and its store cannot return it") $ do
        view <- recordedGemView
        original <- readFileBS "test/fixtures/rubygems/info/ecluse-fixture-platform"
        adapter <- requiredAdapter RubyGems
        withMountProxy RubyGems adapter id view (gemInfo original) (native status404 []) $
            recordedPathAnswers status503 "/rubygems/quick/Marshal.4.8/ecluse-fixture-platform-1.0.0.gemspec.rz"

    it (caseLabel "integration/mirror-view/half-018/pypi" "refuses a file and its companion while the mirror state cannot be read, and never answers from the public registry") $ do
        view <- testView (pure (Left (StateInvalid "state outage")))
        withManagedProxy view False (native status200 [1]) (nativeWith True "public" status200 [1]) $ \app ->
            for_ [artifactPath, artifactPath <> ".metadata"] $ \path -> recordedPathAnswers status503 path app

    it (caseLabel "integration/mirror-view/half-018/rubygems" "refuses a compact specification while the mirror state cannot be read, and never calls it absent") $ do
        view <- viewAt rubyGemsStateFormat rubyGemsMirrorDocuments (stateTarget "https://private.test/rubygems") (pure (Left (StateInvalid "state outage"))) (\_ -> pure (Left StateMissingCompanion))
        original <- readFileBS "test/fixtures/rubygems/info/ecluse-fixture-platform"
        adapter <- requiredAdapter RubyGems
        withMountProxy RubyGems adapter id view (gemInfo original) (native status404 []) $
            recordedPathAnswers status503 "/rubygems/quick/Marshal.4.8/ecluse-fixture-platform-1.0.0.gemspec.rz"

    it (caseLabel "integration/mirror-view/half-014/pypi" "answers with the private registry's own companion when the record holds one for another file of that name") $ do
        inventory <- mirrorSample [1] True "https://public.test/" "source"
        other <- expectRight (mkHash SHA256 (T.replicate 64 "b"))
        let details = inventoryDetails inventory
            artifacts = fmap (\artifact -> artifact{artHashes = [other]}) (pkgArtifacts details)
        namesake <- expectRight (restoreMirrorInventory details{pkgArtifacts = artifacts} (mirrorSource artifacts "source"))
        initial <- expectRight (extendProjectRecord pypiStateFormat defaultLimits target namesake Nothing)
        let expected :| _ = inventoryFiles namesake
        verified <- expectRight (verifyCompanionBytes defaultLimits expected "namesake metadata")
        let VerifiedCompanionBytes _ reference _ = verified
        record <- expectRight (retainCompanionReference mirrorVersion verified reference initial)
        view <- testViewWith (pure (Right (StateLoaded revision record))) (\_ -> pure (Right "namesake metadata"))
        withManagedProxy view False (nativeWith True "private" status200 [1]) (native status404 []) $ \app -> do
            response <- getPath (artifactPath <> ".metadata") app
            (simpleStatus response, simpleBody response) `shouldBe` (status200, "private")
        withManagedProxy view False (withoutFiles (nativeWith True "private" status200 [1])) (native status404 []) $
            recordedPathAnswers status404 (artifactPath <> ".metadata")

    it (caseLabel "integration/mirror-view/half-014/rubygems" "never reads a retained compact specification for a gem whose checksum the record contradicts") $ do
        view <- recordedGemView
        original <- readFileBS "test/fixtures/rubygems/info/ecluse-fixture-platform"
        releases <- filter ((== "ecluse-fixture-platform") . releaseName) <$> loadRubyReleasesFrom "test/fixtures/rubygems"
        let own = encodeUtf8 (foldl' (\info release -> T.replace (releaseChecksum release) (T.replicate 64 "b") info) (decodeUtf8 original) releases)
        adapter <- requiredAdapter RubyGems
        -- The record's store returns nothing, so reading it would answer 503.
        withMountProxy RubyGems adapter id view (gemInfo own) (native status404 []) $
            recordedPathAnswers status404 "/rubygems/quick/Marshal.4.8/ecluse-fixture-platform-1.0.0.gemspec.rz"

    it (caseLabel "integration/mirror-view/half-012/cargo" "lists the held crate, and nothing of a public index cut part way through") $ do
        adapter <- requiredAdapter Cargo
        view <- viewAt cargoStateFormat cargoMirrorDocuments (stateTarget "https://private.test/cargo") (pure (Right StateAbsent)) (\_ -> pure (Left StateMissingCompanion))
        let row = Cargo.cargoIndexRecord . Cargo.minimalCargoRelease "thing"
            cut request respond = case rawPathInfo request of
                "/th/in/thing" -> respond (truncatedResponse status200 (toStrict (encode (row "2.0.0") <> "\n")))
                _ -> crateDiscovery request respond
        withMountProxy Cargo adapter (\deps -> deps{pdEgressUrl = Right . loopbackRegistryUrl}) view (crateIndex [row "1.0.0"]) cut $ \app -> do
            index <- getPath "/cargo/th/in/thing" app
            rows <- traverse (expectRight . Reference.indexValue) (Reference.referenceIndex (toStrict (simpleBody index)))
            (length rows, lookup "Cache-Control" (simpleHeaders index)) `shouldBe` (1, Just "no-store")

    it (caseLabel "integration/mirror-view/half-012/rubygems" "lists the held gem, and nothing of a public index cut part way through") $ do
        view <- viewAt rubyGemsStateFormat rubyGemsMirrorDocuments (stateTarget "https://private.test/rubygems") (pure (Right StateAbsent)) (\_ -> pure (Left StateMissingCompanion))
        rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowByIdentity "ecluse-fixture-platform")]
        adapter <- requiredAdapter RubyGems
        releases <- filter ((== "ecluse-fixture-platform") . releaseName) <$> loadRubyReleasesFrom "test/fixtures/rubygems"
        let infoOf shown = encodeUtf8 ("---\n" <> unlines (map releaseInfoRow shown))
            cut _ respond = respond (truncatedResponse status200 (infoOf (take 2 releases)))
        withMountProxy RubyGems adapter (\deps -> deps{pdRules = rules}) view (gemInfo (infoOf (take 1 releases))) cut $ \app -> do
            response <- getPath "/rubygems/info/ecluse-fixture-platform" app
            rows <- either (fail . toString) pure (referenceInfo (toStrict (simpleBody response)))
            (length rows, lookup "Cache-Control" (simpleHeaders response)) `shouldBe` (1, Just "no-store")

    for_ [("blank", ""), ("html", "<html>\n<body>\ndown for maintenance\n</body>\n</html>\n"), ("unusable-rows", "{\"name\":\"thing\"}\n")] $ \(identifier, page) ->
        it (caseLabel ("integration/mirror-view/half-017/cargo/" <> identifier) "reads an index of nothing usable as a failed answer, never as an empty crate") $ do
            adapter <- requiredAdapter Cargo
            view <- viewAt cargoStateFormat cargoMirrorDocuments (stateTarget "https://private.test/cargo") (pure (Right StateAbsent)) (\_ -> pure (Left StateMissingCompanion))
            let row = Cargo.cargoIndexRecord . Cargo.minimalCargoRelease "thing"
                garbled request respond = case rawPathInfo request of
                    "/th/in/thing" -> respond (responseLBS status200 [] page)
                    _ -> crateDiscovery request respond
            withMountProxy Cargo adapter (\deps -> deps{pdEgressUrl = Right . loopbackRegistryUrl}) view (crateIndex [row "1.0.0"]) garbled $ \app -> do
                index <- getPath "/cargo/th/in/thing" app
                rows <- traverse (expectRight . Reference.indexValue) (Reference.referenceIndex (toStrict (simpleBody index)))
                (length rows, lookup "Cache-Control" (simpleHeaders index)) `shouldBe` (1, Just "no-store")
                recordedPathAnswers status502 "/cargo/crates/thing/2.0.0/thing-2.0.0.crate" app

    it (caseLabel "integration/mirror-view/half-017/rubygems" "reads an index of nothing usable as a failed answer, never as a gem without versions") $ do
        view <- viewAt rubyGemsStateFormat rubyGemsMirrorDocuments (stateTarget "https://private.test/rubygems") (pure (Right StateAbsent)) (\_ -> pure (Left StateMissingCompanion))
        adapter <- requiredAdapter RubyGems
        releases <- filter ((== "ecluse-fixture-platform") . releaseName) <$> loadRubyReleasesFrom "test/fixtures/rubygems"
        let held = encodeUtf8 ("---\n" <> unlines (map releaseInfoRow (take 1 releases)))
        withMountProxy RubyGems adapter id view (gemInfo held) (gemInfo "---\n2.0.0 |checksum:invalid\n") $ \app -> do
            response <- getPath "/rubygems/info/ecluse-fixture-platform" app
            rows <- either (fail . toString) pure (referenceInfo (toStrict (simpleBody response)))
            (length rows, lookup "Cache-Control" (simpleHeaders response)) `shouldBe` (1, Just "no-store")
            recordedPathAnswers status502 "/rubygems/gems/ecluse-fixture-platform-2.0.0.gem" app

respondWith :: Status -> Application
respondWith status _ respond = respond (responseLBS status [] "unavailable")

simpleJson :: ByteString
simpleJson = "application/vnd.pypi.simple.v1+json"

-- A public listing whose connection closes part way through its body.
cutBody :: Application
cutBody _ respond = respond (truncatedResponse status200 "{\"meta\":{\"api-version\":\"1.0\"},\"name\":\"demo\",\"files\":[")

-- A PyPI proxy that admits the demo project and records each mirror job it queues.
withMirroringProxy :: MirrorView -> Application -> Application -> (IORef [MirrorJob] -> Application -> IO a) -> IO a
withMirroringProxy view private public action = do
    queued <- newIORef []
    mirroringProxies queued view private public (>>= action queued)

-- The same proxy, started afresh over the same two registries each time the action asks for one.
withMirroringProxies :: MirrorView -> Application -> Application -> (IO Application -> IO a) -> IO a
withMirroringProxies view private public action = do
    queued <- newIORef []
    mirroringProxies queued view private public action

mirroringProxies :: IORef [MirrorJob] -> MirrorView -> Application -> Application -> (IO Application -> IO a) -> IO a
mirroringProxies = policyProxies [AllowByIdentity "demo"]

withPolicyProxies :: [Rule] -> MirrorView -> Application -> Application -> (IO Application -> IO a) -> IO a
withPolicyProxies policy view private public action = do
    queued <- newIORef []
    policyProxies policy queued view private public action

policyProxies :: [Rule] -> IORef [MirrorJob] -> MirrorView -> Application -> Application -> (IO Application -> IO a) -> IO a
policyProxies policy queued view private public action = do
    rules <- prepare inertRuleDeps (map atDefaultPrecedence policy)
    queue <- newTestMemoryQueue
    let observing = queue{enqueue = \job -> modifyIORef' queued (<> [job]) $> Right ()}
        configure deps = (withMirrorPlan (MirrorOnAdmit (loopbackRegistryUrl "http://localhost:1")) deps){pdRules = rules}
    withMountsOver PyPI pypiAdapter (observing, configure) view False private public action

cargoReads :: Spec
cargoReads = describe "managed Cargo mirror reads" $ do
    it (caseLabel "integration/mirror-view/native-019" "restores retained Cargo rows in original index order on the merged listing during public outage") $ do
        view <- recordedCrateView
        adapter <- requiredAdapter Cargo
        withMountProxy Cargo adapter (\deps -> deps{pdEgressUrl = Right . loopbackRegistryUrl}) view (crateIndex (map republished [original "1.9.1", original "1.10.0", original "1.9.0"])) unavailable $ \app -> do
            response <- getPath "/cargo/th/in/thing" app
            simpleStatus response `shouldBe` status200
            rows <- traverse (expectRight . Reference.indexValue) (Reference.referenceIndex (toStrict (simpleBody response)))
            map Object rows `shouldBe` [original "1.9.0", original "1.10.0", original "1.9.1"]
    for_ [("absent-public", native status404 [], status404), ("unavailable-public", unavailable, status503)] $ \(identifier, public, expected) ->
        it (caseLabel ("integration/mirror-view/native-023/" <> identifier) "answers a recorded crate 404 only when both origins answer 404 and no recorded version survives") $ do
            view <- recordedCrateView
            adapter <- requiredAdapter Cargo
            withMountProxy Cargo adapter (\deps -> deps{pdEgressUrl = Right . loopbackRegistryUrl}) view crateDiscovery public $
                recordedPathAnswers expected "/cargo/th/in/thing"
    for_ [("absent-public", native status404 [], status404), ("unavailable-public", unavailable, status503)] $ \(identifier, public, expected) -> do
        it (caseLabel ("integration/mirror-view/native-027/" <> identifier) "answers a recorded archive 404 only when both origins answer 404 for the crate") $ do
            view <- recordedCrateView
            adapter <- requiredAdapter Cargo
            withMountProxy Cargo adapter (\deps -> deps{pdEgressUrl = Right . loopbackRegistryUrl}) view crateDiscovery public $
                recordedPathAnswers expected archivePath
        it (caseLabel ("integration/mirror-view/native-028/" <> identifier) "answers a recorded archive 404 only when the private archive and the public version are both gone") $ do
            view <- recordedCrateView
            adapter <- requiredAdapter Cargo
            withMountProxy Cargo adapter (\deps -> deps{pdEgressUrl = Right . loopbackRegistryUrl}) view (crateIndex (map original ["1.9.0", "1.10.0", "1.9.1"])) public $
                recordedPathAnswers expected archivePath
    it (caseLabel "integration/mirror-view/native-031" "answers a recorded archive 404 when the public crate lacks the version beside a private 404") $ do
        view <- recordedCrateView
        adapter <- requiredAdapter Cargo
        withMountProxy Cargo adapter (\deps -> deps{pdEgressUrl = Right . loopbackRegistryUrl}) view crateDiscovery (crateIndex [original "2.0.0"]) $
            recordedPathAnswers status404 archivePath
    it (caseLabel "integration/mirror-view/native-040" "serves the public rows of a recorded crate whose recorded versions the public lacks beside a private 404") $ do
        view <- recordedCrateView
        rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowByIdentity "thing")]
        adapter <- requiredAdapter Cargo
        withMountProxy Cargo adapter (\deps -> deps{pdEgressUrl = Right . loopbackRegistryUrl, pdRules = rules}) view crateDiscovery (crateIndex [original "2.0.0"]) $ \app -> do
            recordedPathAnswers status200 "/cargo/th/in/thing" app
            response <- getPath "/cargo/th/in/thing" app
            rows <- traverse (expectRight . Reference.indexValue) (Reference.referenceIndex (toStrict (simpleBody response)))
            map Object rows `shouldBe` [original "2.0.0"]
  where
    archivePath = "/cargo/crates/thing/1.9.0/thing-1.9.0.crate"
    name = mkPackageName Cargo Nothing "thing"
    release = Cargo.minimalCargoRelease "thing"
    original version = Cargo.cargoIndexRecord (release version)
    crateTarget = stateTarget "https://private.test/cargo"
    -- A backport recorded after 1.10.0. The index order differs from version-text order, its
    -- reverse, semver order and the private origin's order.
    recordedCrateView = do
        record <- cargoMirrorRecord crateTarget name (Cargo.releaseArchive (release "1.9.0")) [(0, original "1.9.0"), (1, original "1.10.0"), (2, original "1.9.1")]
        testViewAt cargoStateFormat cargoMirrorDocuments crateTarget (pure (Right (StateLoaded (StateRevision crateTarget name "complete") record)))
    republished = \case
        Object fields -> Object (KeyMap.insert "pubtime" (String "2026-10-01T00:00:00Z") fields)
        other -> other

rubyGemsReads :: Spec
rubyGemsReads = describe "managed RubyGems mirror reads" $ do
    it (caseLabel "integration/mirror-view/native-020" "restores every retained RubyGems platform row and publication time on /info during public outage") $ do
        view <- recordedGemView
        original <- readFileBS "test/fixtures/rubygems/info/ecluse-fixture-platform"
        let republished = encodeUtf8 (T.replace "created_at:2020-" "created_at:2026-" (decodeUtf8 original))
        adapter <- requiredAdapter RubyGems
        withMountProxy RubyGems adapter id view (gemInfo republished) unavailable $ \app -> do
            response <- getPath "/rubygems/info/ecluse-fixture-platform" app
            simpleStatus response `shouldBe` status200
            served <- either (fail . toString) pure (referenceInfo (toStrict (simpleBody response)))
            expected <- either (fail . toString) pure (referenceInfo original)
            length expected `shouldBe` 4
            map unpositioned served `shouldMatchList` map unpositioned expected
    for_ [("absent-public", native status404 [], status404), ("unavailable-public", unavailable, status503)] $ \(identifier, public, expected) ->
        it (caseLabel ("integration/mirror-view/native-024/" <> identifier) "answers a recorded gem's /info 404 only when both origins answer 404 and no recorded version survives") $ do
            view <- recordedGemView
            adapter <- requiredAdapter RubyGems
            withMountProxy RubyGems adapter id view (native status404 []) public $
                recordedPathAnswers expected "/rubygems/info/ecluse-fixture-platform"
    for_ [("absent-public", native status404 [], status404), ("unavailable-public", unavailable, status503)] $ \(identifier, public, expected) ->
        it (caseLabel ("integration/mirror-view/native-029/" <> identifier) "answers a recorded gem's archive and compact specification 404 only when both origins answer 404") $ do
            view <- recordedGemView
            adapter <- requiredAdapter RubyGems
            withMountProxy RubyGems adapter id view (native status404 []) public $ \app ->
                for_ ["/rubygems/gems/ecluse-fixture-platform-1.0.0.gem", "/rubygems/quick/Marshal.4.8/ecluse-fixture-platform-1.0.0.gemspec.rz"] $ \path ->
                    recordedPathAnswers expected path app
    it (caseLabel "integration/mirror-view/native-032" "answers a recorded gem's archive and compact specification 404 when the public gem lacks the version beside a private 404") $ do
        view <- recordedGemView
        adapter <- requiredAdapter RubyGems
        withMountProxy RubyGems adapter id view (native status404 []) (gemInfo laterOnlyInfo) $ \app ->
            for_ platformCoordinates $ \path ->
                recordedPathAnswers status404 path app
    for_ [("other-checksum", \release -> T.replace (releaseChecksum release) (T.replicate 64 "b")), ("missing-platform", \_ -> T.unlines . filter (not . T.isPrefixOf "1.0.0-java ") . T.lines)] $ \(identifier, change) ->
        it (caseLabel ("integration/mirror-view/native-035/" <> identifier) "serves a recorded gem the private registry lost from the public gem as it now stands") $ do
            view <- recordedGemView
            release <- fixtureRelease "ecluse-fixture-platform" "1.0.0"
            original <- readFileBS "test/fixtures/rubygems/info/ecluse-fixture-platform"
            rules <- allowing "ecluse-fixture-platform"
            adapter <- requiredAdapter RubyGems
            withMountProxy RubyGems adapter rules view (native status404 []) (gemOrigin (encodeUtf8 (change release (decodeUtf8 original))) [release]) $ \app ->
                for_ (platformCoordinates <> ["/rubygems/info/ecluse-fixture-platform"]) $ \path ->
                    recordedPathAnswers status200 path app
    it (caseLabel "integration/mirror-view/native-036" "serves the public rows of a recorded gem's /info when the public gem lacks the recorded version beside a private 404") $ do
        view <- recordedGemView
        rules <- allowing "ecluse-fixture-platform"
        adapter <- requiredAdapter RubyGems
        withMountProxy RubyGems adapter rules view (native status404 []) (gemInfo laterOnlyInfo) $ \app -> do
            recordedPathAnswers status200 "/rubygems/info/ecluse-fixture-platform" app
            response <- getPath "/rubygems/info/ecluse-fixture-platform" app
            served <- either (fail . toString) pure (referenceInfo (toStrict (simpleBody response)))
            expected <- either (fail . toString) pure (referenceInfo laterOnlyInfo)
            map unpositioned served `shouldMatchList` map unpositioned expected
    for_ [("gone", False, status404), ("covered", True, status200)] $ \(identifier, listed, expected) ->
        it (caseLabel ("integration/mirror-view/native-037/" <> identifier) "answers for the requested gem version from the public gem alone beside a private 404") $ do
            view <- recordedView =<< makeRubyStateProbeFixture "test/fixtures/rubygems" "ecluse-fixture-leaf"
            requested <- fixtureRelease "ecluse-fixture-leaf" "1.0.0"
            uncovered <- fixtureRelease "ecluse-fixture-leaf" "2.0.0"
            -- 2.1.0.pre.1 is gone from the public gem, and its 2.0.0 carries another checksum.
            let info = "---\n" <> unlines ([releaseInfoRow requested | listed] <> [T.replace (releaseChecksum uncovered) (T.replicate 64 "b") (releaseInfoRow uncovered)])
            rules <- allowing "ecluse-fixture-leaf"
            adapter <- requiredAdapter RubyGems
            withMountProxy RubyGems adapter rules view (native status404 []) (gemOrigin (encodeUtf8 info) [requested]) $ \app ->
                for_ [("/rubygems/gems/ecluse-fixture-leaf-1.0.0.gem", releaseArchive requested), ("/rubygems/quick/Marshal.4.8/ecluse-fixture-leaf-1.0.0.gemspec.rz", releaseCompact requested)] $ \(path, bytes) -> do
                    recordedPathAnswers expected path app
                    response <- getPath path app
                    (simpleBody response == toLazy bytes) `shouldBe` listed
    it (caseLabel "integration/mirror-view/native-038" "refuses a gem as an unrecorded one when the public gem dropped a row and the gate denies its other version") $ do
        view <- recordedGemView
        adapter <- requiredAdapter RubyGems
        withMountProxy RubyGems adapter id view (native status404 []) (gemInfo (laterOnlyInfo <> "2.1.0 |checksum:invalid\n")) $ \app ->
            for_ platformCoordinates $ \path ->
                recordedPathAnswers status403 path app
  where
    unpositioned row = row{rowPosition = 0}
    platformCoordinates = ["/rubygems/gems/ecluse-fixture-platform-1.0.0.gem", "/rubygems/quick/Marshal.4.8/ecluse-fixture-platform-1.0.0.gemspec.rz"]
    laterOnlyInfo = "---\n2.0.0 |checksum:" <> encodeUtf8 (T.replicate 64 "a") <> "\n"
    allowing name = (\rules deps -> deps{pdRules = rules}) <$> prepare inertRuleDeps [atDefaultPrecedence (AllowByIdentity name)]
    fixtureRelease name version = loadRubyReleasesFrom "test/fixtures/rubygems" >>= \releases -> rubyRelease releases name version "ruby"
    recordedView = recordedGems

-- A view over a complete gem record whose store returns none of the specifications it retained.
recordedGemView :: IO MirrorView
recordedGemView = recordedGems =<< rubyStateProbeFixture

recordedGems :: RubyStateProbeFixture -> IO MirrorView
recordedGems fixture = do
    let gemTarget = rubyStateTarget fixture
        name = rubyStatePackage fixture
    record <- chargedDecodeProjectRecord rubyGemsStateFormat (const pass) defaultLimits gemTarget name (rubyStateEncodedRecord fixture) >>= expectRight
    testViewAt rubyGemsStateFormat rubyGemsMirrorDocuments gemTarget (pure (Right (StateLoaded (StateRevision gemTarget name "complete") record)))

-- A recorded name's path answers GET and HEAD with this status.
recordedPathAnswers :: Status -> ByteString -> Application -> Expectation
recordedPathAnswers expected path app =
    for_ [methodGet, methodHead] $ \method -> do
        response <- requestAt method path defaultRequest app
        simpleStatus response `shouldBe` expected

sourceEnvelope, privateEnvelope :: Object
sourceEnvelope = KeyMap.fromList [("name", String "demo"), ("meta", object ["api-version" .= ("1.0" :: Text)]), ("project-status", object ["status" .= ("active" :: Text)]), ("alternate-locations", fromListValue [String "https://alternate.test/simple/demo/"])]
privateEnvelope = KeyMap.insert "project-status" (object ["status" .= ("archived" :: Text)]) sourceEnvelope

-- The filenames a served PyPI project lists, in order.
servedFilenames :: SResponse -> Either String [Text]
servedFilenames response = do
    value <- eitherDecode (simpleBody response)
    case value of
        Object fields | Just (Array files) <- KeyMap.lookup "files" fields -> Right [name | Object file <- toList files, Just (String name) <- [KeyMap.lookup "filename" file]]
        _ -> Left "expected a project object with files"

responseEnvelope :: SResponse -> Either String Object
responseEnvelope response = do
    value <- eitherDecode (simpleBody response)
    case value of
        Object fields -> Right (KeyMap.delete "files" fields)
        _ -> Left "expected project object"

projectWithEnvelope :: Object -> Bool -> Application
projectWithEnvelope envelope extraVersion = projectVersions envelope (["1.0"] <> ["2.0" | extraVersion])

projectVersions :: Object -> [Text] -> Application
projectVersions envelope versions request respond = case dropWhileEnd T.null (pathInfo request) of
    ["simple", _] -> do
        inventory <- mirrorSample [1, 2] False (selfBaseUrl request <> "/files/") "native"
        let files = case inventoryReadData inventory of
                PyPIMirrorRead document -> map snd (simpleFiles document)
                _ -> []
            versioned = [Object (KeyMap.mapWithKey (versionField version) fields) | version <- versions, Object fields <- files]
            body = Object (KeyMap.insert "files" (fromListValue versioned) envelope)
        respond (responseLBS status200 [("Content-Type", "application/vnd.pypi.simple.v1+json")] (encode body))
    _ -> respond (responseLBS status200 [] "wheel")
  where
    versionField version key (String value)
        | key `elem` ["filename", "url"] = String (T.replace "demo-1.0-" ("demo-" <> version <> "-") value)
    versionField _ _ value = value

native :: Status -> [Int] -> Application
native = nativeWith False "wheel"

nativeWith :: Bool -> LByteString -> Status -> [Int] -> Application
nativeWith _ _ status [] _ respond = respond (responseLBS status [] "{}")
nativeWith companion bytes status numbers request respond = case dropWhileEnd T.null (pathInfo request) of
    ["simple", _] -> do
        inventory <- mirrorSample numbers companion (selfBaseUrl request <> "/files/") "native"
        let body = case inventoryReadData inventory of
                PyPIMirrorRead document -> encode (Object (KeyMap.insert "files" (fromListValue (map snd (simpleFiles document))) (simpleEnvelope document)))
                NpmMirrorRead fields -> encode (Object fields)
                _ -> "unsupported fixture source"
        respond (responseLBS status [("Content-Type", "application/vnd.pypi.simple.v1+json")] body)
    _ -> respond (responseLBS status [] bytes)

-- This origin's project index, with every file it lists answering 404.
withoutFiles :: Application -> Application
withoutFiles index request respond = case dropWhileEnd T.null (pathInfo request) of
    ["simple", _] -> index request respond
    _ -> respond (responseLBS status404 [] "")

-- Cargo discovery and one LF index file at the private upstream's root.
crateIndex :: [Value] -> Application
crateIndex rows request respond = case rawPathInfo request of
    "/th/in/thing" -> respond (responseLBS status200 [] (foldMap (\row -> encode row <> "\n") rows))
    _ -> crateDiscovery request respond

-- Cargo discovery at the private upstream's root, which holds no index file.
crateDiscovery :: Application
crateDiscovery request respond = case rawPathInfo request of
    "/config.json" -> respond (responseLBS status200 [] (toLazy (Cargo.cargoViewDiscovery (selfBaseUrl request) Nothing False)))
    _ -> respond (responseLBS status404 [] "")

gemInfo :: ByteString -> Application
gemInfo bytes = gemOrigin bytes []

-- A gem origin with these /info bytes that also serves these releases' archives and compact specifications.
gemOrigin :: ByteString -> [RubyRelease] -> Application
gemOrigin bytes releases request respond = case pathInfo request of
    ["info", _] -> respond (responseLBS status200 [] (toLazy bytes))
    ["gems", file] | Just release <- find ((== file) . releaseFilename) releases -> served (releaseArchive release)
    ["quick", "Marshal.4.8", file] | Just release <- find ((== file) . compactName) releases -> served (releaseCompact release)
    _ -> respond (responseLBS status404 [] "")
  where
    served bytes' = respond (responseLBS status200 [("Content-Length", show (BS.length bytes'))] (toLazy bytes'))

compactName :: RubyRelease -> Text
compactName release = fromMaybe (releaseFilename release) (T.stripSuffix ".gem" (releaseFilename release)) <> ".gemspec.rz"

unavailable :: Application
unavailable _ respond = respond (responseLBS status503 [] "public origin unavailable")

fromListValue :: [Value] -> Value
fromListValue = Array . fromList

artifactPath :: ByteString
artifactPath = "/pypi/simple/demo/" <> encodeUtf8 (mirrorFilename 1)

target :: StateTarget
target = stateTarget "https://private.test/"

revision :: StateRevision
revision = StateRevision target mirrorPackage "one"

testView :: IO (Either MirrorStateFault StateRead) -> IO MirrorView
testView readState = testViewWith readState (\_ -> pure (Left StateMissingCompanion))

testViewWith :: IO (Either MirrorStateFault StateRead) -> (CompanionRef -> IO (Either MirrorStateFault ByteString)) -> IO MirrorView
testViewWith = viewAt pypiStateFormat pypiMirrorDocuments target

-- A view over another state target that retains no companion bytes.
testViewAt :: MirrorStateFormat -> MirrorDocuments -> StateTarget -> IO (Either MirrorStateFault StateRead) -> IO MirrorView
testViewAt format documents viewTarget readState = viewAt format documents viewTarget readState (\_ -> pure (Left StateMissingCompanion))

viewAt :: MirrorStateFormat -> MirrorDocuments -> StateTarget -> IO (Either MirrorStateFault StateRead) -> (CompanionRef -> IO (Either MirrorStateFault ByteString)) -> IO MirrorView
viewAt format documents viewTarget readState companion = do
    pool <- newLocalPool 20 10_000_000
    cache <- newMirrorRetention pool 60 (StoreBudget 0 0)
    let store = MirrorState (\_ _ _ -> readState) (\_ _ _ _ -> pure (Left (StateInvalid "unexpected state write"))) (\_ _ -> pure (Left StateMissingCompanion)) (const companion)
    pure (newMirrorView defaultLimits viewTarget store cache format documents)

withManagedProxy :: MirrorView -> Bool -> Application -> Application -> (Application -> IO a) -> IO a
withManagedProxy view firstParty private public action = do
    queue <- newTestMemoryQueue
    withManagedProxyOver (queue{enqueue = \_ -> fail "unexpected mirror enqueue"}, id) view firstParty private public action

withManagedProxyOver :: (MirrorQueue, PackumentDeps -> PackumentDeps) -> MirrorView -> Bool -> Application -> Application -> (Application -> IO a) -> IO a
withManagedProxyOver = withMountOver PyPI pypiAdapter

-- Another ecosystem's mount over a managed view, for undeclared names and with no mirror enqueue.
withMountProxy :: Ecosystem -> RegistryAdapter -> (PackumentDeps -> PackumentDeps) -> MirrorView -> Application -> Application -> (Application -> IO a) -> IO a
withMountProxy eco adapter configure view private public action = do
    queue <- newTestMemoryQueue
    withMountOver eco adapter (queue{enqueue = \_ -> fail "unexpected mirror enqueue"}, configure) view False private public action

withMountOver :: Ecosystem -> RegistryAdapter -> (MirrorQueue, PackumentDeps -> PackumentDeps) -> MirrorView -> Bool -> Application -> Application -> (Application -> IO a) -> IO a
withMountOver eco adapter wiring view firstParty private public action = withMountsOver eco adapter wiring view firstParty private public (>>= action)

-- Each application the action starts holds no metadata of an earlier one.
withMountsOver :: Ecosystem -> RegistryAdapter -> (MirrorQueue, PackumentDeps -> PackumentDeps) -> MirrorView -> Bool -> Application -> Application -> (IO Application -> IO a) -> IO a
withMountsOver eco adapter (queue, configure) view firstParty private public action =
    withUpstreams private public $ \privatePort publicPort deadlines manager -> do
        let deps =
                (serveDepsFor adapter (Just (loopbackRegistryUrl (localhost privatePort))) (loopbackRegistryUrl (localhost publicPort)) NoMirrorWrite [] (pure (UTCTime (fromGregorian 2026 10 11) 0)))
                    { pdMirrorState = Just view
                    , pdFirstParty = const firstParty
                    , pdMountBaseUrl = "http://ecluse.test/" <> ecosystemName eco
                    }
        action $ do
            env <- newTestEnvWithQueue deadlines queue manager
            pure (application (mkServerConfig (maybeToList (mountBindingFor eco (configure deps) Nothing))) env)
