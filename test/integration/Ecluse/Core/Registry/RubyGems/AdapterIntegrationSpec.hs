-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Native dependency coordinates and actual gated archive responses satisfy the shared serving laws.
module Ecluse.Core.Registry.RubyGems.AdapterIntegrationSpec (spec) where

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Time (UTCTime (UTCTime), fromGregorian, nominalDay)
import Network.HTTP.Client (defaultManagerSettings, newManager)
import Network.HTTP.Types (Header, Method, RequestHeaders, Status, methodDelete, methodGet, methodHead, methodPost, status200, status401, status404, status405, status501)
import Network.Wai (Application)
import Network.Wai qualified as Wai
import Network.Wai.Test (SResponse (simpleBody, simpleStatus))
import Test.Hspec

import Ecluse.Core.Credential (mkSecret)
import Ecluse.Core.Ecosystem (Ecosystem (RubyGems))
import Ecluse.Core.Rules (prepare)
import Ecluse.Core.Rules.Types (Rule (AllowIfOlderThan))
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Server.Context (PackumentDeps (..))
import Ecluse.Core.Server.Upstream (MirrorServePlan (NoMirrorWrite))
import Ecluse.Server.Pipeline.ServingDriver (NativeObservation (..), nativeByteDriver, responseBytes, responseEvidence)
import Ecluse.Server.Pipeline.TestSupport (getPath, getPathWith, newTestEnvWithQueue, proxyApplication, publishedDaysAgo, requestAt)
import Ecluse.Test.Contract.Catalogue (caseLabel)
import Ecluse.Test.Contract.Serving
import Ecluse.Test.Deadline (withSweeper)
import Ecluse.Test.Package (hexSha256Of)
import Ecluse.Test.Queue (newTestMemoryQueue)
import Ecluse.Test.Registry.RubyGems.Reference (RubyInfoRow (..), referenceInfo)
import Ecluse.Test.Rules (atDefaultPrecedence, inertRuleDeps)
import Ecluse.Test.Server.Mount (requiredAdapter, serveDepsFor)
import Ecluse.Test.Stub (Captured (..), allCaptured, stubLocalhostUrl, withRoutedStub)

spec :: Spec
spec = do
    servingContract "rubygems" rubyServingDriver
    nativeSpec

native :: Text -> Text -> IO () -> Spec
native number description = it (caseLabel ("integration/rubygems/native-" <> number) description)

-- The composed mount answers what it does not support locally, before any upstream read.
nativeSpec :: Spec
nativeSpec = describe "native RubyGems mount" $ do
    native "001" "answers management writes, owner lists and search with 501 without upstream reads" $
        withRubyProxy $ \proxy -> do
            for_ [(methodDelete, "/rubygems/api/v1/gems/yank"), (methodPost, "/rubygems/api/v1/gems/thing/owners"), (methodDelete, "/rubygems/api/v1/gems/thing/owners"), (methodGet, "/rubygems/api/v1/gems/thing/owners.json"), (methodGet, "/rubygems/api/v1/search.json")] $ \(method, path) -> do
                response <- requestAt method path Wai.defaultRequest (rpApp proxy)
                simpleStatus response `shouldBe` status501
            rpCalls proxy `shouldReturn` []
    native "002" "answers publication with 405 when no publication target is configured" $
        withRubyProxy $ \proxy -> do
            response <- requestAt methodPost "/rubygems/api/v1/gems" Wai.defaultRequest (rpApp proxy)
            simpleStatus response `shouldBe` status405
            rpCalls proxy `shouldReturn` []
    native "003" "checks the edge credential before any discovery, listing, specification or archive read" $
        withRubyProxy $ \proxy -> do
            let secured = rpWith proxy (\deps -> deps{pdInboundToken = Just (mkSecret "edge")})
            for_ ["/rubygems/versions", "/rubygems/info/thing", "/rubygems/quick/Marshal.4.8/thing-1.0.0.gemspec.rz", "/rubygems/gems/thing-1.0.0.gem"] $ \path ->
                for_ [[], [("Authorization", "Basic d3Jvbmc6d3Jvbmc=")]] $ \headers -> do
                    response <- getPathWith headers path secured
                    simpleStatus response `shouldBe` status401
            rpCalls proxy `shouldReturn` []
    native "004" "refuses the checksum-free dependency API and full-index fallbacks without upstream reads" $
        withRubyProxy $ \proxy -> do
            for_ ["/rubygems/api/v1/dependencies?gems=thing", "/rubygems/specs.4.8.gz", "/rubygems/latest_specs.4.8.gz", "/rubygems/names"] $ \path -> do
                response <- getPath path (rpApp proxy)
                simpleStatus response `shouldBe` status404
            rpCalls proxy `shouldReturn` []
    native "005" "relays an admitted archive from its validated coordinate and refuses an unlisted one before an archive read" $
        withRubyProxy $ \proxy -> do
            listing <- getPath "/rubygems/info/thing" (rpApp proxy)
            simpleStatus listing `shouldBe` status200
            archive <- getPath "/rubygems/gems/thing-1.0.0.gem" (rpApp proxy)
            simpleStatus archive `shouldBe` status200
            simpleBody archive `shouldBe` toLazy archiveBytes
            unlisted <- getPath "/rubygems/gems/thing-9.9.9.gem" (rpApp proxy)
            simpleStatus unlisted `shouldBe` status404
            calls <- rpCalls proxy
            filter (BS.isPrefixOf "/gems/" . capPath) calls `shouldSatisfy` all ((== "/gems/thing-1.0.0.gem") . capPath)

data RubyProxy = RubyProxy
    { rpApp :: Application
    , rpWith :: (PackumentDeps -> PackumentDeps) -> Application
    , rpCalls :: IO [Captured]
    }

-- A public-only mount over one loopback origin, at a fixed clock with a seven-day age rule.
withRubyProxy :: (RubyProxy -> IO a) -> IO a
withRubyProxy action =
    withRoutedStub publicReply $ \public -> withSweeper $ \deadlines -> do
        adapter <- requiredAdapter RubyGems
        manager <- newManager defaultManagerSettings
        env <- newTestMemoryQueue >>= \queue -> newTestEnvWithQueue deadlines queue manager
        rules <- prepare inertRuleDeps [atDefaultPrecedence (AllowIfOlderThan (7 * nominalDay))]
        let deps =
                (serveDepsFor adapter Nothing (loopbackRegistryUrl (stubLocalhostUrl public)) NoMirrorWrite rules (pure now))
                    { pdMountBaseUrl = "http://ecluse.test/rubygems"
                    , pdEgressUrl = Right . loopbackRegistryUrl
                    }
            build configure = proxyApplication RubyGems env (configure deps)
        action (RubyProxy (build id) build (allCaptured public))
  where
    now = UTCTime (fromGregorian 2026 6 20) 0

publicReply :: Captured -> (Status, [Header], LByteString)
publicReply captured
    | capPath captured == "/info/thing" = (status200, [], toLazy infoBytes)
    | capPath captured == "/gems/thing-1.0.0.gem" = (status200, [], toLazy archiveBytes)
    | otherwise = (status404, [], "")

archiveBytes :: ByteString
archiveBytes = "Owned RubyGems archive fixture bytes"

infoBytes :: ByteString
infoBytes = "---\n1.0.0 |created_at:" <> encodeUtf8 (publishedDaysAgo 30) <> ",checksum:" <> encodeUtf8 (hexSha256Of archiveBytes) <> "\n"

rubyServingDriver :: ServingDriver
rubyServingDriver = nativeByteDriver RubyGems (requiredAdapter RubyGems) "/rubygems" "/info/thing" "/info/thing" artifact document observation hexSha256Of
  where
    artifact version = encodeUtf8 ("/gems/thing-" <> version <> ".gem")
    document _ releases = "---\n" <> BS.intercalate "\n" (map releaseRow releases) <> "\n"
    releaseRow release = encodeUtf8 (releaseVersion release <> " |created_at:" <> publishedDaysAgo (releaseAgeDays release) <> if releaseHasIntegrity release then ",checksum:" <> hexSha256Of (releaseBytes release) else "")
    observation = NativeObservation metadata (\_ response -> pure (responseEvidence response [] Map.empty))

metadata :: (Method -> RequestHeaders -> Text -> IO SResponse) -> Method -> SResponse -> IO ServingResponse
metadata artifact method response
    | simpleStatus response /= status200 || method == methodHead = pure (responseEvidence response [] Map.empty)
    | otherwise = do
        rows <- either (fail . toString) pure (referenceInfo (responseBytes method response))
        for_ rows $ \row -> rowPlatform row `shouldBe` "ruby"
        digests <- forM rows $ \row -> do
            actual <- artifact methodGet [] (rowVersion row)
            let checksums = [checksum | ("checksum", checksum) <- rowFields row]
            when (simpleStatus actual == status200) $
                checksums `shouldBe` [hexSha256Of (responseBytes methodGet actual)]
            pure (rowVersion row, checksums)
        pure (responseEvidence response (sort (map rowVersion rows)) (Map.fromList digests))
