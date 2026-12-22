-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The Dredger's public reads as the composition builds them: opened only for a mount that opted
its availability denies into revocation, anonymous, and under the public registry's cooldown.
-}
module Ecluse.Composition.UpstreamSpec (spec) where

import Data.Aeson (encode, (.=))
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (getCurrentTime)
import Network.HTTP.Types (status200, status404, status429, status503)
import Test.Hspec

import Ecluse.Composition.Support (expectConfig, overrideEnv, publicGateEnv)
import Ecluse.Composition.Types (RegistryRole (MirrorPruner))
import Ecluse.Composition.Upstream (UpstreamReads, newUpstreamReads, upstreamEvidenceFor)
import Ecluse.Composition.Validate (ValidatedPlan (vpMounts), VettedMount (vmEcosystem, vmMount), vetBoot)
import Ecluse.Composition.Vet (runVet)
import Ecluse.Config (Mount (mountRegistries), MountRegistries (regPublicUpstream))
import Ecluse.Core.Deadline (newDeadlines)
import Ecluse.Core.Ecosystem (Ecosystem (Npm, RubyGems))
import Ecluse.Core.Package (Availability (Deprecated, Yanked), PackageInfo (infoVersions), mkPackageName)
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamEvidence (ueOpen), UpstreamFacts (UpstreamAbsent, UpstreamCurrent, UpstreamUnasked, UpstreamUnread), UpstreamWalk (uwRead, uwUnread, uwVisits), upstreamAvailability)
import Ecluse.Core.Rules.Types (Fact (Known, Unread))
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Security.Limits (defaultLimits)
import Ecluse.Core.Version (mkVersion)
import Ecluse.Runtime.Telemetry.Reporters (newDeferredMetrics)
import Ecluse.Test.Log (newTestLogEnv)
import Ecluse.Test.Package (npmVersion, unscopedNpm)
import Ecluse.Test.Port (passthroughTracingPort)
import Ecluse.Test.Registry.Npm (VersionSpec (vsExtraPairs, vsIntegrity), packumentValue, versionSpec, versionValue)
import Ecluse.Test.Stub (Captured (capPath), Stub, allCaptured, headerValue, stubBaseUrl, withRoutedStubIO)

spec :: Spec
spec = describe "the Dredger's public reads" $ do
    it "opens no public read for an availability deny limited to admission" $ do
        mount <- npmMount "[\"admission\"]"
        reads' <- readsFor
        isJust <$> upstreamEvidenceFor reads' mount `shouldReturn` False

    it "reads the current flag anonymously for an opted-in mount, once per package" $
        withRoutedStubIO registry $ \stub -> do
            evidence <- evidenceAgainst stub
            facts <- readingOne evidence (unscopedNpm "left-pad")
            case facts of
                UpstreamCurrent info -> do
                    Map.keys (infoVersions info) `shouldBe` ["1.0.0"]
                    upstreamAvailability (UpstreamCurrent info) (npmVersion "1.0.0") `shouldBe` Known Deprecated
                _ -> expectationFailure "expected the served document"
            captured <- allCaptured stub
            map capPath captured `shouldBe` ["/left-pad"]
            map (headerValue "Authorization") captured `shouldBe` [Nothing]

    it "takes a 404 as absence" $
        withRoutedStubIO registry $ \stub -> do
            evidence <- evidenceAgainst stub
            facts <- readingOne evidence (unscopedNpm "gone")
            case facts of
                UpstreamAbsent -> pass
                _ -> expectationFailure "expected absence"

    it "stops asking after a refusal the wait did not clear, and honours the cooldown" $
        withRoutedStubIO registry $ \stub -> do
            walk <- ueOpen =<< evidenceAgainst stub
            first' <- uwRead walk (unscopedNpm "busy")
            second' <- uwRead walk (unscopedNpm "left-pad")
            case (first', second') of
                (UpstreamUnread _, UpstreamUnasked) -> pass
                _ -> expectationFailure "expected one unread answer, then no question"
            map capPath <$> allCaptured stub `shouldReturn` ["/busy"]

    it "reads a RubyGems mount's yanks from the public list, then only the listed gem's own document" $
        withRoutedStubIO gemIndex $ \stub -> do
            mount <- gemMount
            walk <- ueOpen =<< evidenceOver mount stub
            map (uwVisits walk . gem) ["rake", "rack"] `shouldBe` [True, False]
            facts <- uwRead walk (gem "rake")
            _ <- uwRead walk (gem "rack")
            map (upstreamAvailability facts . mkVersion RubyGems) ["13.0.5", "13.0.6"] `shouldBe` [Known Yanked, Unread]
            captured <- allCaptured stub
            map capPath captured `shouldBe` ["/versions", "/info/rake"]
            map (headerValue "Authorization") captured `shouldBe` [Nothing, Nothing]

    it "gives a RubyGems mount no evidence when the public list is refused" $
        withRoutedStubIO (const (pure (status503, [], "down"))) $ \stub -> do
            mount <- gemMount
            walk <- ueOpen =<< evidenceOver mount stub
            uwVisits walk (gem "rake") `shouldBe` False
            uwUnread walk `shouldBe` Just "the public registry answered HTTP 503"
  where
    gem = mkPackageName RubyGems Nothing
    gemIndex captured = pure $ case capPath captured of
        "/versions" -> (status200, [("Content-Type", "text/plain")], "created_at: 2026-12-01T00:00:04Z\n---\nrack 3.1.0 \nrake 13.0.5,13.0.6 \nrake -13.0.5 \n")
        "/info/rake" -> (status200, [("Content-Type", "text/plain")], "---\n13.0.6 |checksum:" <> encodeUtf8 (T.replicate 64 "a") <> "\n")
        _ -> (status404, [], "")
    readingOne evidence name = ueOpen evidence >>= \walk -> uwRead walk name
    registry captured = pure $ case capPath captured of
        "/left-pad" -> (status200, [("Content-Type", "application/json")], encode (deprecatedPackument (decodeUtf8 (fromMaybe "localhost" (headerValue "Host" captured)))))
        "/busy" -> (status429, [("Retry-After", "600")], "slow down")
        _ -> (status404, [], "{\"error\":\"Not found\"}")
    deprecatedPackument host =
        packumentValue
            "left-pad"
            "1.0.0"
            [("1.0.0", versionValue (versionSpec "left-pad" "1.0.0" ("http://" <> host <> "/left-pad/-/left-pad-1.0.0.tgz")){vsIntegrity = Just "sha512-AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA==", vsExtraPairs = ["deprecated" .= ("use something else" :: Text)]})]
            ["1.0.0" .= ("2020-01-01T00:00:00.000Z" :: Text)]
            []

-- The npm mount of a Dredger whose deprecation deny states the given phases.
npmMount :: String -> IO VettedMount
npmMount appliesTo = vettedMount Npm (overrideEnv "ECLUSE_MOUNTS__NPM__RULES" ("{\"deprecated\":{\"type\":\"DenyIfDeprecated\",\"appliesTo\":" <> appliesTo <> "}}") publicGateEnv)

-- The RubyGems mount of a Dredger whose yank deny reaches stored copies.
gemMount :: IO VettedMount
gemMount =
    vettedMount RubyGems $
        overrideEnv "ECLUSE_MOUNTS__RUBYGEMS__RULES" "{\"yanked\":{\"type\":\"DenyIfYanked\",\"appliesTo\":[\"admission\",\"revocation\"]}}" (overrideEnv "ECLUSE_MOUNTS__RUBYGEMS__ENABLED" "true" publicGateEnv)

vettedMount :: Ecosystem -> [(String, String)] -> IO VettedMount
vettedMount eco env = do
    config <- expectConfig env Nothing
    plan <- either (\errs -> fail ("boot vetting refused: " <> show errs)) pure (snd (runVet MirrorPruner (vetBoot config)))
    maybe (fail ("no " <> show eco <> " mount")) pure (find ((== eco) . vmEcosystem) (vpMounts plan))

readsFor :: IO UpstreamReads
readsFor = do
    logEnv <- newTestLogEnv
    deadlines <- newDeadlines
    deferred <- newDeferredMetrics getCurrentTime
    newUpstreamReads logEnv passthroughTracingPort deadlines (const pass) 86400 "ecluse-test" deferred defaultLimits

-- An opted-in npm mount whose public upstream is the stub.
evidenceAgainst :: Stub -> IO UpstreamEvidence
evidenceAgainst stub = npmMount "[\"admission\",\"revocation\"]" >>= (`evidenceOver` stub)

-- An opted-in mount's evidence, its public upstream pointed at the stub.
evidenceOver :: VettedMount -> Stub -> IO UpstreamEvidence
evidenceOver mount stub = do
    reads' <- readsFor
    let registries = mountRegistries (vmMount mount)
        pointed = mount{vmMount = (vmMount mount){mountRegistries = registries{regPublicUpstream = loopbackRegistryUrl (stubBaseUrl stub)}}}
    maybe (fail "expected an opted-in mount to open public reads") pure =<< upstreamEvidenceFor reads' pointed
