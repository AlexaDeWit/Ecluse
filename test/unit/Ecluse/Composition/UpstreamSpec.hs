-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The Dredger's public reads as the composition builds them: opened only for a mount that opted
its availability denies into revocation, anonymous, and under the public registry's cooldown.
-}
module Ecluse.Composition.UpstreamSpec (spec) where

import Data.Aeson (encode, (.=))
import Data.Map.Strict qualified as Map
import Data.Time (getCurrentTime)
import Network.HTTP.Types (status200, status404, status429)
import Test.Hspec

import Ecluse.Composition.Support (expectConfig, overrideEnv, publicGateEnv)
import Ecluse.Composition.Types (RegistryRole (MirrorPruner))
import Ecluse.Composition.Upstream (UpstreamReads, newUpstreamReads, upstreamEvidenceFor)
import Ecluse.Composition.Validate (ValidatedPlan (vpMounts), VettedMount (vmMount), vetBoot)
import Ecluse.Composition.Vet (runVet)
import Ecluse.Config (Mount (mountRegistries), MountRegistries (regPublicUpstream))
import Ecluse.Core.Deadline (newDeadlines)
import Ecluse.Core.Package (Availability (Deprecated), PackageInfo (infoVersions))
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamEvidence (ueRead), UpstreamFacts (UpstreamAbsent, UpstreamCurrent, UpstreamUnread), upstreamAvailability)
import Ecluse.Core.Rules.Types (Fact (Known))
import Ecluse.Core.Security.Egress.DevHttp (loopbackRegistryUrl)
import Ecluse.Core.Security.Limits (defaultLimits)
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
        isJust (upstreamEvidenceFor reads' mount) `shouldBe` False

    it "reads the current flag anonymously for an opted-in mount, once per package" $
        withRoutedStubIO registry $ \stub -> do
            evidence <- evidenceAgainst stub
            facts <- ueRead evidence (unscopedNpm "left-pad")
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
            facts <- ueRead evidence (unscopedNpm "gone")
            case facts of
                UpstreamAbsent -> pass
                _ -> expectationFailure "expected absence"

    it "takes a refusal as unread, then honours the cooldown without asking again" $
        withRoutedStubIO registry $ \stub -> do
            evidence <- evidenceAgainst stub
            first' <- ueRead evidence (unscopedNpm "busy")
            second' <- ueRead evidence (unscopedNpm "left-pad")
            for_ [first', second'] $ \case
                UpstreamUnread _ -> pass
                _ -> expectationFailure "expected an unread answer"
            map capPath <$> allCaptured stub `shouldReturn` ["/busy"]
  where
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
npmMount appliesTo = do
    config <- expectConfig (overrideEnv "ECLUSE_MOUNTS__NPM__RULES" ("{\"deprecated\":{\"type\":\"DenyIfDeprecated\",\"appliesTo\":" <> appliesTo <> "}}") publicGateEnv) Nothing
    plan <- either (\errs -> fail ("boot vetting refused: " <> show errs)) pure (snd (runVet MirrorPruner (vetBoot config)))
    maybe (fail "no npm mount") pure (listToMaybe (vpMounts plan))

readsFor :: IO UpstreamReads
readsFor = do
    logEnv <- newTestLogEnv
    deadlines <- newDeadlines
    deferred <- newDeferredMetrics getCurrentTime
    newUpstreamReads logEnv passthroughTracingPort deadlines "ecluse-test" deferred defaultLimits

-- An opted-in npm mount whose public upstream is the stub.
evidenceAgainst :: Stub -> IO UpstreamEvidence
evidenceAgainst stub = do
    mount <- npmMount "[\"admission\",\"revocation\"]"
    reads' <- readsFor
    let registries = mountRegistries (vmMount mount)
        pointed = mount{vmMount = (vmMount mount){mountRegistries = registries{regPublicUpstream = loopbackRegistryUrl (stubBaseUrl stub)}}}
    maybe (fail "expected an opted-in mount to open public reads") pure (upstreamEvidenceFor reads' pointed)
