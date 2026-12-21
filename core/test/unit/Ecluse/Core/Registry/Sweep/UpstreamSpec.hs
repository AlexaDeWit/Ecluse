-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | How one public read becomes availability evidence for the Dredger.
Only a document the registry served carries a flag. Every failure leaves the flag unread.
-}
module Ecluse.Core.Registry.Sweep.UpstreamSpec (spec) where

import Test.Hspec

import Ecluse.Core.Fault (RetryAfter (RetryAfter))
import Ecluse.Core.Package (Availability (Available, Yanked), PackageDetails (pkgAvailability), PackageInfo (infoVersions))
import Ecluse.Core.Registry (FetchFault (FetchCooldown))
import Ecluse.Core.Registry.Metadata (Manifest (manifestInfo), MetadataError (..))
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamFacts (UpstreamAbsent, UpstreamCurrent, UpstreamUnread), readsUpstreamAvailability, upstreamAvailability, upstreamFacts)
import Ecluse.Core.Rules.Types (DenyIfCveParams (DenyIfCveParams), Fact (Known, Unread), FailureAlignment (FailDeny), Rule (DenyByIdentity, DenyIfCve, DenyIfDeprecated, DenyIfYanked))
import Ecluse.Test.Package (leftPadName, npmVersion, sampleManifest)

spec :: Spec
spec = do
    describe "upstreamFacts" $ do
        it "takes a served document as current evidence" $
            case upstreamFacts (Right yankedManifest) of
                UpstreamCurrent _ -> pass
                other -> expectationFailure ("expected current evidence, got " <> describeFacts other)

        it "takes a 404 as absence, never as a yank" $
            case upstreamFacts (Left MetadataAbsent) of
                UpstreamAbsent -> pass
                other -> expectationFailure ("expected absence, got " <> describeFacts other)

        for_ [MetadataHttpFailure 503 Nothing, MetadataAuthorisationFailure 403, MetadataUndecodable, MetadataFetch (FetchCooldown (RetryAfter 30)), MetadataNameMismatch "other"] $ \failure ->
            it ("takes " <> show failure <> " as an unread answer") $
                case upstreamFacts (Left failure) of
                    UpstreamUnread _ -> pass
                    other -> expectationFailure ("expected an unread answer, got " <> describeFacts other)

    describe "upstreamAvailability" $ do
        it "reads the flag the registry serves for the version" $
            upstreamAvailability (UpstreamCurrent (manifestInfo yankedManifest)) (npmVersion "1.0.0") `shouldBe` Known Yanked

        it "reads an available flag as a known fact, so the yank deny can decline" $
            upstreamAvailability (UpstreamCurrent (manifestInfo (sampleManifest leftPadName [npmVersion "1.0.0"]))) (npmVersion "1.0.0") `shouldBe` Known Available

        it "leaves a version the registry no longer lists unread" $
            upstreamAvailability (UpstreamCurrent (manifestInfo yankedManifest)) (npmVersion "2.0.0") `shouldBe` Unread

        for_ [UpstreamAbsent, UpstreamUnread "connection reset"] $ \facts ->
            it ("leaves every version unread after " <> describeFacts facts) $
                upstreamAvailability facts (npmVersion "1.0.0") `shouldBe` Unread

    describe "readsUpstreamAvailability" $ do
        it "opens the public read for either availability deny" $ do
            readsUpstreamAvailability [DenyByIdentity "left-pad", DenyIfYanked] `shouldBe` True
            readsUpstreamAvailability [DenyIfDeprecated] `shouldBe` True

        it "opens nothing for any other rule" $
            readsUpstreamAvailability [DenyByIdentity "left-pad", DenyIfCve (DenyIfCveParams 7.0 FailDeny)] `shouldBe` False
  where
    yankedManifest =
        let manifest = sampleManifest leftPadName [npmVersion "1.0.0"]
            info = manifestInfo manifest
         in manifest{manifestInfo = info{infoVersions = fmap (\details -> details{pkgAvailability = Yanked}) (infoVersions info)}}

describeFacts :: UpstreamFacts -> String
describeFacts = \case
    UpstreamCurrent _ -> "current evidence"
    UpstreamAbsent -> "absence"
    UpstreamUnread why -> "an unread answer (" <> toString why <> ")"
