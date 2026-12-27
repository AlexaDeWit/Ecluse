-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Candidate selection across advisory and operator identities.
Selected names must also match the shared policy query.
-}
module Ecluse.Core.Registry.Sweep.CandidatesSpec (spec) where

import Data.Time (UTCTime (UTCTime), fromGregorian)
import Test.Hspec

import Ecluse.Core.Cve (AdvisoryRange (..), CveLookup)
import Ecluse.Core.Cve.Types (DbEtag (DbEtag))
import Ecluse.Core.Ecosystem (Ecosystem (Cargo, PyPI))
import Ecluse.Core.Osv.Types (UpperBound (FixedBefore))
import Ecluse.Core.Package (PackageName, mkPackageName)
import Ecluse.Core.Registry.Adapter (adapterProjectName)
import Ecluse.Core.Registry.Adapter.Capability (ProjectName)
import Ecluse.Core.Registry.Cargo.Adapter (cargoAdapter)
import Ecluse.Core.Registry.Cargo.Metadata (cargoChargeFactors)
import Ecluse.Core.Registry.Npm.Adapter (npmAdapter)
import Ecluse.Core.Registry.PyPI.Adapter (pypiAdapter)
import Ecluse.Core.Registry.Sweep.Candidates (candidateSet, identityDenyNames, inCandidates)
import Ecluse.Core.Rules.Types (
    AdvisoryScore (Cvss),
    DenyIfCveParams (DenyIfCveParams, dicMinCvss, dicOnUnavailable),
    EvalContext (EvalContext),
    FailureAlignment (FailDeny),
    Reason (AffectedBy),
    Rule (AllowByIdentity, DenyByIdentity, DenyIfCve, DenyInstallTimeExecution),
    RuleVerdict (Deny),
    completeEvidence,
    mkAdvisoryIds,
 )
import Ecluse.Test.Cve (fakeCveLookup)
import Ecluse.Test.Package (sampleDetails, scopedNpm, unscopedNpm, v1_0_0)
import Ecluse.Test.Rules (evalRule, servingRuleDeps)

spec :: Spec
spec = do
    identitySpec
    intersectionSpec

{- An identity deny spells a name, or a name and a version joined by @. A scoped npm name leads
with an @ of its own, so the split has to be at the last one and never the first. -}
identitySpec :: Spec
identitySpec = describe "identityDenyNames" $ do
    it "reads a bare name whole" $
        denied [DenyByIdentity "left-pad"] `shouldBe` [unscopedNpm "left-pad"]

    it "drops the version from a name@version deny" $
        denied [DenyByIdentity "left-pad@1.3.0"] `shouldBe` [unscopedNpm "left-pad"]

    it "splits a scoped name at the last @, keeping the namespace" $
        denied [DenyByIdentity "@babel/core@7.0.0"] `shouldBe` [scopedNpm "babel" "core"]

    it "reads a bare scoped name whole, because its only @ leads it" $
        denied [DenyByIdentity "@babel/core"] `shouldBe` [scopedNpm "babel" "core"]

    it "reads no name from a deny the ecosystem's grammar refuses" $
        denied [DenyByIdentity "NOT A NAME@1.0.0"] `shouldBe` []

    it "reads only the denies, never an allow or a rule that names no identity" $
        denied [AllowByIdentity "left-pad", DenyInstallTimeExecution] `shouldBe` []

-- Advisory keys and store display names must denote the same package identity.
intersectionSpec :: Spec
intersectionSpec = describe "candidateSet" $ do
    it "selects Flask_Thing and obtains a shared denial from its flask-thing advisory" $ do
        let name = mkPackageName PyPI Nothing "Flask_Thing"
            cve = coveringLookup ["flask-thing"]
            deps = servingRuleDeps (DbEtag "etag-1") cve
            ctx = EvalContext (UTCTime (fromGregorian 2026 1 1) 0) Nothing
        candidates <- candidateSet (adapterProjectName pypiAdapter) [] (Just cve)
        inCandidates candidates name `shouldBe` True
        evalRule deps ctx advisoryRule (completeEvidence (sampleDetails name v1_0_0))
            `shouldReturn` Deny (Just (DbEtag "etag-1")) (AffectedBy Cvss 7.0 (mkAdvisoryIds ("CVE-2026-0001" :| [])))

    it "carries every name the loaded generation covers" $ do
        candidates <- candidateSet project [] (Just (coveringLookup ["left-pad", "@babel/core"]))
        map (inCandidates candidates) [unscopedNpm "left-pad", scopedNpm "babel" "core"] `shouldBe` [True, True]

    it "carries a name no advisory covers only when a deny pins it" $ do
        candidates <- candidateSet project [DenyByIdentity "lodash@4.17.0"] (Just (coveringLookup ["left-pad"]))
        map (inCandidates candidates) [unscopedNpm "lodash", unscopedNpm "underscore"] `shouldBe` [True, False]

    it "carries a crate whose deny swaps its hyphen and underscore, as the rule matches it" $ do
        candidates <- candidateSet (adapterProjectName (cargoAdapter cargoChargeFactors)) [DenyByIdentity "Serde-JSON@1.0.0"] Nothing
        map (inCandidates candidates . mkPackageName Cargo Nothing) ["serde_json", "serde"] `shouldBe` [True, False]

    it "intersects a differently spelled advisory name, because both sides are canonicalised" $ do
        -- OSV records a scoped name inline and a store lists it the same way, but the parser is
        -- what makes the two one value, so a spelling difference cannot miss a hit.
        candidates <- candidateSet project [] (Just (coveringLookup ["@babel/core"]))
        inCandidates candidates (scopedNpm "babel" "core") `shouldBe` True

    it "reads no name from an advisory spelling the ecosystem's grammar refuses" $ do
        candidates <- candidateSet project [] (Just (coveringLookup ["NOT A NAME"]))
        inCandidates candidates (unscopedNpm "left-pad") `shouldBe` False

    it "sweeps the identity half alone when no generation is loaded" $ do
        -- The advisory half is empty and the identity half still sweeps, so an unavailable
        -- database narrows the cycle rather than stopping it.
        candidates <- candidateSet project [DenyByIdentity "left-pad", advisoryRule] Nothing
        map (inCandidates candidates) [unscopedNpm "left-pad", unscopedNpm "lodash"] `shouldBe` [True, False]

denied :: [Rule] -> [PackageName]
denied = identityDenyNames project

project :: ProjectName
project = adapterProjectName npmAdapter

-- A lookup whose generation covers exactly the given names.
coveringLookup :: [Text] -> CveLookup
coveringLookup names = fakeCveLookup [(name, range) | name <- names]
  where
    range =
        AdvisoryRange
            { arCveId = "CVE-2026-0001"
            , arSeverity = Just 9.8
            , arIntroduced = Nothing
            , arUpperBound = FixedBefore "2.0.0"
            , arEpss = Nothing
            }

advisoryRule :: Rule
advisoryRule = DenyIfCve DenyIfCveParams{dicMinCvss = 7, dicOnUnavailable = FailDeny}
