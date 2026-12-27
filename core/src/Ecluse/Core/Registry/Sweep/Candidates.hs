-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Select names covered by advisories or explicit identity denies.
Other policy changes require a full store walk.
-}
module Ecluse.Core.Registry.Sweep.Candidates (
    CandidateSet,
    candidateSet,
    identityDenyNames,
    inCandidates,
) where

import Data.Set qualified as Set

import Ecluse.Core.Cve (CveLookup (cveCoveredNames))
import Ecluse.Core.Package (PackageName)
import Ecluse.Core.Registry.Adapter.Capability (ProjectName)
import Ecluse.Core.Rules.Identity (identityNameKey, splitIdentity)
import Ecluse.Core.Rules.Types (Rule (DenyByIdentity))

{- | Canonical names let the artifact and store use different display spellings.
The ecosystem parser preserves their shared identity. A denied name is held by the key the rule compares.
-}
data CandidateSet = CandidateSet {covered :: Set PackageName, denied :: Set Text}
    deriving stock (Eq, Show)

{- | Every name a pinned lookup covers, plus the identity-denied names.
Later rule evaluations acquire their own lookups and can use a newer generation.
-}
candidateSet :: ProjectName -> [Rule] -> Maybe CveLookup -> IO CandidateSet
candidateSet project rules mLookup = do
    advised <- maybe (pure []) cveCoveredNames mLookup
    pure
        CandidateSet
            { covered = Set.fromList (mapMaybe project advised)
            , denied = Set.fromList (map identityNameKey (identityDenyNames project rules))
            }

-- | The package names a rule set's identity denies pin, whether a deny spells @name@ or @name\@version@.
identityDenyNames :: ProjectName -> [Rule] -> [PackageName]
identityDenyNames project rules = mapMaybe (project . fst . splitIdentity) [ident | DenyByIdentity ident <- rules]

-- | Whether a name the store listed is one this cycle decides.
inCandidates :: CandidateSet -> PackageName -> Bool
inCandidates candidates name = Set.member name (covered candidates) || Set.member (identityNameKey name) (denied candidates)
