-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The public registry's current word on a stored package's yanks and deprecations. Only a mount
that opted an availability deny into revocation reads it. It decides nothing itself: it replaces
the stored availability flag, and an answer that is missing or unread leaves that flag unread, so
the availability denies cannot decide on it.
-}
module Ecluse.Core.Registry.Sweep.Upstream (
    UpstreamEvidence (..),
    UpstreamFacts (..),
    readsUpstreamAvailability,
    availabilityRuleNames,
    upstreamFacts,
    upstreamAvailability,
    renderUpstreamGap,
) where

import Ecluse.Core.Fault (renderTransportFault)
import Ecluse.Core.Package (Availability, PackageDetails (pkgAvailability), PackageInfo, PackageName)
import Ecluse.Core.Registry (FetchFault (FetchBoundExceeded, FetchCooldown, FetchTransport, FetchUrlUnformable))
import Ecluse.Core.Registry.Metadata (Manifest (manifestInfo), MetadataError (..))
import Ecluse.Core.Rules.Types (Fact (Known, Unread), Rule (DenyIfDeprecated, DenyIfYanked), ruleName)
import Ecluse.Core.Server.Metadata (selectVersion)
import Ecluse.Core.Version (Version)

-- | The one public read an opted-in mount makes for each stored package a cycle decides.
newtype UpstreamEvidence = UpstreamEvidence
    { ueRead :: PackageName -> IO UpstreamFacts
    }

-- | Whether a mount's revocation rules decide on availability, which only the public registry keeps current.
readsUpstreamAvailability :: [Rule] -> Bool
readsUpstreamAvailability = any ((`elem` availabilityRuleNames) . ruleName)

-- | The names the two availability denies prepare under, so a sweep can set them aside for one version.
availabilityRuleNames :: [Text]
availabilityRuleNames = map ruleName [DenyIfYanked, DenyIfDeprecated]

-- | What the public registry said about one package this cycle.
data UpstreamFacts
    = -- | The registry served its document. A version it no longer lists has no flag in it.
      UpstreamCurrent PackageInfo
    | -- | The registry answered 404 for the package. Absence is not a yank, so it decides nothing.
      UpstreamAbsent
    | -- | The read failed, and why, as an operator reads it. A failure is not a yank either.
      UpstreamUnread Text

-- | Classify one public read. Only a served document carries evidence.
upstreamFacts :: Either MetadataError Manifest -> UpstreamFacts
upstreamFacts = \case
    Right manifest -> UpstreamCurrent (manifestInfo manifest)
    Left MetadataAbsent -> UpstreamAbsent
    Left failure -> UpstreamUnread (describe failure)
  where
    describe = \case
        MetadataAbsent -> "the public registry has no such package (HTTP 404)"
        MetadataAuthorisationFailure code -> "the public registry refused the read with HTTP " <> show code
        MetadataHttpFailure code _ -> "the public registry answered HTTP " <> show code
        MetadataFetch fault -> fetchFault fault
        MetadataBoundExceeded _ -> "the public document crossed a structural bound"
        MetadataUndecodable -> "the public document did not decode"
        MetadataNameMismatch named -> "the public document named another package, " <> named
    fetchFault = \case
        FetchUrlUnformable _ -> "the public request could not be formed"
        FetchBoundExceeded _ -> "the public document crossed the response-size bound"
        FetchTransport fault -> "the public read failed: " <> renderTransportFault fault
        FetchCooldown _ -> "the public registry is cooling down after a refusal"

{- | The version's flag as the public registry states it now. The version the registry no longer
lists, and every package it did not answer for, leave the flag unread.
-}
upstreamAvailability :: UpstreamFacts -> Version -> Fact Availability
upstreamAvailability facts version = case facts of
    UpstreamCurrent info -> maybe Unread (Known . pkgAvailability) (selectVersion version info)
    UpstreamAbsent -> Unread
    UpstreamUnread _ -> Unread

-- | Why a package's availability denies could not decide this cycle, or 'Nothing' when they could.
renderUpstreamGap :: UpstreamFacts -> Maybe Text
renderUpstreamGap = \case
    UpstreamCurrent _ -> Nothing
    UpstreamAbsent -> Just "the public registry has no such package (HTTP 404)"
    UpstreamUnread why -> Just why
