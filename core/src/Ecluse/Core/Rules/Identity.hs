-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The identity an operator writes on @DenyByIdentity@ and @AllowByIdentity@: one package, or one
@package\@version@. An index and an operator can spell one package differently, so a match compares
the ecosystem's canonical spellings.
-}
module Ecluse.Core.Rules.Identity (
    splitIdentity,
    identityMatcher,
) where

import Prelude hiding (universe)

import Data.List (lookup)
import Data.Text qualified as T
import Data.Text.Short qualified as TS
import Data.Universe.Class (Universe (universe))

import Ecluse.Core.Ecosystem (Ecosystem (PyPI))
import Ecluse.Core.Package (PackageName, canonicalise, pkgCanonical, pkgEcosystem)
import Ecluse.Core.Version (Version, canonicalPep440, renderVersion)

{- | The package name, and the version where one is written. A scoped npm name leads with an @\@@ of
its own, so the split is at the last one, and a name's leading @\@@ never starts a version.
-}
splitIdentity :: Text -> (Text, Maybe Text)
splitIdentity ident = case T.breakOnEnd "@" ident of
    (upToAt, version) | Just name <- T.stripSuffix "@" upToAt, not (T.null name) -> (name, Just version)
    _ -> (ident, Nothing)

-- | Whether a version is the identity. Apply it to the identity once, so each ecosystem's name key is worked out once.
identityMatcher :: Text -> PackageName -> Version -> Bool
identityMatcher ident = \name version ->
    lookup (pkgEcosystem name) nameKeys == Just (pkgCanonical name)
        && maybe True (sameRelease (pkgEcosystem name) (renderVersion version)) rawVersion
  where
    (rawName, rawVersion) = splitIdentity ident
    nameKeys = [(eco, TS.fromText (canonicalise eco rawName)) | eco <- universe]

-- PyPI reads every PEP 440 spelling of a version as one release. Elsewhere each spelling can be a release of its own.
sameRelease :: Ecosystem -> Text -> Text -> Bool
sameRelease eco found wanted = found == wanted || (eco == PyPI && canonical found == canonical wanted)
  where
    canonical raw = maybe raw renderVersion (canonicalPep440 raw)
