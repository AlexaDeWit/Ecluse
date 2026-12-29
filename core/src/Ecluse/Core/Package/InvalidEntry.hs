-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The drop-tracking vocabulary a registry projection records a malformed entry in.

The record reaches an operator log line and an upstream-supplied value can carry a credential,
so 'mkInvalidEntry' is the only builder and the constructor stays hidden. The kinds span every
ecosystem, and the neutral serve diagnostics bucket them through 'dropCountsByKind' rather than
branching on them.
-}
module Ecluse.Core.Package.InvalidEntry (
    -- * A dropped entry
    InvalidEntry (invalidKind, invalidKey, invalidValue, invalidReason),
    mkInvalidEntry,

    -- * Which kind of entry dropped
    InvalidEntryKind (..),
    renderInvalidEntryKind,
    dropCountsByKind,
) where

import Data.Aeson (Value (Array, Object, String))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Vector qualified as V

import Ecluse.Core.Security.Authority (authorityLabel)

{- | A single registry-document entry a projection __dropped__, as malformed or unsupported, rather than failing
the whole document, kept so an operator can see that an upstream served one, and which.
-}
data InvalidEntry = InvalidEntry
    { invalidKind :: InvalidEntryKind
    -- ^ Which kind of document entry the projection dropped.
    , invalidKey :: Text
    {- ^ The key the dropped entry sat under: the raw version string for a version manifest
    or publish time, the tag name for a dist-tag, the file name for an index file.
    An unsupported artifact sits under the raw version it belongs to.
    -}
    , invalidValue :: Value
    {- ^ The __offending value__, with every URL reduced to its authority by 'mkInvalidEntry'.
    Render it at log time, truncating if it is large.
    -}
    , invalidReason :: Text
    -- ^ Why the entry could not be projected (the decode error), for the operator log.
    }
    deriving stock (Eq, Show)

{- | Record a dropped entry, reducing every URL in the key and the value to its authority: an
upstream-supplied artifact location can carry a credential, and this record reaches a log line.
-}
mkInvalidEntry :: InvalidEntryKind -> Text -> Value -> Text -> InvalidEntry
mkInvalidEntry kind key value reason =
    InvalidEntry
        { invalidKind = kind
        , invalidKey = redactUrlText key
        , invalidValue = redactUrls value
        , invalidReason = reason
        }

-- Reduce every URL-shaped string in a decoded value to its authority, walking containers.
redactUrls :: Value -> Value
redactUrls = \case
    String s -> String (redactUrlText s)
    Object o -> Object (KeyMap.map redactUrls o)
    Array xs -> Array (V.map redactUrls xs)
    scalar -> scalar

-- The scheme separator is what makes a string a URL that can carry userinfo, so it is the one
-- shape reduced. Anything else is recorded as the upstream wrote it.
redactUrlText :: Text -> Text
redactUrlText raw
    | "://" `T.isInfixOf` raw = authorityLabel raw
    | otherwise = raw

{- | Which kind of registry-document entry a dropped 'InvalidEntry' came from. A dropped manifest
or index file loses a serve candidate, a dropped tag, time or listing only its own datum.
-}
data InvalidEntryKind
    = -- | A @versions@ entry whose manifest did not project (no @dist@\/@tarball@, an unusable @version@).
      InvalidVersionManifest
    | -- | A @dist-tags@ entry whose target was not a usable version string.
      InvalidDistTag
    | -- | A @time@ entry, keyed by a present version, that was not a decodable instant.
      InvalidPublishTime
    | -- | A Simple-index file entry that did not project (no name or location, an unusable digest).
      InvalidIndexFile
    | -- | A versions-listing entry that was not a usable version string.
      InvalidVersionListing
    | -- | An entry for an artifact this build does not serve. It is keyed by its raw version.
      UnsupportedArtifact
    deriving stock (Eq, Ord, Show)

{- | The operator-facing label for a drop kind. It is the bucket key an operator filters on, so
it is held stable as this text rather than the constructor name.
-}
renderInvalidEntryKind :: InvalidEntryKind -> Text
renderInvalidEntryKind = \case
    InvalidVersionManifest -> "version-manifest"
    InvalidDistTag -> "dist-tag"
    InvalidPublishTime -> "publish-time"
    InvalidIndexFile -> "index-file"
    InvalidVersionListing -> "version-listing"
    UnsupportedArtifact -> "unsupported-artifact"

{- | How many entries dropped under each kind's label. Only the kinds actually seen appear, so
a document's drop profile carries no bucket its ecosystem has no entries for.
-}
dropCountsByKind :: [InvalidEntry] -> Map Text Int
dropCountsByKind entries =
    Map.fromListWith (+) [(renderInvalidEntryKind (invalidKind e), 1) | e <- entries]
