-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | npm wire types shared by tree decoding and typed extraction during packing.
module Ecluse.Core.Registry.Npm.Wire (
    -- * The @dist@ object
    Dist (..),
    distFields,
    distFromFields,

    -- * Per-version manifest
    VersionManifest (..),
    availability,
) where

import Data.Aeson (
    FromJSON (parseJSON),
    Value (Bool, String),
    withObject,
    (.!=),
    (.:),
    (.:?),
 )

import Ecluse.Core.Json.Lenient (lenientOptional)
import Ecluse.Core.Package (Availability (Available, Deprecated))
import Ecluse.Core.Registry.Npm.DependencySource (ExternalDependency, externalDependencyOf)

-- | Artifact coordinates and digests that serving and mirroring preserve.
data Dist = Dist
    { distTarball :: Text
    -- ^ Absolute URL of the @.tgz@ artifact. Always present.
    , distShasum :: Maybe Text
    -- ^ The tarball's SHA-1, hex-encoded (legacy integrity).
    , distIntegrity :: Maybe Text
    -- ^ The Subresource-Integrity string (@"sha512-..."@), preferred over the shasum.
    , distUnpackedSize :: Maybe Int
    -- ^ Advisory bytes. Fractional, huge or wrong-typed values read as 'Nothing'.
    }
    deriving stock (Eq, Ord, Show)

-- | The @dist@ members the 'Dist' parser reads.
distFields :: [Text]
distFields = ["tarball", "shasum", "integrity", "unpackedSize"]

instance FromJSON Dist where
    parseJSON = withObject "Dist" $ \o ->
        distFromFields (o .: "tarball") (o .:? "shasum") (o .:? "integrity") (lenientOptional o "unpackedSize")

-- | Join the required tarball, validated digests and lenient size in either read representation.
distFromFields :: (Applicative f) => f Text -> f (Maybe Text) -> f (Maybe Text) -> f (Maybe Int) -> f Dist
distFromFields tarball shasum integrity size = Dist <$> tarball <*> shasum <*> integrity <*> size
{-# INLINE distFromFields #-}

-- | A release's policy inputs. Maintainers stay outside the typed facts, and dependency maps keep one external dependency.
data VersionManifest = VersionManifest
    { vmName :: Text
    -- ^ The package name as sent, possibly scoped (@"\@scope\/name"@).
    , vmVersion :: Text
    -- ^ The exact version string, kept opaque at this layer.
    , vmDist :: Dist
    , vmAvailability :: Availability
    -- ^ 'Deprecated' when @deprecated@ is a nonempty string or @true@, else 'Available'.
    , vmHasInstallScript :: Maybe Bool
    -- ^ Abbreviated form only. 'Nothing' in the full form, where 'vmScripts' carries it.
    , vmScripts :: Map Text Text
    -- ^ The @scripts@ map, lifecycle name to command, empty when absent.
    , vmExternalDependency :: Maybe ExternalDependency
    -- ^ The installable dependency a client would fetch from outside the registry, read as 'externalDependencyOf' reads it.
    }
    deriving stock (Eq, Show)

instance FromJSON VersionManifest where
    parseJSON = withObject "VersionManifest" $ \o ->
        VersionManifest
            <$> o .: "name"
            <*> o .: "version"
            <*> o .: "dist"
            <*> (availability <$> o .:? "deprecated")
            <*> o .:? "hasInstallScript"
            <*> o .:? "scripts" .!= mempty
            <*> pure (externalDependencyOf o)

-- | Only a nonempty string or @true@ declares deprecation. Other values remain available.
availability :: Maybe Value -> Availability
availability = \case
    Just (String "") -> Available
    Just (String _) -> Deprecated
    Just (Bool True) -> Deprecated
    _ -> Available
