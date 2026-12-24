-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | A mount's configured upstreams, and the tarball-host gate and request bases derived from them,
as one opaque cluster with a private constructor.

The 'Ecluse.Core.Security.TarballHostGate' and each upstream's 'BaseRequest' are derived once per
mount, so a request under an upstream appends its path to that parse. A gate that disagreed with
the URLs would authorise the wrong authorities, so 'mountUpstreams' is the only builder and neither
the constructor nor the selectors are exported: an @upstreams{...}@ update alone would break the set.
-}
module Ecluse.Core.Server.Upstream (
    -- * Mirror serve plan
    MirrorServePlan (..),

    -- * The upstream cluster
    MountUpstreams,
    mountUpstreams,
    withPrivateFileStore,
    upstreamPrivateFileStore,
    upstreamPrivateBaseUrl,
    upstreamPublicBaseUrl,
    upstreamPrivateBase,
    upstreamPublicBase,
    upstreamMirror,
    upstreamTarballHostGate,
) where

import Ecluse.Core.Registry.Request (BaseRequest, baseRequestUrl, mkBaseRequest)
import Ecluse.Core.Security (AllowedHostPorts, TarballHostGate, ecosystemArtifactAuthorities, tarballHostGate)
import Ecluse.Core.Security.Egress (RegistryUrl, registryUrlText)

{- | Whether an admitted public artifact is enqueued for the demand-driven mirror, and where that
write lands. A serve-only mount opens no producer span and emits no enqueue metric.
-}
data MirrorServePlan
    = {- | Enqueue admitted public artifacts for publication to this mirror-target endpoint. The
      worker resolves its publish capability from the same configuration.
      -}
      MirrorOnAdmit RegistryUrl
    | -- | Serve-only: admitted public artifacts stream to the client and are mirrored nowhere.
      NoMirrorWrite
    deriving stock (Eq, Show)

{- | A mount's three configured upstreams and the tarball-host gate and request bases they derive.
Exported __abstract__, so the carried gate and bases always derive from the carried URLs.
-}
data MountUpstreams = MountUpstreams
    { muPrivateBase :: Maybe BaseRequest
    , muPublicBase :: BaseRequest
    , muMirror :: MirrorServePlan
    , muTarballHostGate :: TarballHostGate
    , muPrivateFileStore :: Maybe AllowedHostPorts
    }
    deriving stock (Eq, Show)

{- | Bind a mount's upstreams. This is the only caller of 'Ecluse.Core.Security.tarballHostGate'
outside that gate's own specs, so the allowlist and the reference authorities have one derivation.
-}
mountUpstreams :: [Text] -> Maybe RegistryUrl -> RegistryUrl -> MirrorServePlan -> MountUpstreams
mountUpstreams ecosystemHostUrls privateBaseUrl publicBaseUrl mirror =
    MountUpstreams
        { muPrivateBase = mkBaseRequest <$> privateBaseUrl
        , muPublicBase = mkBaseRequest publicBaseUrl
        , muMirror = mirror
        , -- The gate reasons over authorities, so it takes the URLs as text.
          muTarballHostGate =
            tarballHostGate
                ecosystemHostUrls
                (registryUrlText <$> privateBaseUrl)
                (registryUrlText publicBaseUrl)
                (registryUrlText <$> mirrorTargetUrl mirror)
        , muPrivateFileStore = Nothing
        }

{- | Name the hosts the private upstream keeps its files on, as URLs or bare authorities. A file read it
redirects there is followed once, with no credential. A mount names none unless its private store declares them.
-}
withPrivateFileStore :: [Text] -> MountUpstreams -> MountUpstreams
withPrivateFileStore hosts upstreams = upstreams{muPrivateFileStore = ecosystemArtifactAuthorities hosts <$ guard (not (null hosts))}

-- | The hosts a private file read may be redirected to, when the private store declares any.
upstreamPrivateFileStore :: MountUpstreams -> Maybe AllowedHostPorts
upstreamPrivateFileStore = muPrivateFileStore

-- The mirror target's URL, or 'Nothing' for a serve-only mount. It is the third
-- authority that feeds the gate's allowlist.
mirrorTargetUrl :: MirrorServePlan -> Maybe RegistryUrl
mirrorTargetUrl = \case
    MirrorOnAdmit url -> Just url
    NoMirrorWrite -> Nothing

{- | The private upstream base URL. 'Nothing' when the mount has no private upstream, so
the private leg is structurally absent rather than misconfigured.
-}
upstreamPrivateBaseUrl :: MountUpstreams -> Maybe RegistryUrl
upstreamPrivateBaseUrl = fmap baseRequestUrl . muPrivateBase

-- | The public upstream base URL.
upstreamPublicBaseUrl :: MountUpstreams -> RegistryUrl
upstreamPublicBaseUrl = baseRequestUrl . muPublicBase

-- | The private upstream base URL, parsed once for the requests under it.
upstreamPrivateBase :: MountUpstreams -> Maybe BaseRequest
upstreamPrivateBase = muPrivateBase

-- | The public upstream base URL, parsed once for the requests under it.
upstreamPublicBase :: MountUpstreams -> BaseRequest
upstreamPublicBase = muPublicBase

-- | The mirror serve plan, carrying the mirror-target endpoint when there is one.
upstreamMirror :: MountUpstreams -> MirrorServePlan
upstreamMirror = muMirror

{- | The tarball-host gate of these upstreams: the canonicalised @host:port@ allowlist and the
private and public reference authorities the per-request SSRF check decides against.
-}
upstreamTarballHostGate :: MountUpstreams -> TarballHostGate
upstreamTarballHostGate = muTarballHostGate
