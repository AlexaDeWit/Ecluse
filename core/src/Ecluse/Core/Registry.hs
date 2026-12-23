-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Registry payloads and typed failures shared by the protocol capabilities.
Read responses retain the HTTP status so metadata projection cannot erase access refusals.
-}
module Ecluse.Core.Registry (
    -- * Fetch payload
    RegistryResponse (..),
    BodyOutcome (..),
    isAuthorisationFailure,
    isSuccessStatus,

    -- * Publish descriptor
    MirrorArtifact (..),
    firstHashValue,

    -- * Mirror companions
    CompanionRequirement (..),

    -- * Errors
    ParseError (..),
    parseRefusal,
    FetchFault (..),
    PublishError (..),
    PublishFault (..),
    UrlFormationError (..),
    renderUrlFormationError,
    PublishBodyFault (..),
    PublishRelayResponse (..),
) where

import Ecluse.Core.Fault (RetryAfter, TransportFault)
import Ecluse.Core.Package (Hash, HashAlg, hashAlg, hashValue)
import Ecluse.Core.Security (LimitError, authorityLabel)
import Ecluse.Core.Server.Path (Filename)

-- | Upstream status and bytes retained before protocol decoding.
data RegistryResponse = RegistryResponse
    { responseStatusCode :: Int
    -- ^ The upstream status, retained before body projection.
    , responseBodyBytes :: Int
    -- ^ Decompressed bytes consumed by the bounded read, zero when the body was omitted.
    , responseBody :: ByteString
    -- ^ The bounded response body, omitted for explicit access refusals.
    }
    deriving stock (Eq, Show)

-- | The answer to a read that consumes only a 2xx body.
data BodyOutcome a
    = -- | The 2xx status and the consumer's result.
      SuccessBody Int a
    | -- | A status outside 2xx, with any delay its @Retry-After@ asked for. The consumer never ran.
      UnreadStatus Int (Maybe RetryAfter)
    deriving stock (Eq, Show, Functor)

-- | Whether an upstream status explicitly refuses authentication or authorisation.
isAuthorisationFailure :: Int -> Bool
isAuthorisationFailure code = code == 401 || code == 403

-- | Whether an upstream status reports success. Every leg reads this one test, so none can drift.
isSuccessStatus :: Int -> Bool
isSuccessStatus code = code >= 200 && code < 300

-- | The artifact descriptor the mirror publish uses.
data MirrorArtifact = MirrorArtifact
    { maFilename :: Filename
    -- ^ The artifact's on-the-wire filename, the @_attachments@ key in the publish document.
    , maHashes :: NonEmpty Hash
    -- ^ The integrity digests, at least one. The tamper gate verified the fetched bytes against this floor-checked set.
    , maSize :: Maybe Int
    -- ^ Registry-declared size, which may describe the unpacked tree rather than transferred bytes.
    }
    deriving stock (Eq, Show)

-- | The digest value of the first 'Hash' with the given 'HashAlg', or 'Nothing' when the artifact carries none.
firstHashValue :: HashAlg -> MirrorArtifact -> Maybe Text
firstHashValue alg artifact =
    fmap hashValue (find ((== alg) . hashAlg) (maHashes artifact))

-- | Which mirrored files a version needs retained metadata companions for before it is complete.
data CompanionRequirement
    = -- | Only files whose source metadata declares a companion.
      DeclaredCompanions
    | -- | Every file, through the format's native companion.
      NativeCompanions
    deriving stock (Eq, Show)

-- | A protocol decode failure for the caller to classify.
newtype ParseError = ParseError
    { parseErrorMessage :: Text
    -- ^ A human-readable description of what could not be parsed.
    }
    deriving stock (Eq, Show)

-- | Refuse a decode with a human-readable reason.
parseRefusal :: Text -> Either ParseError a
parseRefusal = Left . ParseError

-- | Why the mirror target refused a publication.
newtype PublishError = PublishError
    { publishErrorMessage :: Text
    -- ^ A human-readable description of why the publish failed.
    }
    deriving stock (Eq, Show)

-- | Why an upstream request URL could not be formed from configuration and a parsed 'Ecluse.Core.Package.PackageName'.
data UrlFormationError
    = -- | The configured base URL is empty, so no request URL can be formed.
      EmptyBaseUrl
    | -- | The formed URL string could not be parsed into a request. Carries the offending URL.
      UnparseableUrl Text
    deriving stock (Eq, Show)

-- | Render a URL formation failure with its URL reduced to an authority, excluding userinfo and queries.
renderUrlFormationError :: UrlFormationError -> Text
renderUrlFormationError = \case
    EmptyBaseUrl -> "EmptyBaseUrl"
    UnparseableUrl url -> "UnparseableUrl " <> authorityLabel url

-- | A request-formation, response-bound, or transport failure before a usable response.
data FetchFault
    = -- | The request URL could not be formed from the base URL and the package identity.
      FetchUrlUnformable UrlFormationError
    | -- | The peer's body crossed the response-size bound, and the read refused it fail-closed.
      FetchBoundExceeded LimitError
    | -- | The adapter classified a failed or interrupted exchange.
      FetchTransport TransportFault
    | -- | A public authority is cooling down. No usable metadata or artifact body was read.
      FetchCooldown RetryAfter
    | -- | The credential the exchange needs could not be minted, so no request was sent. It carries the mint's rendered cause.
      FetchCredential Text
    deriving stock (Eq, Show)

-- | Why a publish body is not relayed. Only the shape of a new-release upload is, since other writes edit stored releases.
data PublishBodyFault
    = -- | The body cannot be read as the ecosystem's upload: @400@.
      PublishMalformed ParseError
    | -- | A readable write that is not a new-release upload, with the publisher's way forward: @501@.
      PublishUnsupported Text
    deriving stock (Eq, Show)

-- | The response from the publication target after relaying a publish document.
data PublishRelayResponse = PublishRelayResponse
    { relayStatus :: Int
    -- ^ The HTTP status code the publication target returned.
    , relayBody :: LByteString
    -- ^ The publication target's response body, relayed to the client unchanged.
    }
    deriving stock (Eq, Show)

-- | Separate exchange faults from registry rejections so workers can choose retry or drop.
data PublishFault
    = -- | An exchange failure whose retry disposition follows the shared fetch-fault model.
      PublishFetch FetchFault
    | -- | The registry answered and rejected the write (a non-2xx, non-@409@ status). Retryable.
      PublishRejected PublishError
    | -- | Mirror upload preparation refused missing or inconsistent mirror upload data. Not retryable.
      PublishSourceUnavailable Text
    | -- | Artifact bytes differ from the admitted strongest digest. Not retryable.
      PublishIntegrityMismatch Text
    deriving stock (Eq, Show)
