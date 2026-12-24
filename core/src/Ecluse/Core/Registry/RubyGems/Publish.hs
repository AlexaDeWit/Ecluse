-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE PatternSynonyms #-}

-- | Native publication validates the archive and preserves its exact bytes.
module Ecluse.Core.Registry.RubyGems.Publish (
    rubyPublish,
    rubyPublishCodec,
    uploadClaims,
    classifyPublish,
) where

import Network.HTTP.Client (Request (method, requestBody, requestHeaders), RequestBody (RequestBodyBS))
import Network.HTTP.Types.Header (hContentType)
import UnliftIO.Exception (evaluate)

import Ecluse.Core.Credential (ClientCredential)
import Ecluse.Core.Deadline (inspectionDeadline)
import Ecluse.Core.Package (hashValue, renderPackageName)
import Ecluse.Core.Registry (FetchFault (FetchUrlUnformable), ParseError (..), PublishBodyFault (PublishMalformed), PublishError (PublishError), PublishFault (..), UrlFormationError (UnparseableUrl), isSuccessStatus)
import Ecluse.Core.Registry.Adapter.Capability
import Ecluse.Core.Registry.CachedDocument (rubyGemsCached)
import Ecluse.Core.Registry.Metadata (VersionDoc (vdRaw))
import Ecluse.Core.Registry.Metadata.Fetch.Preparation (presentedRead)
import Ecluse.Core.Registry.MirrorUpload
import Ecluse.Core.Registry.MirrorUpload.Internal (checkedMirrorUploadData)
import Ecluse.Core.Registry.Origin (OriginClient (ocToken), originBaseUrl)
import Ecluse.Core.Registry.Publish (PublishCodec (..), relayPublishRequest)
import Ecluse.Core.Registry.Request (CredentialMapping, ServicePresentation, StoreOperation (StoreRead, StoreWrite), apiEndpoint, attachCredential, metadataGet, parseRequestEither, presentedMapping)
import Ecluse.Core.Registry.RubyGems.Archive
import Ecluse.Core.Registry.RubyGems.CompactSpec (checkGemSpecification)
import Ecluse.Core.Registry.RubyGems.Credential
import Ecluse.Core.Registry.RubyGems.Document (GemRow (..))
import Ecluse.Core.Registry.RubyGems.Metadata (prepareGemRead)
import Ecluse.Core.Registry.RubyGems.Mirror (mirrorRow, rubyGemsMirrorDocuments, rubyGemsStateFormat, rubyMirrorCompanion, pattern RubyGemsMirrorRead)
import Ecluse.Core.Registry.RubyGems.Request (gemInfoUrl)
import Ecluse.Core.Security.Limits (Limits)
import Ecluse.Core.Server.Admission.Types (ChargeFactors (cfFullReadPermille))
import Ecluse.Core.Version (renderVersion)

-- | Caller publication uses the configured native key and checked OTP header.
rubyPublish :: ChargeFactors -> AdapterPublish
rubyPublish factors =
    AdapterPublish
        { publishRelay = \presentation origin _ body -> relayPublishRequest origin (bodyRequest (presentedMapping presentation StoreWrite rubyPublishCredential) (originBaseUrl origin) (ocToken origin) (publishBodyExtras body) (publishBodyBytes body))
        , publishCredential = rubyPublishCredential
        , publishRequestExtras = rubyPublishExtras
        , publishUploadClaims = uploadClaims
        , publishCodec = rubyPublishCodec factors
        , publishMirrorRequirements = MirrorRequirements (NativeChargedWorkerRead prepareGemRead) rubyGemsStateFormat (DurableVersionState rubyGemsMirrorDocuments)
        , publishUploadEndpoint = ReadRootUpload
        , publishIdentity = TokenIdentity
        }

-- | Reads present the Basic pair and writes the raw API key, unless the target store declares otherwise.
rubyPublishCodec :: ChargeFactors -> ServicePresentation -> PublishCodec
rubyPublishCodec factors presentation =
    PublishCodec
        { pcPrepareSource = \name version doc -> do
            source <- maybeToRight (PublishSourceUnavailable "RubyGems snapshot has no paired native source") (vdRaw doc >>= snd rubyGemsCached)
            inventory <- checkedMirrorInventory name version doc (RubyGemsMirrorRead source)
            pure (inventory, ())
        , pcPrepareUpload = \deadlines limits charge inventory () file verified -> inspectionDeadline deadlines (PublishSourceUnavailable "gem archive validation timed out") $ do
            inspected <- inspectGemArchive limits charge (verifiedBytes verified)
            evaluate $ do
                archive <- first (PublishSourceUnavailable . parseErrorMessage) (inspected >>= checkRawEnvelope)
                row <- mirrorRow inventory file
                checked <- first (PublishSourceUnavailable . parseErrorMessage) (checkGemArchive (grCoordinate row) (hashValue (grChecksum row)) archive)
                _ <- first (PublishSourceUnavailable . parseErrorMessage) (checkGemSpecification (grCoordinate row) row (gemArchiveSpecification checked))
                checkedMirrorUploadData inventory file verified checked
        , pcMirrorCompanion = Just rubyMirrorCompanion
        , pcNativeComplete = \_ _ _ -> False
        , -- A generic gem's filename carries no platform. It is the only file of a pure Ruby release.
          pcBuildsFromSource = \name version file -> file == renderPackageName name <> "-" <> renderVersion version <> ".gem"
        , pcTargetRead = presentedRead readAs prepareGemRead
        , pcTargetReadPermille = cfFullReadPermille factors
        , pcProbeRequest = \target credential name -> metadataGet readAs credential "text/plain" <$> (gemInfoUrl target name >>= parseRequestEither)
        , pcVersionListWalk = Nothing
        , pcPrepareTarget = \_ target -> pure (Right target)
        , pcPublishRequest = \target credential _ upload -> first (PublishFetch . FetchUrlUnformable) (bodyRequest (presentedMapping presentation StoreWrite rubyPublishCredential) target credential NoPublishExtras (uploadBytes upload))
        , pcPublishOutcome = classifyPublish
        }
  where
    readAs = presentedMapping presentation StoreRead rubyReadCredential

-- | Archive identity controls first-party ownership before the server forwards any bytes.
uploadClaims :: Limits -> (Int -> IO ()) -> Text -> PublishRequestBody -> IO (Either PublishBodyFault [Text])
uploadClaims limits charge _ body = do
    inspected <- inspectGemArchive limits charge (publishBodyBytes body)
    case inspected >>= checkRawEnvelope of
        Left fault -> pure (Left (PublishMalformed fault))
        Right archive -> do
            name <- evaluate (gemArchiveName archive)
            pure (Right [renderPackageName name])

bodyRequest :: CredentialMapping -> Text -> Maybe ClientCredential -> PublishExtras -> ByteString -> Either UrlFormationError Request
bodyRequest credentialMapping target credential extras bytes = do
    base <- apiEndpoint (UnparseableUrl "RubyGems publication root contains a query or fragment") target "api/v1/gems"
    pure . attachCredential credentialMapping credential $
        base
            { method = "POST"
            , requestHeaders = (hContentType, "application/octet-stream") : rubyOtpHeaders extras
            , requestBody = RequestBodyBS bytes
            }

-- | A successful write still needs an independent whole-version inventory proof.
classifyPublish :: Int -> ByteString -> Either PublishFault ()
classifyPublish status _
    | isSuccessStatus status = Right ()
    | otherwise = Left (PublishRejected (PublishError ("RubyGems publication failed with HTTP status " <> show status)))
