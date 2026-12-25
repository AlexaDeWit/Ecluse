-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Full and selected projection laws distinguish document rejection from native record quarantine.
module Ecluse.Test.Contract.Metadata.Projection (
    MetadataFraming (..),
    ProjectionDriver (..),
    CallerBoundProjectionDriver (..),
    callerBoundProjectionContract,
    metadataProjectionContract,
    projectionFailureLaw,
) where

import Data.Map.Strict qualified as Map
import Test.Hspec

import Ecluse.Core.Package (PackageDetails, PackageInfo (infoInvalidEntries, infoName, infoVersions), renderPackageName)
import Ecluse.Core.Registry.Metadata (MetadataError (MetadataBoundExceeded, MetadataNameMismatch, MetadataUndecodable))
import Ecluse.Core.Security (LimitError (TooManyVersions), Limits (maxVersionCount), defaultLimits)
import Ecluse.Test.Contract.Catalogue (caseLabel)
import Ecluse.Test.Support (expectRight)

-- | Native framing fixes whether one invalid value rejects the document or only that record.
data MetadataFraming
    = -- | A document owns one envelope and one reported identity.
      SingleDocument
    | -- | Every record owns its identity. Invalid records must leave explicit evidence, and a body with no readable one fails.
      RecordStream
    | -- | The request binds identity. A header frames records that carry no package name.
      CallerBoundRecords
    deriving stock (Eq, Show)

-- | Projection operations and native fixtures. Each valid release contains one artifact.
data ProjectionDriver = ProjectionDriver
    { projectFull :: Limits -> ByteString -> IO (Either MetadataError PackageInfo)
    , projectSelected :: Limits -> Text -> ByteString -> IO (Either MetadataError (Maybe PackageDetails))
    , projectionFraming :: MetadataFraming
    , projectionDocument :: Text -> [Text] -> ByteString
    , projectionPackageName :: Text
    , projectionOtherName :: Text
    , projectionVersions :: [Text]
    , projectionMissingName :: ByteString
    , projectionCountsVersions :: Bool
    -- ^ Whether a read refuses past 'maxVersionCount' under a memory meter. A full read that pays the per-entry floor has no count there.
    }

-- | The captured source remains fixed when a test supplies a different response origin.
data CallerBoundProjectionDriver = CallerBoundProjectionDriver
    { callerProjection :: ProjectionDriver
    , callerOrigin :: Text
    , callerFullAt :: Text -> Limits -> ByteString -> IO (Either MetadataError PackageInfo)
    , callerSelectedAt :: Text -> Limits -> Text -> ByteString -> IO (Either MetadataError (Maybe PackageDetails))
    }

-- | Named requests replace self-reported-name laws without inventing native identity fields.
callerBoundProjectionContract :: Text -> CallerBoundProjectionDriver -> Spec
callerBoundProjectionContract provider bound = describe "caller-bound metadata projection" $ do
    projectionCase "malformed" "rejects a missing native header on full and selected reads" $ do
        void <$> projectFull driver defaultLimits "missing delimiter" `shouldReturn` Left MetadataUndecodable
        for_ versions $ \version ->
            void <$> projectSelected driver defaultLimits version "missing delimiter" `shouldReturn` Left MetadataUndecodable
    projectionCase "name-binding" "projects exactly the checked request package identity" $ do
        info <- expectRight =<< projectFull driver defaultLimits document
        renderPackageName (infoName info) `shouldBe` projectionPackageName driver
        Map.keys (infoVersions info) `shouldBe` sort versions
    projectionCase "origin-binding" "refuses another source origin on full and selected reads" $ do
        let foreignOrigin = callerOrigin bound <> "foreign/"
        void <$> callerFullAt bound foreignOrigin defaultLimits document `shouldReturn` Left MetadataUndecodable
        for_ versions $ \version ->
            void <$> callerSelectedAt bound foreignOrigin defaultLimits version document `shouldReturn` Left MetadataUndecodable
    projectionCountAndSelectionContract provider driver
  where
    driver = callerProjection bound
    versions = projectionVersions driver
    document = projectionDocument driver (projectionPackageName driver) versions
    projectionCase identifier = it . caseLabel ("core.metadata.projection." <> provider <> "." <> identifier)

-- | Compare native refusal evidence and identical count bounds through full and selected reads.
metadataProjectionContract :: Text -> ProjectionDriver -> Spec
metadataProjectionContract provider driver = describe "shared metadata projection" $ do
    contractExample "malformed" "rejects malformed input on full and selected reads" $
        projectionRefusalLaw driver MetadataUndecodable "{not json"
    contractExample "missing-name" "rejects a missing identity on full and selected reads" $
        projectionFailureLaw driver MetadataUndecodable (projectionMissingName driver)
    contractExample "name-mismatch" "rejects another package's identity on full and selected reads" $
        projectionFailureLaw driver (MetadataNameMismatch (projectionOtherName driver)) (projectionDocument driver (projectionOtherName driver) versions)
    when (projectionFraming driver == RecordStream) $
        contractExample "record-siblings" "retains healthy records beside malformed and foreign siblings" $
            for_ ["{broken}", projectionMissingName driver, projectionDocument driver (projectionOtherName driver) ["4.0.0"]] $ \invalid -> do
                let mixed = invalid <> "\n" <> document
                info <- expectRight =<< full defaultLimits mixed
                Map.keys (infoVersions info) `shouldBe` sort versions
                infoInvalidEntries info `shouldSatisfy` not . null
                for_ versions $ \version ->
                    selected defaultLimits version mixed `shouldReturn` Right (Map.lookup version (infoVersions info))
    projectionCountAndSelectionContract provider driver
  where
    contractExample identifier description = it (caseLabel ("core.metadata.projection." <> provider <> "." <> identifier) description)
    full = projectFull driver
    selected = projectSelected driver
    versions = projectionVersions driver
    document = projectionDocument driver (projectionPackageName driver) versions

projectionCountAndSelectionContract :: Text -> ProjectionDriver -> Spec
projectionCountAndSelectionContract provider driver = do
    contractExample "version-bound" "rejects two entries above a one-entry version ceiling, where the read counts entries" $ do
        let limits = defaultLimits{maxVersionCount = 1}
        length versions `shouldBe` 2
        if projectionCountsVersions driver
            then do
                let expected = Left (MetadataBoundExceeded (TooManyVersions 2 1))
                fmap void (full limits document) `shouldReturn` expected
                for_ versions $ \version ->
                    fmap void (selected limits version document) `shouldReturn` expected
            else do
                fmap void (full limits document) `shouldReturn` Right ()
                for_ versions $ \version ->
                    fmap (fmap isJust) (selected limits version document) `shouldReturn` Right True
    contractExample "missing-version" "returns no details for a missing version" $
        selected defaultLimits "9.9.9" document `shouldReturn` Right Nothing
    contractExample "selected-parity" "projects every selected version identically to the full document" $ do
        info <- expectRight =<< full defaultLimits document
        Map.keys (infoVersions info) `shouldBe` sort versions
        for_ versions $ \version -> do
            Map.lookup version (infoVersions info) `shouldSatisfy` isJust
            selected defaultLimits version document `shouldReturn` Right (Map.lookup version (infoVersions info))
  where
    contractExample identifier description = it (caseLabel ("core.metadata.projection." <> provider <> "." <> identifier) description)
    full = projectFull driver
    selected = projectSelected driver
    versions = projectionVersions driver
    document = projectionDocument driver (projectionPackageName driver) versions

-- | A body no framing can read is a failed read on every leg, never a document without versions.
projectionRefusalLaw :: ProjectionDriver -> MetadataError -> ByteString -> Expectation
projectionRefusalLaw driver failure bytes = do
    void <$> projectFull driver defaultLimits bytes `shouldReturn` Left failure
    for_ (projectionVersions driver) $ \version ->
        void <$> projectSelected driver defaultLimits version bytes `shouldReturn` Left failure

-- | Invalid native records admit nothing and leave evidence. Single documents retain their exact failure.
projectionFailureLaw :: ProjectionDriver -> MetadataError -> ByteString -> Expectation
projectionFailureLaw driver failure bytes = do
    full <- projectFull driver defaultLimits bytes
    case projectionFraming driver of
        CallerBoundRecords -> void full `shouldBe` Left failure
        SingleDocument -> void full `shouldBe` Left failure
        RecordStream -> do
            info <- expectRight full
            infoVersions info `shouldBe` Map.empty
            infoInvalidEntries info `shouldSatisfy` not . null
    for_ (projectionVersions driver) $ \version -> do
        selected <- projectSelected driver defaultLimits version bytes
        case projectionFraming driver of
            CallerBoundRecords -> void selected `shouldBe` Left failure
            SingleDocument -> void selected `shouldBe` Left failure
            RecordStream -> selected `shouldBe` Right Nothing
