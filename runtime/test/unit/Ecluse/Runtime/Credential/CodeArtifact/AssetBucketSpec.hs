-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | The hosts CodeArtifact's file redirects may lead to.
module Ecluse.Runtime.Credential.CodeArtifact.AssetBucketSpec (spec) where

import Data.Text qualified as T
import Test.Hspec

import Ecluse.Runtime.Credential.CodeArtifact.AssetBucket (assetBucketHosts)

spec :: Spec
spec = describe "assetBucketHosts" $ do
    it "names the region's own bucket, under both hosts S3 serves it at" $
        assetBucketHosts "us-west-2" `shouldBe` ["assets-787052242323-us-west-2.s3.us-west-2.amazonaws.com", "assets-787052242323-us-west-2.s3.amazonaws.com"]

    -- https://docs.aws.amazon.com/general/latest/gr/codeartifact.html
    it "knows every region CodeArtifact runs in, each by a bucket of its own" $ do
        let regions = ["us-east-1", "us-east-2", "us-west-2", "eu-west-1", "eu-west-2", "eu-west-3", "eu-north-1", "eu-south-1", "eu-central-1", "ap-northeast-1", "ap-southeast-1", "ap-southeast-2", "ap-south-1"]
            hosts = concatMap assetBucketHosts regions
        (length hosts, length (ordNub hosts)) `shouldBe` (26, 26)
        for_ regions $ \region -> assetBucketHosts region `shouldSatisfy` all (("-" <> region <> ".s3.") `T.isInfixOf`)

    it "names none for a region it has no bucket for" $
        for_ ["us-gov-west-1", "US-WEST-2", "", "us-west-2.evil.test"] $
            \region -> assetBucketHosts region `shouldBe` []
