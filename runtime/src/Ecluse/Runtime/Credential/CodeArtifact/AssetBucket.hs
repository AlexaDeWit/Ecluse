-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The S3 buckets CodeArtifact keeps package files in, one for each region it runs in.

AWS lists them for the bucket policy of an S3 gateway endpoint, and names the regions separately:

* <https://docs.aws.amazon.com/codeartifact/latest/ug/create-s3-gateway-endpoint.html>
* <https://docs.aws.amazon.com/general/latest/gr/codeartifact.html>

@DescribeDomain@ reports the same bucket, but reading it would need a permission the proxy does not hold.
-}
module Ecluse.Runtime.Credential.CodeArtifact.AssetBucket (
    assetBucketHosts,
) where

import Data.Map.Strict qualified as Map

{- | The two hosts S3 serves the region's bucket under: the regional name, and the older global one. No other
bucket shares either name. A region AWS lists no bucket for has none.
-}
assetBucketHosts :: Text -> [Text]
assetBucketHosts region = case Map.lookup region assetBucketAccounts of
    Nothing -> []
    Just account ->
        let bucket = "assets-" <> account <> "-" <> region
         in [bucket <> ".s3." <> region <> ".amazonaws.com", bucket <> ".s3.amazonaws.com"]

-- The account in each region's bucket name, read from the AWS page above on 2026-12-24.
assetBucketAccounts :: Map Text Text
assetBucketAccounts =
    Map.fromList
        [ ("us-east-1", "193858265520")
        , ("us-east-2", "250872398865")
        , ("us-west-2", "787052242323")
        , ("eu-west-1", "438097961670")
        , ("eu-west-2", "247805302724")
        , ("eu-west-3", "762466490029")
        , ("eu-north-1", "611884512288")
        , ("eu-south-1", "484130244270")
        , ("eu-central-1", "769407342218")
        , ("ap-northeast-1", "660291247815")
        , ("ap-southeast-1", "421485864821")
        , ("ap-southeast-2", "860415559748")
        , ("ap-south-1", "681137435769")
        ]
