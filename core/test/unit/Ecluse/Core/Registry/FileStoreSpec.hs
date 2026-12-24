-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | A private file read follows one redirect, to a named host, with nothing of the first request.
module Ecluse.Core.Registry.FileStoreSpec (spec) where

import Data.Text qualified as T
import Network.HTTP.Client (Request (decompress, host, method, path, port, queryString, redirectCount, requestHeaders, secure))
import Network.HTTP.Types
import Test.Hspec

import Ecluse.Core.Registry.FileStore
import Ecluse.Core.Security (ecosystemArtifactAuthorities)
import Ecluse.Core.Security.Egress (mkRegistryUrl)

spec :: Spec
spec = describe "a private registry's file store" $ do
    it "asks the named host for the signed address exactly as written, and says nothing else of the first request" $
        for_ [status301, status302, status303, status307, status308] $ \status -> do
            (followed, refused) <- decide status [(hLocation, encodeUtf8 signed), ("Set-Cookie", "session=secret")]
            refused `shouldBe` []
            request <- maybe (fail "the store was not asked") pure followed
            (secure request, port request, host request) `shouldBe` (True, 443, encodeUtf8 bucket)
            (method request, path request) `shouldBe` (methodGet, "/ab%2Fcd/file+1.tgz")
            queryString request `shouldBe` "?X-Amz-Credential=AKIA%2F20261224&X-Amz-Security-Token=a%2Bb%3D%3D&X-Amz-Signature=5e1f"
            redirectCount request `shouldBe` 0
            decompress request "application/gzip" `shouldBe` False
            sort [name | (name, _) <- requestHeaders request] `shouldBe` sort ["Accept-Encoding", "If-None-Match", hUserAgent]
    it "leaves every other answer to the registry" $
        for_ [status200, status206, status304, status401, status403, status404, status503] $ \status ->
            settle (decide status [(hLocation, encodeUtf8 signed)]) `shouldReturn` (False, [])
    it "refuses any other target and names its host and port alone"
        $ for_
            [ ("http://" <> bucket <> secretTail, bucket <> ":80")
            , ("https://" <> bucket <> ":444" <> secretTail, bucket <> ":444")
            , ("https://" <> bucket <> ".evil.test" <> secretTail, bucket <> ".evil.test:443")
            , ("https://evil-" <> bucket <> secretTail, "evil-" <> bucket <> ":443")
            , ("https://assets-1-us-east-1.s3.us-east-1.amazonaws.com" <> secretTail, "assets-1-us-east-1.s3.us-east-1.amazonaws.com:443")
            , ("https://s3.us-east-1.amazonaws.com/assets-193858265520-us-east-1" <> secretTail, "s3.us-east-1.amazonaws.com:443")
            , ("https://" <> bucket <> "@evil.test" <> secretTail, "evil.test:443")
            , ("https://user:secret@" <> bucket <> secretTail, bucket <> ":443")
            , ("https://user@" <> bucket <> secretTail, bucket <> ":443")
            , ("https://" <> bucket <> ":65979" <> secretTail, "<unresolved>")
            , ("https://" <> bucket <> "." <> secretTail, bucket <> ".:443")
            , ("https://169.254.169.254" <> secretTail, "169.254.169.254:443")
            , ("https://" <> bucket <> ":18446744073709552059" <> secretTail, "<unresolved>")
            , ("//" <> bucket <> secretTail, "<unresolved>")
            , ("/download?endpoint=https://" <> bucket <> "&X-Amz-Signature=secret", "<unresolved>")
            , ("https://" <> bucket <> "&X-Amz-Signature=secret", "<unresolved>")
            , ("file.tgz?signature=secret", "<unresolved>")
            , (secretTail, "<unresolved>")
            , ("", "<unresolved>")
            ]
        $ \(location, named) -> do
            (asked, refused) <- settle (decide status307 [(hLocation, encodeUtf8 location)])
            (location, asked, refused) `shouldBe` (location, False, [named])
            refused `shouldSatisfy` not . any ("secret" `T.isInfixOf`)
    it "refuses a redirect with no single readable target" $
        for_ [[], [(hLocation, "\xff\xfe")], [(hLocation, encodeUtf8 signed), (hLocation, encodeUtf8 signed)]] $ \headers ->
            settle (decide status307 headers) `shouldReturn` (False, ["<unresolved>"])
    it "follows nothing for a registry that names no store" $ do
        settle (decideFor Nothing status307 [(hLocation, encodeUtf8 signed)]) `shouldReturn` (False, [bucket <> ":443"])
    it "passes on the headers that describe the file and none of the store's own" $
        storeHeaders [(hContentType, "application/gzip"), ("x-amz-request-id", "r"), ("X-Amz-Server-Side-Encryption-Aws-Kms-Key-Id", "arn"), ("ETag", "\"v\""), ("Set-Cookie", "c"), (hLocation, "l")]
            `shouldBe` [(hContentType, "application/gzip"), ("ETag", "\"v\"")]
  where
    bucket = "assets-193858265520-us-east-1.s3.us-east-1.amazonaws.com" :: Text
    signed = "https://" <> bucket <> "/ab%2Fcd/file+1.tgz?X-Amz-Credential=AKIA%2F20261224&X-Amz-Security-Token=a%2Bb%3D%3D&X-Amz-Signature=5e1f"
    secretTail = "/secret-key?X-Amz-Signature=secret" :: Text
    decide = decideFor (Just (ecosystemArtifactAuthorities ["https://" <> bucket]))
    decideFor hosts status headers = do
        refused <- newIORef []
        followed <- storeRead (fileStore mkRegistryUrl hosts (\named failure -> (failure `shouldBe` StoreUnknown) >> modifyIORef' refused (named :)) [("If-None-Match", "\"v0\"")]) status headers
        (followed,) <$> readIORef refused
    settle = fmap (first isJust)
