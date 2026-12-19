-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Native routes share authentication, admission and response representations.
module Ecluse.Core.Registry.RubyGems.HandlersSpec (spec) where

import Codec.Compression.GZip qualified as GZip
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as LBS
import Data.List (lookup)
import Network.HTTP.Types (status200, status304, status401, status404, status406, status502)
import Network.Wai.Test (SResponse (simpleBody, simpleHeaders, simpleStatus))
import Test.Hspec

import Ecluse.Core.Credential (mkSecret)
import Ecluse.Core.Registry.RubyGems.Handlers.Support
import Ecluse.Core.Server.Context (MountBinding (bindingPackumentDeps), PackumentDeps (pdInboundToken))

spec :: Spec
spec = do
    describe "native protocol routes" $ do
        for_ ["GET", "HEAD"] $ \method ->
            for_ ["/api/v1/dependencies", "/api/v1/dependencies?gems=ecluse-fixture-root", "/api/v1/dependencies?gems=one&gems=two"] $ \path ->
                it ("refuses checksum-free dependency fallback for " <> show (method, path)) $
                    withNative $ \runtime binding hits -> do
                        response <- capture runtime binding method path []
                        simpleStatus response `shouldBe` status404
                        readIORef hits `shouldReturn` []
        it "authenticates admitted info before reading a private source" $
            withNative $ \runtime binding hits -> do
                let secured = binding{bindingPackumentDeps = (bindingPackumentDeps binding){pdInboundToken = Just (mkSecret "secret")}}
                denied <- capture runtime secured "GET" "/info/ecluse-fixture-root" []
                simpleStatus denied `shouldBe` status401
                readIORef hits `shouldReturn` []
                allowed <- capture runtime secured "GET" "/info/ecluse-fixture-root" [("Authorization", "Basic YWxpY2U6c2VjcmV0")]
                simpleStatus allowed `shouldBe` status200
                observed <- readIORef hits
                map (lookup "Authorization" . snd) observed `shouldBe` [Just "Basic YWxpY2U6c2VjcmV0"]
        it "relays original validated compact bytes and shares HEAD admission" $
            withNative $ \runtime binding _ -> do
                original <- BS.readFile "test/fixtures/rubygems/quick/Marshal.4.8/ecluse-fixture-root-1.0.0.gemspec.rz"
                response <- capture runtime binding "GET" "/quick/Marshal.4.8/ecluse-fixture-root-1.0.0.gemspec.rz" []
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` fromStrict original
                headed <- capture runtime binding "HEAD" "/quick/Marshal.4.8/ecluse-fixture-root-1.0.0.gemspec.rz" []
                simpleStatus headed `shouldBe` status200
                simpleBody headed `shouldBe` ""
                lookup "Content-Length" (simpleHeaders headed) `shouldBe` Just (show (BS.length original))
        it "resolves an exact archive through the shared artifact relay" $
            withNative $ \runtime binding _ -> do
                original <- BS.readFile "test/fixtures/rubygems/gems/ecluse-fixture-root-1.0.0.gem"
                response <- capture runtime binding "GET" "/gems/ecluse-fixture-root-1.0.0.gem" []
                simpleStatus response `shouldBe` status200
                simpleBody response `shouldBe` fromStrict original
        it "shares GET admission with HEAD and withholds its body" $
            withNative $ \runtime binding _ -> do
                headed <- capture runtime binding "HEAD" "/info/ecluse-fixture-root" []
                simpleStatus headed `shouldBe` status200
                simpleBody headed `shouldBe` ""
                probe <- capture runtime binding "HEAD" "/versions" []
                simpleStatus probe `shouldBe` status200

    describe "native metadata representations" $ do
        for_ metadataPaths $ \path ->
            it ("shares coding, HEAD and conditional responses for " <> toString (decodeUtf8 path :: Text)) $
                withNative $ \runtime original _ -> do
                    let binding = compressing original
                        serve method = capture runtime binding method path
                    plain <- serve "GET" []
                    packed <- serve "GET" [("Accept-Encoding", "gzip")]
                    map simpleStatus [plain, packed] `shouldBe` [status200, status200]
                    GZip.decompress (simpleBody packed) `shouldBe` simpleBody plain
                    lookup "Content-Encoding" (simpleHeaders packed) `shouldBe` Just "gzip"
                    when (path == "/versions" || "/info/" `BS.isPrefixOf` path) $ do
                        lookup "Repr-Digest" (simpleHeaders plain) `shouldSatisfy` isJust
                        lookup "Repr-Digest" (simpleHeaders packed) `shouldBe` lookup "Repr-Digest" (simpleHeaders plain)
                    map (lookup "Vary" . simpleHeaders) [plain, packed] `shouldBe` replicate 2 (Just "Accept-Encoding")
                    plainTag <- responseTag plain
                    gzipTag <- responseTag packed
                    gzipTag `shouldNotBe` plainTag
                    for_ [([], plain, plainTag), ([("Accept-Encoding", "gzip")], packed, gzipTag)] $ \(offered, fetched, tag) -> do
                        headed <- serve "HEAD" offered
                        simpleStatus headed `shouldBe` status200
                        simpleBody headed `shouldBe` ""
                        lookup "Content-Length" (simpleHeaders headed) `shouldBe` Just (show (LBS.length (simpleBody fetched)))
                        lookup "ETag" (simpleHeaders headed) `shouldBe` Just tag
                        for_ ["GET", "HEAD"] $ \method -> do
                            matched <- serve method (("If-None-Match", tag) : offered)
                            simpleStatus matched `shouldBe` status304
                            simpleBody matched `shouldBe` ""
                            lookup "ETag" (simpleHeaders matched) `shouldBe` Just tag
                            lookup "Vary" (simpleHeaders matched) `shouldBe` Just "Accept-Encoding"
                            ranged <- serve method (("Range", "bytes=10-") : ("If-None-Match", tag) : offered)
                            simpleStatus ranged `shouldBe` status304
                            simpleBody ranged `shouldBe` ""
                            lookup "ETag" (simpleHeaders ranged) `shouldBe` Just tag
                    crossed <- serve "GET" [("Accept-Encoding", "gzip"), ("If-None-Match", plainTag)]
                    simpleStatus crossed `shouldBe` status200
                    excluded <- serve "GET" [("Accept-Encoding", "gzip;q=0, identity;q=0"), ("If-None-Match", "*")]
                    simpleStatus excluded `shouldBe` status406
        it "does not let a wildcard validator bypass authentication, bounds or coordinate admission" $
            withNative $ \runtime original hits -> do
                let binding = compressing original
                    secured = binding{bindingPackumentDeps = (bindingPackumentDeps binding){pdInboundToken = Just (mkSecret "secret")}}
                    wildcard = [("If-None-Match", "*")]
                for_ metadataPaths $ \path -> do
                    refused <- capture runtime secured "GET" path wildcard
                    simpleStatus refused `shouldBe` status401
                readIORef hits `shouldReturn` []
                missing <- capture runtime binding "GET" "/quick/Marshal.4.8/ecluse-fixture-root-99.0.0.gemspec.rz" wildcard
                simpleStatus missing `shouldBe` status404
                bounded <- capture runtime (metadataByteCap 16 binding) "GET" "/versions" wildcard
                simpleStatus bounded `shouldBe` status502
