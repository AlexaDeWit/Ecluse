-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Chunk boundaries, source size and cancellation for incremental registry reads.
module Ecluse.Core.Registry.JsonStreamSpec (spec) where

import Data.Aeson (Value (Array, Bool, Null, Number, String), encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.ByteString qualified as BS
import Data.JsonStream.Parser qualified as J
import Data.Text qualified as T
import Test.Hspec

import Ecluse.Core.Registry (ParseError (ParseError))
import Ecluse.Core.Registry.JsonStream
import Ecluse.Core.Security (BodyLimit (MetadataBodyLimit), LimitError (BodyTooLarge))
import Ecluse.Test.Registry.JsonStream (heldChunks, namedMembers, parseJsonChunks, sharesKey, sliceChunks)
import Ecluse.Test.Registry.JsonStream.Retained (everyMember, readJsonStream, retainedArrayWith, retainedObjectWith, retainedScalar, retainedValue, withinRetainedDepth)
import Ecluse.Test.Registry.Source (assertCancelledRead)
import Ecluse.Test.Support (expectRight)

-- | Verify retained-depth boundaries, source size and response cancellation.
spec :: Spec
spec = do
    describe "readStepsWithEnd" $
        it "finishes an unterminated framed value at EOF without adding source bytes" $ do
            source <- heldChunks ["native", " record"]
            let collect pieces = NeedData $ \piece ->
                    Identity $
                        if BS.null piece then Finished (BS.concat (reverse pieces)) else collect (piece : pieces)
                end = \case NeedData next -> pure (runIdentity (next BS.empty)); step -> pure step
            result <- readStepsWithEnd (pure . runIdentity) end (MetadataBodyLimit 1024) (collect []) source
            result `shouldBe` Right (StreamResult (Right "native record") 13)
    describe "isNestingLimit" $ do
        it "recognises the retained-depth failure" $
            isNestingLimit (ParseError "retained JSON nesting limit") `shouldBe` True
        it "rejects other failures, including a nesting message with extra context" $
            for_ ["", "invalid JSON", "prefix: " <> nestingLimit, nestingLimit <> " suffix"] $ \message ->
                isNestingLimit (ParseError message) `shouldBe` False
    readSpec

readSpec :: Spec
readSpec = describe "readJsonStream" $ do
    forM_ [("ASCII", "plain", "value"), ("Unicode", "clé😀", "été𝄞"), ("escaped", "key\\\"\n", "value\t\\\""), ("long", T.replicate 40000 "k", T.replicate 40000 "v")] $ \(label, key, value) ->
        it ("preserves " <> label <> " keys and values across source chunks") $ do
            let expected = object [Key.fromText key .= value]
                body = toStrict (encode expected)
            forM_ [1, 7, 32768] $ \size -> do
                let chunks = sliceChunks size body
                result <- expectRight (decode (retainedValue 2) chunks)
                streamValue result `shouldBe` Right (Just expected)
                streamBytes result `shouldBe` BS.length body

    it "equates escaped Unicode keys and preserves their first value at every boundary" $ do
        let body = encodeUtf8 ("{\"cl\\u00e9\\ud83d\\ude00\":\"\\ud834\\udd1e\",\"clé😀\":\"later\"}" :: Text)
            expected = object ["clé😀" .= ("𝄞" :: Text)]
        forM_ [1 .. BS.length body - 1] $ \position -> do
            result <- expectRight (decode (retainedValue 2) [BS.take position body, BS.drop position body])
            streamValue result `shouldBe` Right (Just expected)

    forM_ [("object", \fallback -> retainedObjectWith fallback (everyMember (retainedValue 3)), object ["keep" .= (1 :: Int)]), ("array", \fallback -> retainedArrayWith fallback (retainedValue 3), Array (fromList [Number 1]))] $ \(label, choose, value) ->
        it ("commits to the " <> label <> " before reading its next chunk") $ do
            let fallback = J.mapWithFailure (const (Left "unselected fallback")) (J.objectFound () () mempty <> J.arrayFound () () mempty)
                body = toStrict (encode value)
            result <- expectRight (decode (choose fallback) [BS.take 1 body, BS.drop 1 body])
            streamValue result `shouldBe` Right (Just value)

    forM_ [Null, Bool False, Number 2, String "text", object [], Array mempty] $ \value ->
        it ("preserves generic shape selection for " <> show value) $ do
            result <- expectRight (decode (J.objectWithKey "value" (retainedValue 1)) [toStrict (encode (object ["value" .= value]))])
            streamValue result `shouldBe` Right (Just value)

    it "preserves a scalar fallback and an invalid-container witness" $ do
        let parser = retainedObjectWith (retainedScalar <|> pure (Array mempty)) (everyMember (retainedValue 1))
        forM_ [("true", Bool True), ("null", Null), ("[1,2]", Array mempty)] $ \(body, expected) -> do
            result <- expectRight (decode (J.objectWithKey "value" parser) ["{\"value\":" <> body <> "}"])
            streamValue result `shouldBe` Right (Just expected)

    it "keeps first duplicate keys and nested array order across both container alternatives" $ do
        let body = "[{\"key\":[1,2],\"key\":[3]},[false,null]]"
            expected = fromList [object ["key" .= [Number 1, Number 2]], Array (fromList [Bool False, Null])]
        forM_ [1 .. BS.length body - 1] $ \position -> do
            result <- expectRight (decode (retainedValue 4) [BS.take position body, BS.drop position body])
            streamValue result `shouldBe` Right (Just (Array expected))

    forM_ [object [], Array mempty, String "leaf"] $ \value -> do
        it ("accepts one retained level for " <> show value) $ do
            result <- expectRight (decode (retainedValue 1) [toStrict (encode value)])
            streamValue result `shouldBe` Right (Just value)
        it ("refuses an exhausted retained level for " <> show value) $ do
            result <- expectRight (decode (withinRetainedDepth 0 (retainedValue 1)) [toStrict (encode value)])
            streamValue result `shouldBe` Left (ParseError nestingLimit)

    it "preserves nested values and split escapes at every source boundary" $ do
        let body = "{\"keep\":{\"list\":[1,true,null,\"a\\\\b\\u00e9\"]},\"ignored\":{\"blob\":[1,2,3]}}"
            parser = retainedObjectWith mempty (namedMembers [("keep", retainedValue 10)])
            baseline = decode parser [body]
        forM_ [1 .. BS.length body - 1] $ \position ->
            decode parser [BS.take position body, BS.drop position body] `shouldBe` baseline
        result <- expectRight baseline
        streamValue result `shouldBe` Right (Just (object ["keep" .= object ["list" .= [Number 1, Bool True, Null, String "a\\b\xE9"]]]))
        streamBytes result `shouldBe` BS.length body

    it "skips an unrecognised object before constructing retained values" $ do
        result <-
            expectRight
                ( decode
                    (retainedObjectWith mempty (namedMembers [("keep", retainedValue 3)]))
                    ["{\"ignored\":{\"deep\":[[[[[1]]]]]},\"keep\":\"yes\"}"]
                )
        streamValue result `shouldBe` Right (Just (object ["keep" .= ("yes" :: Text)]))

    forM_ [("a named member", namedMembers [("keep", retainedValue 1)], True), ("an unlisted member", everyMember (retainedValue 1), False)] $ \(label, members, shared) ->
        it ("holds the key of " <> label <> " as one object across objects: " <> show shared) $ do
            result <- expectRight (decode (retainedArrayWith mempty (retainedObjectWith mempty members)) ["[{\"keep\":1},{\"keep\":2}]"])
            objects <- either (fail . show) (maybe (fail "no array") pure) (streamValue result)
            sharesKey "keep" (arrayItems objects) `shouldReturn` shared

    it "keeps the first of duplicate named members" $ do
        result <- expectRight (decode (retainedObjectWith mempty (namedMembers [("keep", retainedValue 1)])) ["{\"keep\":1,\"keep\":2}"])
        streamValue result `shouldBe` Right (Just (object ["keep" .= (1 :: Int)]))

    it "drains trailing chunks after the selected JSON object ends" $ do
        let chunks = ["{\"name\":\"thing\"}", " trailing", " bytes"]
        result <- expectRight (decode (J.objectWithKey "name" (retainedValue 1)) chunks)
        streamValue result `shouldBe` Right (Just (String "thing"))
        streamBytes result `shouldBe` BS.length (BS.concat chunks)

    it "applies the decompressed body ceiling to ignored trailing bytes" $
        parseJsonChunks (MetadataBodyLimit 2) (retainedValue 3) (\_ value -> Right (Just value)) Nothing ["{}", "x"]
            `shouldBe` Left (BodyTooLarge (MetadataBodyLimit 2))

    it "limits every resumed piece while counting the original body chunks" $ do
        source <- newIORef [BS.replicate oversizedChunkBytes bodyByte, BS.empty]
        let takeChunk = atomicModifyIORef' source $ \case
                [] -> ([], BS.empty)
                chunk : rest -> (rest, chunk)
            collect sizes = NeedData $ \piece ->
                Identity $
                    let nextSizes = sizes <> [BS.length piece]
                     in if sum nextSizes == oversizedChunkBytes then Finished nextSizes else collect nextSizes
        result <- readSteps (pure . runIdentity) (MetadataBodyLimit oversizedChunkBytes) (collect []) takeChunk
        result `shouldBe` Right (StreamResult (Right [expectedPieceBytes, expectedPieceBytes, trailingPieceBytes]) oversizedChunkBytes)

    it "reports a truncated required object as a parse error" $ do
        result <- expectRight (decode (retainedValue 3) ["{\"keep\":"])
        streamValue result `shouldSatisfy` isLeft

    it "propagates cancellation while waiting for the next body chunk" $
        assertCancelledRead (readJsonStream (MetadataBodyLimit 1024) (retainedValue 3) (\_ value -> Right (Just value)) Nothing)

arrayItems :: Value -> [Value]
arrayItems = \case
    Array items -> toList items
    _ -> []

-- Keep the test fold independent of an accumulated list of parser events.
decode :: J.Parser a -> [ByteString] -> Either LimitError (StreamResult (Maybe a))
decode parser = parseJsonChunks (MetadataBodyLimit (1024 * 1024)) parser (\_ value -> Right (Just value)) Nothing

expectedPieceBytes, trailingPieceBytes, oversizedChunkBytes :: Int
expectedPieceBytes = 32768
trailingPieceBytes = 7
oversizedChunkBytes = 2 * expectedPieceBytes + trailingPieceBytes

bodyByte :: Word8
bodyByte = 32
