-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Native Marshal captures and malformed controls cover bounded data interpretation.
module Ecluse.Core.Registry.RubyGems.MarshalSpec (spec) where

import Codec.Compression.Zlib qualified as Zlib
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Hedgehog (evalIO)
import System.Timeout qualified as Timeout
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog, modifyMaxShrinks)
import UnliftIO.Exception (evaluate)

import Ecluse.Core.Registry (ParseError (..))
import Ecluse.Core.Registry.RubyGems.Marshal
import Ecluse.Core.Security.Limits (Limits (..), defaultLimits)
import Ecluse.Test.Mutation (damageShrinks, survivesDamage)
import Ecluse.Test.Support (expectRight)

spec :: Spec
spec = do
    nativeSpec
    damagedSpec

nativeSpec :: Spec
nativeSpec = describe "Ruby Marshal data" $ do
    it "decodes the native Ruby-generated dependency response" $ do
        bytes <- readFileBS "test/fixtures/rubygems/dependencies.marshal"
        value <- expectRight (decodeMarshal defaultLimits bytes)
        case value of
            MArray rows -> do
                rows `shouldSatisfy` (not . null)
                for_ rows $ \case
                    MHash fields -> map fst fields `shouldBe` map MSymbol ["name", "number", "platform", "dependencies"]
                    other -> expectationFailure ("unexpected native row: " <> show other)
            other -> expectationFailure ("unexpected native response: " <> show other)
    it "rejects trailing data, truncation, cyclic and forward references, and executable tags" $ do
        for_ ["\x04\x08\x30junk", "\x04\x08\x22\x09x", "\x04\x08[\x06@\x00", "\x04\x08@\x06", "\x04\x08;\x00", "\x04\x08\&e", "\x04\x08\&C", "\x04\x09\x30"] $ \bytes ->
            decodeMarshal defaultLimits bytes `shouldSatisfy` isLeft
    it "refuses extension and user-class tags whatever follows them" $
        for_ ["\x04\x08\&e:\x06M\x22\x06x", "\x04\x08\&C:\x06S\x22\x06x"] $ \bytes ->
            decodeMarshal defaultLimits bytes `shouldBe` Left (ParseError "unsupported Marshal tag")
    it "rejects malformed class-name chains before recursing or exhausting the node budget" $ do
        -- The node budget is an eighth of the body bound, here 12,501 nodes against a 100,000-byte chain.
        let chain = BS.replicate 100000 111
            limits = defaultLimits{maxMetadataBytes = 100008, maxNestingDepth = 1}
        for_ [111, 117, 85] $ \tag ->
            decodeMarshal limits ("\x04\x08" <> BS.singleton tag <> chain) `shouldBe` Left (ParseError "Marshal class or field name is not a symbol")
        decodeMarshal limits ("\x04\x08o:\x06X\x06" <> chain) `shouldBe` Left (ParseError "Marshal class or field name is not a symbol")
    it "resolves completed native references without accepting cycles" $ do
        decodeMarshal defaultLimits "\x04\x08[\x07\x22\x06x@\x06" `shouldBe` Right (MArray [MString "x", MString "x"])
    it "counts expanded reference work and depth at the reference position" $ do
        decodeMarshal defaultLimits{maxMetadataBytes = 56} "\x04\x08[\x07[\x07\x30\x30@\x06" `shouldBe` Left (ParseError "Marshal reference work exceeds its bound")
        decodeMarshal defaultLimits{maxNestingDepth = 3} "\x04\x08[\x07[\x06\x30[\x06[\x06@\x06" `shouldBe` Left (ParseError "Marshal referenced depth exceeds its bound")
    it "reads many objects in time that grows with their number" $ do
        let strings = MArray (replicate 100000 (nativeString "a"))
        (Timeout.timeout 20000000 . evaluate) (decodeMarshal defaultLimits (encodeMarshal strings) == Right strings) `shouldReturn` Just True
    it "holds a name to 1 KiB, and counts the text a reference repeats" $ do
        let named size = encodeMarshal (MObject (BS.replicate size 97) [])
            keyed size = encodeMarshal (MHash [(MString (BS.replicate size 97), MNil)])
        for_ [named, keyed] $ \write -> do
            decodeMarshal defaultLimits (write 1024) `shouldSatisfy` isRight
            decodeMarshal defaultLimits (write 1025) `shouldSatisfy` isLeft
        -- Object 1 is the text, after the array that holds it.
        let repeated count = "\x04\x08[" <> BS.singleton (fromIntegral (count + 6 :: Int)) <> BS.drop 2 (encodeMarshal (MString (BS.replicate 800 97))) <> BS.concat (replicate count "@\x06")
            limits = defaultLimits{maxMetadataBytes = 2000}
        decodeMarshal limits (repeated 1) `shouldSatisfy` isRight
        decodeMarshal limits (repeated 3) `shouldBe` Left (ParseError "Marshal reference work exceeds its bound")
    it "refuses body, depth, node, collection and string bounds" $ do
        let nested = "\x04\x08[\x06[\x06\x30"
        decodeMarshal defaultLimits{maxNestingDepth = 1} nested `shouldSatisfy` isLeft
        decodeMarshal defaultLimits{maxMetadataBytes = 8} nested `shouldSatisfy` isLeft
        decodeMarshal defaultLimits{maxMetadataBytes = 2} nested `shouldSatisfy` isLeft
        decodeMarshal defaultLimits "\x04\x08[\x7f" `shouldSatisfy` isLeft
        decodeMarshal defaultLimits{maxMetadataBytes = 16} "\x04\x08[\x08\x30\x30\x30" `shouldBe` Left (ParseError "Marshal collection count exceeds its bound")
        decodeMarshal defaultLimits{maxMetadataBytes = 16} "\x04\x08\x22\x01\xc8" `shouldBe` Left (ParseError "Marshal strings exceed their byte bound")

damagedSpec :: Spec
damagedSpec = describe "damaged input" . modifyMaxShrinks (const damageShrinks) $
    it "answers every damaged native Marshal document with a value or a refusal" $
        hedgehog $ do
            seeds <- evalIO marshalSeeds
            survivesDamage seeds show (pure . decodeMarshal defaultLimits)

-- The native dependency response and the inflated quick specifications of four genuine gems.
marshalSeeds :: IO (NonEmpty ByteString)
marshalSeeds = do
    dependencies <- readFileBS "test/fixtures/rubygems/dependencies.marshal"
    specifications <- traverse (fmap inflate . readFileBS . quickSpecification) quickSeedGems
    pure (dependencies :| specifications)
  where
    inflate = BSL.toStrict . Zlib.decompress . BSL.fromStrict

quickSpecification :: FilePath -> FilePath
quickSpecification gem = "test/fixtures/rubygems/quick/Marshal.4.8/ecluse-fixture-" <> gem <> ".gemspec.rz"

quickSeedGems :: [FilePath]
quickSeedGems = ["root-1.0.0", "native-1.0.0", "leaf-2.1.0.pre.1", "platform-1.0.0-x86_64-linux-musl"]
