-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | The YAML event reader refuses object hooks, ambiguity and reference amplification.
module Ecluse.Core.Registry.RubyGems.Archive.YamlSpec (spec) where

import Data.Aeson (Value (String), eitherDecodeStrict', toJSON)
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Test.Hspec

import Ecluse.Core.Registry (ParseError (..))
import Ecluse.Core.Registry.RubyGems.Archive.Yaml
import Ecluse.Core.Security.Limits (Limits (..), defaultLimits)
import Ecluse.Test.Support (expectRight)

spec :: Spec
spec = describe "inert bounded gem YAML" $ do
    it "resolves completed native aliases without object construction" $ do
        value <- decode defaultLimits "---\na: &version !ruby/object:Gem::Version {version: '1.0'}\nb: *version\n" >>= expectRight
        fields <- expectRight (yamlMapping value)
        Map.lookup "a" fields `shouldBe` Map.lookup "b" fields
    it "reads aliases produced by Ruby's Psych emitter" $ do
        bytes <- readFileBS "test/fixtures/rubygems/aliases.yaml"
        value <- decode defaultLimits bytes >>= expectRight
        fields <- expectRight (yamlMapping value)
        Map.lookup "first" fields `shouldBe` Map.lookup "second" fields
        decoded <- readFileBS "test/fixtures/rubygems/aliases.json" >>= expectRight . eitherDecodeStrict'
        plainValue value `shouldBe` decoded
    it "refuses cycles, forward aliases, duplicate keys, merge keys and unknown tags" $
        for_ ["--- &a [*a]", "--- [*missing]", "--- {name: one, name: two}", "--- {a: &a {}, b: {<<: *a}}", "--- !ruby/object:Kernel {}", "--- one\n--- two", "--- [unterminated", "--- {? " <> BS.replicate 1025 97 <> " : b}"] $ \bytes -> do
            result <- decode defaultLimits bytes
            result `shouldSatisfy` isLeft
    it "decodes a binary scalar as Ruby does and refuses one that is not Base64" $ do
        for_ ["!binary", "!!binary"] $ \tag -> do
            value <- decode defaultLimits ("--- " <> tag <> " |-\n  b3du\n  ZWQ=\n") >>= expectRight
            yamlNativeText value `shouldBe` Right "owned"
        decode defaultLimits "--- !binary 'b3du!'" `shouldReturn` Left (ParseError "malformed YAML binary scalar")
    it "knows the scalars that Psych loads as nil" $
        for_ [("--- ~", True), ("--- null", True), ("--- ! ''", True), ("--- '~'", False), ("--- 010", False), ("--- []", False)] $ \(bytes, expected) -> do
            value <- decode defaultLimits bytes >>= expectRight
            isYamlNull value `shouldBe` expected
    it "accepts a key of 1 KiB" $
        decode defaultLimits ("--- {? " <> BS.replicate 1024 97 <> " : b}") >>= (`shouldSatisfy` isRight)
    it "refuses the reached depth, node, byte and alias-work bounds" $ do
        decode defaultLimits{maxNestingDepth = 1} "--- [[[one]]]" >>= (`shouldSatisfy` isLeft)
        decode defaultLimits{maxMetadataBytes = 32} "--- [one, two, three, four]" >>= (`shouldSatisfy` isLeft)
        decode defaultLimits{maxMetadataBytes = 4} "--- one" >>= (`shouldSatisfy` isLeft)
        decode defaultLimits{maxMetadataBytes = 240} "--- [ &a [one, two, three], &b [*a, *a, *a], *b, *b, *b]" >>= (`shouldSatisfy` isLeft)

decode :: Limits -> ByteString -> IO (Either ParseError YamlValue)
decode limits = decodeYaml limits (const (pure ()))

-- The JSON form of an untagged document of strings, as Ruby's reference wrote aliases.json.
plainValue :: YamlValue -> Value
plainValue = \case
    YamlScalar _ _ text -> String text
    YamlSequence _ values -> toJSON (map plainValue values)
    YamlMapping _ fields -> toJSON (Map.map plainValue fields)
