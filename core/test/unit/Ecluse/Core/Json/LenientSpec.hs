-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Core.Json.LenientSpec (spec) where

import Data.Aeson (Object, Value (Array, Bool, Null, Number, Object, String), parseJSON)
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (parseMaybe)
import Test.Hspec (Spec, describe, it, shouldBe)

import Ecluse.Core.Json.Lenient (lenientOptional, lenientOptionalWith, valueKind)

{- | Direct tests for the shared lenient-decode primitives, pinning them in isolation.
"Ecluse.Core.Registry.Npm.WireSpec" covers the npm consumers end to end.
-}
spec :: Spec
spec = do
    lenientOptionalSpec
    valueKindSpec

lenientOptionalSpec :: Spec
lenientOptionalSpec = describe "lenientOptional" $ do
    it "reads a well-formed value as Just" $
        readLenientInt (objOf (Number 4096)) `shouldBe` Just (Just 4096)

    it "degrades a wrong-typed value to Nothing rather than failing the decode" $
        readLenientInt (objOf (String "big")) `shouldBe` Just Nothing

    it "degrades a fractional number to Nothing (outside the Int target)" $
        readLenientInt (objOf (Number 1.5)) `shouldBe` Just Nothing

    it "degrades an out-of-range number to Nothing" $
        readLenientInt (objOf (Number 1e400)) `shouldBe` Just Nothing

    it "reads an absent field as Nothing" $
        readLenientInt KeyMap.empty `shouldBe` Just Nothing

    it "reads a null field as Nothing" $
        readLenientInt (objOf Null) `shouldBe` Just Nothing

    it "decodes through a given decoder, and degrades what that decoder refuses" $ do
        let readDoubled = parseMaybe (\o -> lenientOptionalWith (fmap (* 2) . parseJSON) o "n") :: Object -> Maybe (Maybe Int)
        readDoubled (objOf (Number 21)) `shouldBe` Just (Just 42)
        readDoubled (objOf (String "big")) `shouldBe` Just Nothing

valueKindSpec :: Spec
valueKindSpec = describe "valueKind" $ do
    it "names an object" $ valueKind (Object KeyMap.empty) `shouldBe` "an object"
    it "names a string" $ valueKind (String "x") `shouldBe` "a string"
    it "names an array" $ valueKind (Array mempty) `shouldBe` "an array"
    it "names a number" $ valueKind (Number 1) `shouldBe` "a number"
    it "names a boolean" $ valueKind (Bool True) `shouldBe` "a boolean"
    it "names null" $ valueKind Null `shouldBe` "null"

{- | Run 'lenientOptional' for an 'Int' field @n@, exposing the two-layer 'Maybe'. The outer
layer is the parser, which always succeeds, and the inner layer is the field's lenient presence.
-}
readLenientInt :: Object -> Maybe (Maybe Int)
readLenientInt = parseMaybe (`lenientOptional` "n")

-- | A single-field object @{"n": v}@ for the reads above.
objOf :: Value -> Object
objOf v = KeyMap.fromList [("n", v)]
