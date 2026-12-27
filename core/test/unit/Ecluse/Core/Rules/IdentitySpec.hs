-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Core.Rules.IdentitySpec (spec) where

import Test.Hspec (Spec, describe, it, shouldBe)

import Ecluse.Core.Ecosystem (Ecosystem (Cargo, Npm, PyPI, RubyGems))
import Ecluse.Core.Package (mkPackageName, mkScope)
import Ecluse.Core.Rules.Identity (identityMatcher, splitIdentity)
import Ecluse.Core.Version (mkVersion)

spec :: Spec
spec = do
    describe "splitIdentity"
        $ for_
            [ ("left-pad", ("left-pad", Nothing))
            , ("left-pad@1.3.0", ("left-pad", Just "1.3.0"))
            , ("@babel/core", ("@babel/core", Nothing))
            , ("@babel/core@7.0.0", ("@babel/core", Just "7.0.0"))
            , ("left-pad@", ("left-pad", Just ""))
            ]
        $ \(ident, parts) -> it ("reads " <> show ident) $ splitIdentity ident `shouldBe` parts

    describe "identityMatcher"
        $ for_
            [ (PyPI, Nothing, "PyYAML", "6.0.1", ["PyYAML", "pyyaml", "PyYAML@6.0.1", "pyyaml@6.0.1.0"], ["pyyaml@6.0.2", "yaml"])
            , (PyPI, Nothing, "typing_extensions", "4.12.0", ["typing-extensions", "Typing.Extensions@4.12"], ["typingextensions"])
            , (PyPI, Nothing, "torch", "1!2.0.0+cu121", ["torch@1!2+cu121"], ["torch@1!2.0.0", "torch@2.0.0+cu121", "torch@1!2.0.0.post1+cu121"])
            , (Cargo, Nothing, "serde_json", "1.0.0", ["serde_json@1.0.0", "Serde-JSON"], ["serde_json@1.0", "serde"])
            , (Cargo, Nothing, "openssl-src", "300.0.0+3.0.0", ["openssl-src@300.0.0+3.0.0", "openssl-src@300.0.0"], ["openssl-src@300.0.1"])
            , (RubyGems, Nothing, "rack", "3.0.0", ["rack", "rack@3.0.0"], ["Rack", "rack@3.0"])
            , (Npm, Nothing, "left-pad", "1.3.0", ["left-pad", "left-pad@1.3.0"], ["left_pad", "Left-Pad", "left-pad@1.3"])
            , (Npm, Just "babel", "core", "7.0.0", ["@babel/core", "@babel/core@7.0.0"], ["core", "babel/core"])
            ]
        $ \(eco, scope, name, version, matched, others) -> do
            let verdict ident = identityMatcher ident (mkPackageName eco (mkScope <$> scope) name) (mkVersion eco version)
            for_ matched $ \ident -> it (show eco <> " " <> toString name <> " is " <> show ident) $ verdict ident `shouldBe` True
            for_ others $ \ident -> it (show eco <> " " <> toString name <> " is not " <> show ident) $ verdict ident `shouldBe` False
