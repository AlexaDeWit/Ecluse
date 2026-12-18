-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

module Ecluse.Core.Registry.RubyGems.RouteSpec (spec) where

import Network.HTTP.Types (methodDelete, methodGet, methodHead, methodPost)
import Test.Hspec

import Ecluse.Core.Registry.RubyGems.Route (rubyGemsRoutes)
import Ecluse.Core.Server.Route (Route (routeName), RouteName (RouteName), matchRoute)

spec :: Spec
spec = describe "Ruby native route captures" $ do
    for_ [methodGet, methodHead] $ \method -> do
        it "claims discovery, admitted info, specifications and archives" $ do
            claimed method ["versions"] `shouldBe` Just (RouteName "versions")
            claimed method ["info", "name"] `shouldBe` Just (RouteName "info")
            claimed method ["api", "v1", "dependencies"] `shouldBe` Nothing
            claimed method ["quick", "Marshal.4.8", "name-1.0-x86_64-linux-musl.gemspec.rz"] `shouldBe` Just (RouteName "compactSpec")
            claimed method ["gems", "name-1.0-x86_64-linux-musl.gem"] `shouldBe` Just (RouteName "artifact")
        it "exposes no names or full-index fallback" $ do
            for_ [["info", "bad/name"], ["names"], ["specs.4.8.gz"], ["api", "v1", "gems", "yank"]] $ \path -> claimed method path `shouldBe` Nothing
        it "answers owner lists and search with the documented 501" $ do
            claimed method ["api", "v1", "gems", "rack", "owners.json"] `shouldBe` Just (RouteName "ownersListJson")
            claimed method ["api", "v1", "gems", "rack", "owners.yaml"] `shouldBe` Just (RouteName "ownersListYaml")
            claimed method ["api", "v1", "search.json"] `shouldBe` Just (RouteName "searchJson")
            claimed method ["api", "v1", "search.yaml"] `shouldBe` Just (RouteName "searchYaml")
    it "claims the native publication method" $
        claimed methodPost ["api", "v1", "gems"] `shouldBe` Just (RouteName "publish")
    it "answers yank and owner changes with the documented 501" $ do
        claimed methodDelete ["api", "v1", "gems", "yank"] `shouldBe` Just (RouteName "yank")
        claimed methodPost ["api", "v1", "gems", "rack", "owners"] `shouldBe` Just (RouteName "ownersAdd")
        claimed methodDelete ["api", "v1", "gems", "rack", "owners"] `shouldBe` Just (RouteName "ownersRemove")
        claimed methodDelete ["api", "v1", "gems", "bad/name", "owners"] `shouldBe` Nothing
  where
    claimed method path = routeName . fst <$> matchRoute rubyGemsRoutes method [] path
