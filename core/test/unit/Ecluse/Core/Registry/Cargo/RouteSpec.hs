-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Documented native Cargo paths keep one publication route at the registry's API base, and answer the registry's
management operations with a documented @501@.
-}
module Ecluse.Core.Registry.Cargo.RouteSpec (spec) where

import Network.HTTP.Types (methodDelete, methodGet, methodHead, methodPost, methodPut, status501)
import Network.HTTP.Types.Method (StdMethod (PUT))
import Test.Hspec

import Ecluse.Core.Registry.Cargo.Route (cargoRouteSpecs)
import Ecluse.Core.Registry.Cargo.Route.Internal (cargoRoutes)
import Ecluse.Core.Server.Contract (ResponseDoc (responseStatus), ResponseStatus (ExactResponse))
import Ecluse.Core.Server.Route (Route (routeName), RouteName (RouteName), matchRoute)
import Ecluse.Core.Server.RouteDescription (PathSeg (Lit), RouteSpec (rsMethod, rsName, rsOutcomes, rsPattern))

spec :: Spec
spec = do
    describe "cargoRouteSpecs" $
        it "exposes publication only at the registry's API base" $
            [rsPattern route | route <- toList cargoRouteSpecs, rsMethod route == PUT, rsName route == RouteName "publish"]
                `shouldBe` [map Lit ["api", "v1", "crates", "new"]]
    describe "registry management operations" $ do
        it "claims yank, unyank, owners and search under their native methods" $ do
            claimed methodDelete ["api", "v1", "crates", "serde", "1.0.0", "yank"] `shouldBe` Just (RouteName "yank")
            claimed methodPut ["api", "v1", "crates", "serde", "1.0.0", "unyank"] `shouldBe` Just (RouteName "unyank")
            claimed methodGet ["api", "v1", "crates", "serde", "owners"] `shouldBe` Just (RouteName "ownersList")
            claimed methodPut ["api", "v1", "crates", "serde", "owners"] `shouldBe` Just (RouteName "ownersAdd")
            claimed methodDelete ["api", "v1", "crates", "serde", "owners"] `shouldBe` Just (RouteName "ownersRemove")
            claimed methodGet ["api", "v1", "crates"] `shouldBe` Just (RouteName "search")
            claimed methodHead ["api", "v1", "crates"] `shouldBe` Just (RouteName "search")
        it "leaves publication and malformed coordinates to their own routes" $ do
            claimed methodPut ["api", "v1", "crates", "new"] `shouldBe` Just (RouteName "publish")
            claimed methodPost ["api", "v1", "crates", "serde", "owners"] `shouldBe` Nothing
            claimed methodDelete ["api", "v1", "crates", "bad name", "1.0.0", "yank"] `shouldBe` Nothing
        it "documents every management operation as one 501 outcome" $
            for_ ["yank", "unyank", "ownersList", "ownersAdd", "ownersRemove", "search"] $ \name ->
                [map responseStatus (rsOutcomes route) | route <- toList cargoRouteSpecs, rsName route == RouteName name]
                    `shouldBe` [[ExactResponse status501]]
  where
    claimed method path = routeName . fst <$> matchRoute cargoRoutes method [] path
