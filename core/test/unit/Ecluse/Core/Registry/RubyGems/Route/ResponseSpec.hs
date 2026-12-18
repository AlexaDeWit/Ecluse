-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Closed Ruby metadata replies keep the shared refusal classes and their quiet bodies.
module Ecluse.Core.Registry.RubyGems.Route.ResponseSpec (spec) where

import Data.List (lookup)
import Network.HTTP.Types (status400, status403, status404, status500)
import Network.Wai (responseHeaders, responseStatus)
import Test.Hspec

import Ecluse.Core.Registry.RubyGems.Route.Response (rubyBadRequest, rubyContract, rubyReplies)
import Ecluse.Core.Server.Contract (responseToWai)
import Ecluse.Core.Server.Pipeline.Packument (PackumentReplies (packumentDenied, packumentInternal, packumentNotFound, packumentPrivateRefused, packumentUnauthorised))
import Ecluse.Core.Server.Response (mkHelpMessage, mkRefusal)
import Ecluse.Test.Server.Handler (responseBytes)

spec :: Spec
spec = describe "Ruby metadata replies" $ do
    it "answers malformed native requests with 400 before any admission" $ do
        let response = respond (rubyBadRequest "malformed gem name")
        responseStatus response `shouldBe` status400
        responseBytes response `shouldReturn` "malformed gem name"

    it "maps a private 401 or 403 to a local 403 without a challenge" $
        for_ [401, 403] $ \code -> do
            let response = respond (packumentPrivateRefused rubyReplies code [("Cache-Control", "no-store")] (mkRefusal Nothing "private access was refused"))
            responseStatus response `shouldBe` status403
            lookup "WWW-Authenticate" (responseHeaders response) `shouldBe` Nothing
            lookup "Cache-Control" (responseHeaders response) `shouldBe` Just "no-store"

    it "renders the exact policy reason and appends configured help once" $
        for_ [(Nothing, "rack@3.1.8 was denied by age"), (Just (mkHelpMessage "Contact the platform team."), "rack@3.1.8 was denied by age Contact the platform team.")] $ \(help, expected) -> do
            let response = respond (packumentDenied rubyReplies [] (mkRefusal help "rack@3.1.8 was denied by age"))
            responseStatus response `shouldBe` status404
            responseBytes response `shouldReturn` expected

    it "renders a public evaluation failure as 500 with its reason" $ do
        let response = respond (packumentInternal rubyReplies [] (mkRefusal Nothing "rack@3.1.8 could not be evaluated"))
        responseStatus response `shouldBe` status500
        responseBytes response `shouldReturn` "rack@3.1.8 could not be evaluated"

    it "renders the local reason for authentication, access refusals and misses, as npm does" $ do
        let refusal = mkRefusal (Just (mkHelpMessage "Contact the platform team.")) "the compact specification is absent"
        for_ [packumentUnauthorised rubyReplies [] refusal, packumentNotFound rubyReplies [] refusal, packumentPrivateRefused rubyReplies 403 [] refusal] $ \reply ->
            responseBytes (respond reply) `shouldReturn` "the compact specification is absent Contact the platform team."
  where
    respond = responseToWai (rubyContract "text/plain")
