-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

-- | Modern Bundler uses named metadata, compact specifications and gated archives.
module Ecluse.Core.Registry.RubyGems.Route (
    rubyGemsRouter,
    rubyGemsRouteSpecs,
    rubyGemsRoutes,
) where

import Data.List.NonEmpty qualified as NE
import Network.HTTP.Types (status403, status404, status405, status500, status501)

import Ecluse.Core.Registry.RubyGems.Handlers.CompactIndex (serveDirectory, serveInfo)
import Ecluse.Core.Registry.RubyGems.Handlers.Coordinate (serveCompactSpec, serveGemArtifact)
import Ecluse.Core.Registry.RubyGems.Project (gemFileStem, projectName)
import Ecluse.Core.Registry.RubyGems.Route.Response (rubyContract, rubyReplies)
import Ecluse.Core.Server.Context (MountRouter, ResponseAction (..), RouteAction (RouteAction))
import Ecluse.Core.Server.Contract (BodySchema (SchemaOpaque, SchemaText), PassthroughBody (..), PassthroughResponse, RequestSpec (RequestSpec), ResponseChoice (..), ResponseContract, ResponseValue, chooseContract, emptyContract, mediaContract, passthroughContract, passthroughResponse, plainTextRefusal, responseValue)
import Ecluse.Core.Server.Path (Filename, mkFilename, unFilename)
import Ecluse.Core.Server.Pipeline.Packument (PackumentReplies (..))
import Ecluse.Core.Server.Pipeline.Publish (PublishReplies (..), servePublish)
import Ecluse.Core.Server.Pipeline.Tarball.Types (TarballReplies (..))
import Ecluse.Core.Server.Response (mkRefusal, renderRefusal)
import Ecluse.Core.Server.Route (Capture (..), MediaNegotiation (AcceptsAnything), MethodMatch (MethodDelete, MethodPost, MethodRead), PatternSeg (..), Route (Route), RouteName (RouteName), answering, routerOf)
import Ecluse.Core.Server.RouteDescription (RouteSpec, catchAllSpecs, specsOf, unsupportedPathParam)

-- | The same native route table drives dispatch and API documentation.
rubyGemsRouter :: MountRouter
rubyGemsRouter = routerOf notFound rubyGemsRoutes

-- | Native discovery and per-gem reads share the admitted installation path.
rubyGemsRoutes :: [Route Filename]
rubyGemsRoutes =
    [ Route
        (RouteName "versions")
        MethodRead
        AcceptsAnything
        [SegLit "versions"]
        (\_ captures -> RunPipeline metadataFallback serveDirectory <$ guard (null captures))
        "Discover native gem names and versions"
        "Combines bounded public discovery with the current caller-authorised private directory. Discovery does not grant admission."
        Nothing
        (rubyContract "text/plain")
    , Route
        (RouteName "info")
        MethodRead
        AcceptsAnything
        [SegLit "info", SegCap nameCapture]
        ( \_ -> \case
            [file] -> do
                name <- rightToMaybe (projectName (unFilename file))
                Just (RunPipeline metadataFallback (serveInfo name))
            _ -> Nothing
        )
        "Read admitted Compact Index metadata"
        "Returns exact admitted native rows with the winning archive SHA-256 and current runtime requirements."
        Nothing
        (rubyContract "text/plain")
    , Route
        (RouteName "compactSpec")
        MethodRead
        AcceptsAnything
        (map SegLit ["quick", "Marshal.4.8"] <> [SegCapSuffix nativeCapture ".gemspec.rz"])
        (\_ -> \case [file] -> Just (RunPipeline metadataFallback (serveCompactSpec file)); _ -> Nothing)
        "Read an admitted compact specification"
        "Relays original validated native bytes for the exact admitted package, raw version and platform."
        Nothing
        (rubyContract "application/octet-stream")
    , Route
        (RouteName "artifact")
        MethodRead
        AcceptsAnything
        [SegLit "gems", SegCapSuffix nativeCapture ".gem"]
        (\method -> \case [file] -> Just (RunPipeline (SecondResponse (plainTextRefusal status500 [] "internal server error")) (\request respond -> serveGemArtifact artifactReplies method file request (respond . SecondResponse) (respond . FirstResponse))); _ -> Nothing)
        "Read an admitted gem archive"
        "Resolves the exact native coordinate before current artifact admission and caller-authorised relay."
        Nothing
        (chooseContract (rubyContract "application/octet-stream") artifactContract)
    , Route
        (RouteName "publish")
        MethodPost
        AcceptsAnything
        (map SegLit ["api", "v1", "gems"])
        (\_ captures -> RunPipeline (plainTextRefusal status500 [] "internal server error") (servePublish publishReplies Nothing) <$ guard (null captures))
        "Publish a first-party gem"
        "Validates the complete native archive and package identity before relaying unchanged bytes under publication authority. Disabled publication returns 405."
        (Just (RequestSpec "The complete built .gem archive." True (SchemaOpaque "application/octet-stream")))
        publishContract
    , managementRoute "yank" MethodDelete (gemsSegs ["yank"]) "Yank a gem version (not supported)" "Écluse does not change a version's yank state, so it returns `501` rather than the `404` an unrouted path takes. The publication target owns yank state, and a publisher yanks there."
    , managementRoute "ownersListJson" MethodRead (ownerSegs "owners.json") "List a gem's owners (not supported)" ownersListDescription
    , managementRoute "ownersListYaml" MethodRead (ownerSegs "owners.yaml") "List a gem's owners (not supported)" ownersListDescription
    , managementRoute "ownersAdd" MethodPost (ownerSegs "owners") "Add a gem owner (not supported)" ownersChangeDescription
    , managementRoute "ownersRemove" MethodDelete (ownerSegs "owners") "Remove a gem owner (not supported)" ownersChangeDescription
    , managementRoute "searchJson" MethodRead (apiSegs ["search.json"]) "Search gems (not supported)" searchDescription
    , managementRoute "searchYaml" MethodRead (apiSegs ["search.yaml"]) "Search gems (not supported)" searchDescription
    ]
  where
    apiSegs = map SegLit . (["api", "v1"] <>)
    gemsSegs = apiSegs . ("gems" :)
    ownerSegs owners = gemsSegs [] <> [SegCap nameCapture, SegLit owners]
    ownersListDescription = "Écluse keeps no ownership records, so it returns `501` rather than the `404` an unrouted path takes. The publication target owns a gem's owners."
    ownersChangeDescription = "Écluse keeps no ownership records, so it returns `501` rather than the `404` an unrouted path takes. A publisher changes a gem's owners at the publication target."
    searchDescription = "Search is a discovery convenience, not an install path, so Écluse returns `501`. Use the public registry's website to discover gems."
    metadataFallback = packumentInternal rubyReplies [] (mkRefusal Nothing "internal server error")

-- A registry management operation Écluse does not implement answers a documented @501@ that the gem client prints.
managementRoute :: Text -> MethodMatch -> [PatternSeg Filename] -> Text -> Text -> Route Filename
managementRoute name method segs summary description =
    Route (RouteName name) method AcceptsAnything segs (answering managementAnswer) summary description Nothing managementContract

managementContract :: ResponseContract (ResponseValue LByteString)
managementContract = mediaContract status501 "Not implemented: Écluse relays publication only." (SchemaText "text/plain")

managementAnswer :: ResponseValue LByteString
managementAnswer = responseValue [("Cache-Control", "no-store")] "This registry supports publication only. Yank, ownership and search belong to the publication target or the public registry."

nameCapture :: Capture Filename
nameCapture = Capture "gem" "The native gem name." consume (\file -> [unFilename file])
  where
    consume = \case
        name : rest -> do
            _ <- rightToMaybe (projectName name)
            file <- mkFilename name
            pure (file, rest)
        _ -> Nothing

nativeCapture :: Capture Filename
nativeCapture = Capture "coordinate" "The native package, raw version and platform filename stem." consume (maybeToList . gemFileStem . unFilename)
  where
    consume = \case
        stem : rest -> (,rest) <$> mkFilename (stem <> ".gem")
        _ -> Nothing

artifactContract :: ResponseContract PassthroughResponse
artifactContract = passthroughContract "Relays the selected gem archive and preserves upstream statuses. Local errors retain authentication, admission, integrity and availability failures. A private upstream reply that was invalid or unusable answers a local `502`."

artifactReplies :: TarballReplies PassthroughResponse
artifactReplies =
    TarballReplies
        { tarballError = \status headers -> plainTextRefusal status headers . renderRefusal
        , tarballPrivateRefused = \_ -> tarballError artifactReplies status403
        , tarballStream = \status headers -> passthroughResponse status headers . PassthroughStream
        , tarballEmpty = \status headers -> passthroughResponse status headers PassthroughEmpty
        }

publishContract :: ResponseContract PassthroughResponse
publishContract = passthroughContract "Relays the publication target status after body validation and first-party authorisation."

publishReplies :: PublishReplies PassthroughResponse
publishReplies =
    PublishReplies
        { publishAllowedMethods = "POST"
        , publishDisabledReply = \headers _ -> plainTextRefusal status405 headers "publishing is not enabled on this mount"
        , publishRelayed = \status headers -> passthroughResponse status headers . PassthroughBytes
        , publishError = plainTextRefusal
        }

notFoundContract :: ResponseContract (ResponseValue ())
notFoundContract = emptyContract status404 "No native route claims this path."

notFound :: RouteAction
notFound = RouteAction notFoundContract (AnswerLocally (responseValue [] ()))

-- | Publish the routes and structural fallback from the same contracts used at runtime.
rubyGemsRouteSpecs :: NonEmpty RouteSpec
rubyGemsRouteSpecs = catchAllSpecs notFoundContract unsupportedPathParam `NE.appendList` concatMap specsOf rubyGemsRoutes
