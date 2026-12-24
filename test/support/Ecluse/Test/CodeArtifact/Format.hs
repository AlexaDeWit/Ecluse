-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The four package formats as a registry serves and accepts them, kept apart from the repositories that hold
the files. The modelled CodeArtifact and the public registry beside it read the same layouts.
-}
module Ecluse.Test.CodeArtifact.Format (
    -- * Files
    StoredFile (..),
    sha256Hex,

    -- * Reading
    Wanted (..),
    wanted,
    Rendering (..),
    faithful,
    renderListing,
    discovery,
    gemDirectory,

    -- * Publishing
    decodePublication,
) where

import Data.Aeson (Object, Value (Array, Bool, Object, String), decodeStrict, encode, object, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteArray.Encoding (Base (Base64), convertFromBase)
import Data.ByteString qualified as BS
import Data.List (dropWhileEnd, lookup)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Network.HTTP.Types (hContentType)
import Network.Wai (Request, pathInfo, requestHeaders, requestMethod)
import Network.Wai.Parse (FileInfo (fileContent, fileName))

import Ecluse.Core.Ecosystem (Ecosystem (Cargo, Npm, PyPI, RubyGems))
import Ecluse.Test.CodeArtifact.Behaviour (PyPIDigest (DigestBoth, DigestSha256, DigestSha512Only))
import Ecluse.Test.Package (hexSha256Of, hexSha512Of, sriSha512Of)
import Ecluse.Test.Registry.Cargo.Fixtures (cargoShard, cargoViewDiscovery)
import Ecluse.Test.Registry.Cargo.Reference (UploadFrame (..), referenceUpload)
import Ecluse.Test.Registry.PyPI.Multipart (decodeUpload)

-- | One published file and the listing row its publication describes it with.
data StoredFile = StoredFile
    { sfPackage :: Text
    , sfVersion :: Text
    , sfName :: Text
    , sfBytes :: ByteString
    , sfRow :: Value
    -- ^ npm: the version's manifest. PyPI: the file's own fields. Cargo: the index record. RubyGems: the @\/info@ row.
    }
    deriving stock (Eq, Show)

-- | The digest a published file is known by.
sha256Hex :: StoredFile -> Text
sha256Hex = hexSha256Of . sfBytes

-- | What a read of one repository root asks for.
data Wanted
    = WantsListing Text
    | WantsFile Text
    | WantsCompactSpec Text
    | WantsCompanion Text
    | WantsDiscovery
    | WantsDirectory
    | WantsNothing
    deriving stock (Eq, Show)

-- | Read a request path beneath the repository root in the format's own layout.
wanted :: Ecosystem -> [StoredFile] -> [Text] -> Wanted
wanted eco files segments = case (eco, dropWhileEnd T.null segments) of
    (Npm, [package]) -> WantsListing package
    (Npm, [_, "-", file]) -> WantsFile file
    (PyPI, ["simple", package]) -> WantsListing package
    (PyPI, ["simple", _, _, file]) -> maybe (WantsFile file) WantsCompanion (T.stripSuffix ".metadata" file)
    (Cargo, ["config.json"]) -> WantsDiscovery
    (Cargo, ["crates", _, _, file]) -> WantsFile file
    (Cargo, shard@(_ : _)) -> maybe WantsNothing WantsListing (find ((== T.intercalate "/" shard) . cargoShard) (ordNub (map sfPackage files)))
    (RubyGems, ["versions"]) -> WantsDirectory
    (RubyGems, ["info", package]) -> WantsListing package
    (RubyGems, ["gems", file]) -> WantsFile file
    (RubyGems, ["quick", "Marshal.4.8", file]) -> maybe WantsNothing (WantsCompactSpec . (<> ".gem")) (T.stripSuffix ".gemspec.rz" file)
    _ -> WantsNothing

-- | The parts of a listing that registries differ on.
data Rendering = Rendering
    { rDigest :: PyPIDigest
    , rRequiresPython :: Bool
    , rRelativeUrls :: Bool
    , rCompanions :: Bool
    , rGemChecksums :: Bool
    , rWholeCargoRows :: Bool
    }

-- | Every field each format declares.
faithful :: Rendering
faithful = Rendering DigestSha256 True False False True True

-- | The listing of one package's files, with its content type. The base is the repository root's own URL.
renderListing :: Ecosystem -> Rendering -> Text -> Text -> [StoredFile] -> (ByteString, LByteString)
renderListing eco rendering base package files = case eco of
    Npm ->
        ( "application/json"
        , encode . object $
            [ "name" .= package
            , "versions" .= object [Key.fromText (sfVersion file) .= npmVersion file | file <- files]
            , "dist-tags" .= object ["latest" .= sfVersion file | file <- take 1 (reverse files)]
            ]
        )
    PyPI ->
        ( "application/vnd.pypi.simple.v1+json"
        , encode . object $
            [ "meta" .= object ["api-version" .= ("1.1" :: Text)]
            , "name" .= package
            , "versions" .= ordNub (map sfVersion files)
            , "files" .= map pypiFile files
            ]
        )
    Cargo -> ("text/plain", foldMap ((<> "\n") . encode . cargoRow . sfRow) files)
    RubyGems -> ("text/plain; charset=utf-8", encodeUtf8 ("---\n" <> T.unlines [gemRow row | String row <- map sfRow files]))
  where
    npmVersion file = with ["dist" .= object ["tarball" .= (base <> "/" <> package <> "/-/" <> sfName file), "integrity" .= sriSha512Of (sfBytes file)]] (sfRow file)
    pypiFile file =
        with
            (["filename" .= sfName file, "url" .= pypiUrl file, "hashes" .= pypiHashes file, "size" .= BS.length (sfBytes file)] <> ["core-metadata" .= True | rCompanions rendering])
            (if rRequiresPython rendering then sfRow file else without "requires-python" (sfRow file))
    pypiUrl file = (if rRelativeUrls rendering then "" else base <> "/simple/" <> package <> "/") <> sfVersion file <> "/" <> sfName file
    pypiHashes file = case rDigest rendering of
        DigestSha256 -> object ["sha256" .= sha256Hex file]
        DigestBoth -> object ["sha256" .= sha256Hex file, "sha512" .= hexSha512Of (sfBytes file)]
        DigestSha512Only -> object ["sha512" .= hexSha512Of (sfBytes file)]
    cargoRow = \case
        Object row | not (rWholeCargoRows rendering) -> Object (KeyMap.filterWithKey (\key _ -> key `elem` ["name", "vers", "deps", "cksum", "features", "yanked"]) row)
        row -> row
    gemRow row
        | rGemChecksums rendering = row
        | otherwise =
            let (release, fields) = T.breakOn "|" row
             in release <> "|" <> T.intercalate "," (filter (not . T.isPrefixOf "checksum:") (T.splitOn "," (T.drop 1 fields)))

-- | Cargo's @config.json@ for a registry whose files and publication sit beneath one root.
discovery :: Text -> Bool -> ByteString
discovery base = cargoViewDiscovery base (Just base)

-- | The Compact Index's @\/versions@ file: each gem's releases on one row, which ends in a digest of its @\/info@ file.
gemDirectory :: [StoredFile] -> LByteString
gemDirectory files = encodeUtf8 ("created_at: 2026-01-01T00:00:00Z\n---\n" <> T.unlines (map row (ordNub (map sfPackage files))))
  where
    row package = T.unwords [package, T.intercalate "," [T.takeWhile (/= ' ') release | StoredFile{sfPackage = held, sfRow = String release} <- files, held == package], T.take 32 (hexSha256Of (encodeUtf8 package))]

with :: [(Key.Key, Value)] -> Value -> Value
with fields = \case
    Object row -> Object (KeyMap.union (KeyMap.fromList fields) row)
    _ -> object fields

without :: Key.Key -> Value -> Value
without key = \case
    Object row -> Object (KeyMap.delete key row)
    row -> row

{- | Read a client's publication, at the path its format publishes to. A gem states its row inside its own archive,
so the caller supplies the rows of the gems it knows, by SHA-256.
-}
decodePublication :: Ecosystem -> Map Text StoredFile -> Request -> ByteString -> IO (Either Text StoredFile)
decodePublication eco gems request body = case (eco, requestMethod request, dropWhileEnd T.null (pathInfo request)) of
    (Npm, "PUT", [_, _, package]) -> pure (npmPublication package =<< maybeToRight "the publication is not JSON" (decodeStrict body))
    (PyPI, "POST", [_, _]) -> (>>= uncurry pypiPublication) <$> decodeUpload (lookup hContentType (requestHeaders request)) body
    (Cargo, "PUT", [_, _, "api", "v1", "crates", "new"]) -> pure (cargoPublication =<< referenceUpload body)
    (RubyGems, "POST", [_, _, "api", "v1", "gems"]) -> pure (maybeToRight "the archive is not a gem of this fixture" (Map.lookup (hexSha256Of body) gems))
    _ -> pure (Left "this path accepts no publication")

npmPublication :: Text -> Object -> Either Text StoredFile
npmPublication package document = do
    versions <- objectAt "versions" document
    attachments <- objectAt "_attachments" document
    case (KeyMap.toList versions, KeyMap.toList attachments) of
        ([(version, manifest)], [(file, Object attachment)]) -> do
            encoded <- textAt "data" attachment
            bytes <- first toText (convertFromBase Base64 (encodeUtf8 encoded :: ByteString) :: Either String ByteString)
            pure (StoredFile package (Key.toText version) (Key.toText file) bytes manifest)
        _ -> Left "an npm publication carries one version and one tarball"

pypiPublication :: [(ByteString, ByteString)] -> FileInfo LByteString -> Either Text StoredFile
pypiPublication fields file = do
    package <- field "name"
    version <- field "version"
    digest <- field "sha256_digest"
    let bytes = toStrict (fileContent file)
    unless (digest == hexSha256Of bytes) (Left "the declared digest is not the content's")
    pure (StoredFile package version (decodeUtf8 (fileName file)) bytes (object (["requires-python" .= requirement | Right requirement <- [field "requires_python"]] <> ["yanked" .= False])))
  where
    field :: ByteString -> Either Text Text
    field name = maybeToRight ("the upload lacks " <> decodeUtf8 name) (decodeUtf8 <$> lookup name fields)

-- The index row carries over what the upload declares. Dependency renames are outside this model.
cargoPublication :: UploadFrame -> Either Text StoredFile
cargoPublication (UploadFrame metadata archive) = do
    name <- textAt "name" metadata
    version <- textAt "vers" metadata
    case KeyMap.lookup "deps" metadata of
        Just (Array dependencies) | null dependencies -> pass
        _ -> Left "this model takes crates without dependencies"
    let kept = KeyMap.filterWithKey (\key _ -> key `elem` ["name", "vers", "deps", "features", "links", "rust_version"]) metadata
        row = KeyMap.fromList [("cksum", String (hexSha256Of archive)), ("yanked", Bool False)] <> kept
    pure (StoredFile name version (name <> "-" <> version <> ".crate") archive (Object row))

objectAt :: Key.Key -> Object -> Either Text Object
objectAt key fields = case KeyMap.lookup key fields of
    Just (Object found) -> Right found
    _ -> Left ("the publication lacks the object " <> Key.toText key)

textAt :: Key.Key -> Object -> Either Text Text
textAt key fields = case KeyMap.lookup key fields of
    Just (String found) -> Right found
    _ -> Left ("the publication lacks the string " <> Key.toText key)
