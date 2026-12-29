-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | A specification built from a gem carries what Ruby wrote for the same gem.
module Ecluse.Core.Registry.RubyGems.Archive.CompactSpec (spec) where

import Codec.Compression.GZip qualified as GZip
import Data.ByteString qualified as BS
import System.Directory (listDirectory)
import Test.Hspec

import Ecluse.Core.Package (renderPackageName)
import Ecluse.Core.Registry (ParseError (..))
import Ecluse.Core.Registry.Archive.Inflate (InflateFormat (GzipMembers, ZlibStream), inflateBounded)
import Ecluse.Core.Registry.RubyGems.Archive (derivedCompactSpec, gemMetadataMember)
import Ecluse.Core.Registry.RubyGems.Archive.Compact (nativePlatformParts)
import Ecluse.Core.Registry.RubyGems.CompactSpec (GemSpecification (specificationDependencies, specificationRequiredRubyGems), compactSpecification, decodeCompactSpec)
import Ecluse.Core.Registry.RubyGems.Document (GemDependency (gdName))
import Ecluse.Core.Registry.RubyGems.Marshal
import Ecluse.Core.Registry.RubyGems.Project (gemFileStem)
import Ecluse.Core.Security.Limits (Limits (..), defaultLimits)
import Ecluse.Test.Support (expectRight)

spec :: Spec
spec = describe "a compact specification built from its gem" $ do
    it "holds every field of the specification Ruby dumped for each genuine gem" $ do
        names <- listDirectory (toString gems)
        names `shouldSatisfy` not . null
        for_ names $ \name -> do
            stem <- maybe (fail "a fixture is not a gem") pure (stripGem name)
            native <- readFileBS ("test/fixtures/rubygems/quick/Marshal.4.8/" <> stem <> ".gemspec.rz") >>= tree
            derived <- deriveFrom name >>= expectRight >>= tree
            (name, derived) `shouldBe` (name, native)
    it "reads a gem in pieces and refuses one with no metadata, a cut or a bound" $ do
        bytes <- readFileBS (toString gems <> "/ecluse-fixture-root-1.0.0.gem")
        whole <- member defaultLimits [bytes] >>= expectRight
        member defaultLimits (chunksOf 700 bytes) `shouldReturn` Right whole
        -- Its size is no bound, because the worker mirrors gems far past the proxy's own artifact limit.
        member defaultLimits{maxMirrorArtifactBytes = 1} [bytes] `shouldReturn` Right whole
        for_
            [ (defaultLimits, [BS.take 1024 bytes])
            , (defaultLimits, [BS.replicate 1024 0])
            , (defaultLimits{maxMetadataBytes = 16}, [bytes])
            ]
            $ \(limits, chunks) -> member limits chunks >>= (`shouldSatisfy` isLeft)
        derivedCompactSpec defaultLimits free (BS.drop 1 whole) >>= (`shouldSatisfy` isLeft)
    it "refuses metadata whose aliases or numbers grow past what the author wrote, before building anything" $ do
        plain <- readFileBS (toString gems <> "/ecluse-fixture-root-1.0.0.gem") >>= member defaultLimits . one >>= expectRight
        yaml <- inflateBounded (GzipMembers 1) "too long" (maxMetadataBytes defaultLimits) free plain >>= expectRight
        let rows = filter (not . BS.null) (BS.split 10 yaml)
            derived changed = derivedCompactSpec defaultLimits free (toStrict (GZip.compress (toLazy (BS.intercalate "\n" changed <> "\n"))))
            replacing key row = [if (key <> ":") `BS.isPrefixOf` held then key <> ": " <> row else held | held <- rows]
        derived rows >>= (`shouldSatisfy` isRight)
        derived (replacing "summary" "[&a x, *a]") >>= (`shouldSatisfy` isLeft)
        derived (replacing "description" ("[&a word" <> BS.concat (replicate 100 ", *a") <> "]")) >>= (`shouldSatisfy` isRight)
        derived (replacing "description" ("[&a " <> BS.replicate 1048576 97 <> BS.concat (replicate 20000 ", *a") <> "]")) >>= (`shouldSatisfy` isLeft)
        -- More than one request may spend, though the worker reads it.
        derived (replacing "description" (BS.intercalate " " (replicate 1200000 "a word"))) >>= (`shouldSatisfy` isLeft)
        derived (replacing "specification_version" (BS.replicate 3000000 57)) >>= (`shouldSatisfy` isLeft)
    it "refuses metadata that Ruby reads as another name or requirement" $ do
        plain <- readFileBS (toString gems <> "/ecluse-fixture-root-1.0.0.gem") >>= member defaultLimits . one >>= expectRight
        yaml <- inflateBounded (GzipMembers 1) "too long" (maxMetadataBytes defaultLimits) free plain >>= expectRight
        let derived rows = derivedCompactSpec defaultLimits free (toStrict (GZip.compress (toLazy (BS.intercalate "\n" rows))))
            at key row = concatMap (\held -> if key `BS.isPrefixOf` held then row held else [held]) (BS.split 10 yaml)
            older stated = at "  requirement:" (\held -> ["  version_requirement: " <> stated, held])
        derived (older "") >>= (`shouldSatisfy` isRight)
        derived (older "'= 6'") `shouldReturn` Left (ParseError "unsupported Gem::Dependency YAML field")
        for_
            [ at "name:" (const ["name: ! '010'"])
            , at "  version: " (const ["  version: ! '1.10'"])
            , at "  name: " (const ["  name: ! '010'"])
            ]
            $ \rows -> derived rows `shouldReturn` Left (ParseError "YAML scalar does not load as a native string")
    it "derives a runtime dependency from one that states no type, as a gem from before 1.2 does" $ do
        plain <- readFileBS (toString gems <> "/ecluse-fixture-root-1.0.0.gem") >>= member defaultLimits . one >>= expectRight
        yaml <- inflateBounded (GzipMembers 1) "too long" (maxMetadataBytes defaultLimits) free plain >>= expectRight
        let untyped = filter (not . BS.isPrefixOf "  type:") (BS.split 10 yaml)
        compact <- derivedCompactSpec defaultLimits free (toStrict (GZip.compress (toLazy (BS.intercalate "\n" untyped)))) >>= expectRight
        specification <- compactSpecification <$> (decodeCompactSpec defaultLimits free compact >>= expectRight)
        map (renderPackageName . gdName) (specificationDependencies specification) `shouldBe` ["ecluse-fixture-leaf", "ecluse-fixture-dev"]
    it "derives no RubyGems requirement from metadata that states none, as a gem from before 1.0 does" $ do
        plain <- readFileBS (toString gems <> "/ecluse-fixture-root-1.0.0.gem") >>= member defaultLimits . one >>= expectRight
        yaml <- inflateBounded (GzipMembers 1) "too long" (maxMetadataBytes defaultLimits) free plain >>= expectRight
        let (kept, stated) = break ("required_rubygems_version:" `BS.isPrefixOf`) (BS.split 10 yaml)
            rest = dropWhile (\row -> any (`BS.isPrefixOf` row) [" ", "-"]) (drop 1 stated)
        stated `shouldSatisfy` (not . null)
        for_ [[], ["required_rubygems_version: "]] $ \field -> do
            compact <- derivedCompactSpec defaultLimits free (toStrict (GZip.compress (toLazy (BS.intercalate "\n" (kept <> field <> rest))))) >>= expectRight
            specification <- compactSpecification <$> (decodeCompactSpec defaultLimits free compact >>= expectRight)
            specificationRequiredRubyGems specification `shouldBe` (">= 0" :| [])
    it "splits a platform name as Gem::Platform does" $
        for_ rubyPlatforms $
            \(name, parts) -> (name, nativePlatformParts name) `shouldBe` (name, parts)
  where
    gems = "test/fixtures/rubygems/gems" :: Text
    stripGem name = toString <$> gemFileStem (toText name)
    deriveFrom name = readFileBS (toString gems <> "/" <> name) >>= member defaultLimits . one >>= expectRight >>= derivedCompactSpec defaultLimits free

free :: Int -> IO ()
free = const (pure ())

member :: Limits -> [ByteString] -> IO (Either ParseError ByteString)
member limits chunks = do
    left <- newIORef chunks
    gemMetadataMember limits free (atomicModifyIORef' left (\case [] -> ([], ""); chunk : rest -> (rest, chunk)))

chunksOf :: Int -> ByteString -> [ByteString]
chunksOf size bytes
    | BS.null bytes = []
    | otherwise = let (chunk, rest) = BS.splitAt size bytes in chunk : chunksOf size rest

-- Both wrappers and the payload, with every reference resolved.
tree :: ByteString -> IO MarshalValue
tree compressed = do
    outer <- inflateBounded ZlibStream "too long" (maxMetadataBytes defaultLimits) free compressed >>= expectRight >>= expectRight . decodeMarshal defaultLimits
    case outer of
        MUserDefined "Gem::Specification" payload -> unmarked <$> expectRight (decodeMarshal defaultLimits payload)
        _ -> fail "the specification has another wrapper"

-- The decoder drops a string's encoding mark where a dump refers back to it, so the comparison drops them all.
unmarked :: MarshalValue -> MarshalValue
unmarked = \case
    MInstance (MString bytes) [("E", MBool True)] -> MString bytes
    MInstance value fields -> MInstance (unmarked value) (second unmarked <$> fields)
    MArray values -> MArray (unmarked <$> values)
    MHash entries -> MHash (bimap unmarked unmarked <$> entries)
    MObject name fields -> MObject name (second unmarked <$> fields)
    MUserMarshal name value -> MUserMarshal name (unmarked value)
    value -> value

-- Written by RubyGems 3.5.22: Gem::Platform.new(name).to_a.
rubyPlatforms :: [(Text, (Maybe Text, Maybe Text, Maybe Text))]
rubyPlatforms =
    [ ("java", (Nothing, Just "java", Nothing))
    , ("jruby", (Nothing, Just "java", Nothing))
    , ("x86_64-linux", (Just "x86_64", Just "linux", Nothing))
    , ("x86_64-linux-gnu", (Just "x86_64", Just "linux", Just "gnu"))
    , ("x86_64-linux-musl", (Just "x86_64", Just "linux", Just "musl"))
    , ("arm-linux-gnueabihf", (Just "arm", Just "linux", Just "gnueabihf"))
    , ("arm64-darwin", (Just "arm64", Just "darwin", Nothing))
    , ("arm64-darwin-23", (Just "arm64", Just "darwin", Just "23"))
    , ("x86_64-darwin20", (Just "x86_64", Just "darwin", Just "20"))
    , ("universal-darwin", (Just "universal", Just "darwin", Nothing))
    , ("x64-mingw32", (Just "x64", Just "mingw32", Nothing))
    , ("x64-mingw-ucrt", (Just "x64", Just "mingw", Just "ucrt"))
    , ("x86-mswin32-60", (Just "x86", Just "mswin32", Just "60"))
    , ("x64-mswin64_140", (Just "x64", Just "mswin64", Just "140"))
    , ("mswin32", (Just "x86", Just "mswin32", Nothing))
    , ("i686-linux", (Just "x86", Just "linux", Nothing))
    , ("x86-freebsd-13", (Just "x86", Just "freebsd", Just "13"))
    , ("sparc-solaris2.8", (Just "sparc", Just "solaris", Just "2.8"))
    , ("powerpc-aix5", (Just "powerpc", Just "aix", Just "5"))
    , ("x86-cygwin", (Just "x86", Just "cygwin", Nothing))
    , ("x86-openbsd3.9", (Just "x86", Just "openbsd", Just "3.9"))
    , ("x86_64-netbsdelf", (Just "x86_64", Just "netbsdelf", Nothing))
    , ("wasm32-wasi", (Just "wasm32", Just "wasi", Nothing))
    , ("java1.6", (Nothing, Just "java", Just "1.6"))
    , ("dalvik19", (Nothing, Just "dalvik", Just "19"))
    , ("dotnet4.0", (Nothing, Just "dotnet", Just "4.0"))
    , ("macruby", (Nothing, Just "macruby", Nothing))
    , ("linux", (Nothing, Just "linux", Nothing))
    ]
