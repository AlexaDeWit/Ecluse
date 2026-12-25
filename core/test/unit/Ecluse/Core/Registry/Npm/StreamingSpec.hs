-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Required npm metadata survives selective extraction while unknown fields never enter the result.
module Ecluse.Core.Registry.Npm.StreamingSpec (spec) where

import Data.Aeson (Value (..), eitherDecodeStrict, encode, object, toJSON, (.=))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Test.Hspec

import Ecluse.Core.Ecosystem (Ecosystem (Npm))
import Ecluse.Core.Package (Artifact (artHashes), PackageDetails (pkgArtifacts), PackageInfo (infoVersions), PackageName, hashValue)
import Ecluse.Core.Package.Merge (Provenance (GatedSource), mergePackuments)
import Ecluse.Core.Registry (ParseError (ParseError))
import Ecluse.Core.Registry.Adapter.Types (RegistryAdapter (adapterMetadata))
import Ecluse.Core.Registry.CachedDocument (npmCached)
import Ecluse.Core.Registry.JsonStream (StreamResult (..), nestingLimit)
import Ecluse.Core.Registry.Metadata (VersionDoc (vdRaw), VersionRead (vrVersion))
import Ecluse.Core.Registry.Npm.Adapter (npmAdapter)
import Ecluse.Core.Registry.Npm.Filter (assembleMergedPackument)
import Ecluse.Core.Registry.Npm.Metadata (selectNpmVersionDoc)
import Ecluse.Core.Registry.Npm.Publish (npmPublishDocument)
import Ecluse.Core.Registry.Npm.Streaming
import Ecluse.Core.Registry.Npm.StreamingProjection (emptyTreeRead, finishTree, treeStep)
import Ecluse.Core.Registry.Npm.VersionListReader (npmVersionListWalk)
import Ecluse.Core.Registry.Publish (PublishPlan (..))
import Ecluse.Core.Registry.VersionList (collectVersionList, emptyVersionList, finishVersionList)
import Ecluse.Core.Registry.WireSupport (Projection (Projected))
import Ecluse.Core.Security (BodyLimit (MetadataBodyLimit), Limits (maxMetadataBytes, maxNestingDepth), defaultLimits)
import Ecluse.Core.Snapshot (Snapshot (Snapshot))
import Ecluse.Core.Version (Version, mkVersion, renderVersion)
import Ecluse.Test.Corpus (corpusPackages, cpPackage, cpPath, npmCaptureUpstream)
import Ecluse.Test.Corpus.Outputs (CorpusRead (..), captureOutputs, recordedOutputs, rendered, selectedFacts)
import Ecluse.Test.Json (fieldAt, withKeys)
import Ecluse.Test.Package (unscopedNpm, validSha1, validSha512Sri)
import Ecluse.Test.Registry.JsonStream (byteChunks, parseJsonChunks, sameTexts, sharesKey, sharesString, sliceChunks, walkJsonChunks)
import Ecluse.Test.Registry.Metadata.Rendering (renderingOf)
import Ecluse.Test.Registry.Npm.Metadata (npmRead, projectNpmManifest, projectNpmVersion)
import Ecluse.Test.Registry.Npm.Project (parsePackageInfoFromValue, parseVersionBytes)
import Ecluse.Test.Registry.Npm.Streaming (NpmRead (..), npmFields)
import Ecluse.Test.Registry.Publish (checkedNpmUpload)
import Ecluse.Test.Security.Limits (checkNestingDepth)
import Ecluse.Test.Snapshot (digestOf)
import Ecluse.Test.Support (expectRight)

-- | Verify the supported representation and policy projection against independent expectations.
spec :: Spec
spec = describe "npmFields" $ do
    retainedDepthSpec

    forM_ corpusPackages $ \package ->
        it ("preserves the policy projection of the complete capture " <> cpPath package) $ do
            bytes <- readFileBS (cpPath package)
            original <- expectRight (eitherDecodeStrict bytes)
            expected <- expectRight (parsePackageInfoFromValue (cpPackage package) original)
            let limits = defaultLimits{maxMetadataBytes = BS.length bytes}
            (actual, _) <- expectRight (projectNpmManifest limits (cpPackage package) bytes)
            Projected actual `shouldBe` expected

    forM_ corpusPackages $ \package ->
        it ("reproduces the recorded outputs of the complete capture " <> cpPath package) $ do
            bytes <- readFileBS (cpPath package)
            actual <- captureOutputs corpusRead package bytes >>= expectRight
            recorded <- recordedOutputs package
            actual `shouldBe` recorded

    it "preserves installation maps and skips unknown top-level, release and publisher fields" $ do
        (_, compact) <- expectRight (projectNpmManifest defaultLimits name body)
        fieldAt "unknown" compact `shouldBe` Nothing
        let selected = fieldAt "versions" compact >>= fieldAt "1.0.0"
        fmap (fieldAt "dependencies") selected `shouldBe` Just (Just (object ["dep" .= ("^2" :: Text)]))
        fmap (fieldAt "typesVersions") selected `shouldBe` Just (Just typesVersions)
        fmap (fieldAt "unknown") selected `shouldBe` Just Nothing
        (selected >>= fieldAt "_npmUser" >>= fieldAt "unknown") `shouldBe` Nothing
        (selected >>= fieldAt "author") `shouldBe` Just (String "See https://registry.npmjs.org/thing")

    it "shares field names, dependency names and strings across releases, and nothing between reads" $ do
        let bytes = toStrict (encode (object ["name" .= ("thing" :: Text), "versions" .= object ["1.0.0" .= release, "2.0.0" .= release]]))
            versions compact = case fieldAt "versions" compact of
                Just (Object listed) -> listed
                _ -> mempty
            releases = KeyMap.elems . versions
        (_, compact) <- expectRight (projectNpmManifest defaultLimits name bytes)
        -- A distinct limit keeps the compiler from sharing one read between both results.
        (_, again) <- expectRight (projectNpmManifest defaultLimits{maxMetadataBytes = BS.length bytes} name bytes)
        sharesKey "dist" (releases compact) `shouldReturn` True
        sharesKey "tarball" (mapMaybe (fieldAt "dist") (releases compact)) `shouldReturn` True
        sharesKey "dep" (mapMaybe (fieldAt "dependencies") (releases compact)) `shouldReturn` True
        sharesString "publisher" (mapMaybe (fieldAt "_npmUser" >=> fieldAt "name") (releases compact)) `shouldReturn` True
        sharesString "^2" (mapMaybe (fieldAt "dependencies" >=> fieldAt "dep") (releases compact <> releases again)) `shouldReturn` False
        sharesString "https://registry.npmjs.org/thing/-/thing-1.0.0.tgz" (mapMaybe (fieldAt "dist" >=> fieldAt "tarball") (releases compact)) `shouldReturn` False
        let versionKeys = [String (Key.toText key) | key <- KeyMap.keys (versions compact), key == "1.0.0"]
        sharesString "1.0.0" (versionKeys <> mapMaybe (fieldAt "version") (releases compact)) `shouldReturn` True

    it "mirrors the same supported fields and source author pointer" $ do
        let dist = object ["tarball" .= ("https://registry.npmjs.org/thing/-/thing-1.0.0.tgz" :: Text), "shasum" .= validSha1]
            source = object ["name" .= ("thing" :: Text), "versions" .= object ["1.0.0" .= withKeys [("dist", dist)] release]]
        selected <- expectRight (projectNpmVersion defaultLimits name (mkVersion Npm "1.0.0") (toStrict (encode source)))
        doc <- maybe (fail "missing selected version") pure (vrVersion selected)
        mirroredBytes <- mirrorSelected (mkVersion Npm "1.0.0") doc
        mirrored <- expectRight (eitherDecodeStrict mirroredBytes)
        let releaseDoc = fieldAt "versions" mirrored >>= fieldAt "1.0.0"
        (releaseDoc >>= fieldAt "author") `shouldBe` Just (String "See https://registry.npmjs.org/thing")
        (releaseDoc >>= fieldAt "_hasShrinkwrap") `shouldBe` Just (Bool True)
        (releaseDoc >>= fieldAt "dependencies") `shouldBe` Just (object ["dep" .= ("^2" :: Text)])
        (releaseDoc >>= fieldAt "unknown") `shouldBe` Nothing

    it "preserves the independent installation contract in full, selected, served and mirrored documents" $ do
        let source = object ["name" .= ("thing" :: Text), "versions" .= object ["1.0.0" .= contractSource]]
            bytes = toStrict (encode source)
            version = mkVersion Npm "1.0.0"
            digest = digestOf bytes
        (info, compact) <- expectRight (projectNpmManifest defaultLimits name bytes)
        (fieldAt "versions" compact >>= fieldAt "1.0.0") `shouldBe` Just contractExpected
        selected <- expectRight (projectNpmVersion defaultLimits name version bytes)
        selectedRaw <- maybe (fail "missing selected metadata") pure (vrVersion selected >>= vdRaw)
        snd npmCached selectedRaw `shouldBe` Just contractExpected
        plan <- maybe (fail "missing merge plan") pure (mergePackuments [(GatedSource, Snapshot digest info)])
        let served = assembleMergedPackument "https://proxy.example/npm" (Map.singleton 0 (Snapshot digest compact)) plan compact
            servedDist = withKeys [("tarball", String "https://proxy.example/npm/thing/-/thing-1.0.0.tgz")] contractDist
        (fieldAt "versions" served >>= fieldAt "1.0.0") `shouldBe` Just (withKeys [("dist", servedDist)] contractExpected)
        doc <- maybe (fail "missing selected version") pure (vrVersion selected)
        mirroredBytes <- mirrorSelected version doc
        mirrored <- expectRight (eitherDecodeStrict mirroredBytes)
        let mirroredDist = object ["tarball" .= ("thing-1.0.0.tgz" :: Text), "integrity" .= validSha512Sri, "shasum" .= validSha1, "fileCount" .= (2 :: Int), "unpackedSize" .= (123 :: Int)]
            mirroredExpected = case withKeys [("dist", mirroredDist)] contractExpected of
                Object fields -> Object (KeyMap.delete "_npmUser" fields)
                other -> other
        (fieldAt "versions" mirrored >>= fieldAt "1.0.0") `shouldBe` Just mirroredExpected

    forM_ [String "cli.js", object ["thing" .= ("cli.js" :: Text)]] $ \bin ->
        it ("preserves both npm bin forms: " <> show bin) $ do
            let bytes = toStrict (encode (object ["name" .= ("thing" :: Text), "versions" .= object ["1.0.0" .= withKeys [("bin", bin)] release]]))
            (_, compact) <- expectRight (projectNpmManifest defaultLimits name bytes)
            (fieldAt "versions" compact >>= fieldAt "1.0.0" >>= fieldAt "bin") `shouldBe` Just bin

    forM_
        [ ("a URL", String "https://example.test/fund", String "https://example.test/fund")
        , ("one entry", object ["type" .= ("github" :: Text), "url" .= ("https://example.test/fund" :: Text), "unknown" .= True], object ["type" .= ("github" :: Text), "url" .= ("https://example.test/fund" :: Text)])
        , ("a list of either", toJSON [String "https://example.test/fund", object ["url" .= ("https://example.test/more" :: Text)]], toJSON [String "https://example.test/fund", object ["url" .= ("https://example.test/more" :: Text)]])
        , ("a wrong shape", Number 5, Number 5)
        ]
        $ \(label, funding, expected) ->
            it ("serves funding written as " <> label) $ do
                let bytes = toStrict (encode (object ["name" .= ("thing" :: Text), "versions" .= object ["1.0.0" .= withKeys [("funding", funding)] release]]))
                (info, compact) <- expectRight (projectNpmManifest defaultLimits name bytes)
                Map.keys (infoVersions info) `shouldBe` ["1.0.0"]
                (fieldAt "versions" compact >>= fieldAt "1.0.0" >>= fieldAt "funding") `shouldBe` Just expected

    it "holds each typed digest as the served document's own text" $ do
        let dist = object ["tarball" .= ("https://registry.npmjs.org/thing/-/thing-1.0.0.tgz" :: Text), "integrity" .= validSha512Sri, "shasum" .= validSha1]
            bytes = toStrict (encode (object ["name" .= ("thing" :: Text), "versions" .= object ["1.0.0" .= withKeys [("dist", dist)] release]]))
        (info, compact) <- expectRight (projectNpmManifest defaultLimits name bytes)
        let servedDist = fieldAt "versions" compact >>= fieldAt "1.0.0" >>= fieldAt "dist"
            served = [text | Just (String text) <- [servedDist >>= fieldAt "integrity", servedDist >>= fieldAt "shasum"]]
            typed = [hashValue h | details <- Map.elems (infoVersions info), art <- toList (pkgArtifacts details), h <- artHashes art]
        map length [typed, served] `shouldBe` [2, 2]
        sameTexts (zip typed served) `shouldReturn` True

    forM_ [(FullRead, versionFields, unshapedFields), (SelectedRead "1.0.0", versionFields, unshapedFields), (VersionListRead, versionListFields, [])] $ \(mode, supported, whole) ->
        it ("retains nested values whole only for supported fields without their own shape in " <> show mode) $ do
            retained <- nestedRelease mode
            sort (map Key.toText (KeyMap.keys retained)) `shouldBe` sort supported
            sort [Key.toText key | (key, value) <- KeyMap.toList retained, value == nestedValue] `shouldBe` sort whole

    it "reduces nested version-list fields to their witnesses" $ do
        retained <- nestedRelease VersionListRead
        Object retained
            `shouldBe` object
                [ "name" .= Number 0
                , "version" .= Number 0
                , "dist" .= object []
                , "scripts" .= Number 0
                , "deprecated" .= Null
                , "hasInstallScript" .= Array mempty
                ]

    it "preserves array workspaces on the selected path" $ do
        let workspaces = toJSON (["packages/*", "tools/*"] :: [Text])
            bytes = toStrict (encode (object ["name" .= ("thing" :: Text), "versions" .= object ["1.0.0" .= withKeys [("workspaces", workspaces)] release]]))
        selected <- expectRight (projectNpmVersion defaultLimits name (mkVersion Npm "1.0.0") bytes)
        (vrVersion selected >>= vdRaw >>= snd npmCached >>= fieldAt "workspaces") `shouldBe` Just workspaces

    -- The publisher and licence are skipped by the version list, so its release event carries neither.
    it "preserves escaped map keys and person strings in each npm read mode" $ do
        let key = "1.0.0-é" :: Text
            person = "person\n\"😀" :: Text
            doc = object ["versions" .= object [Key.fromText key .= object ["license" .= person, "_npmUser" .= person]], "time" .= object [Key.fromText key .= person], "dist-tags" .= object ["clé" .= key]]
            bytes = toStrict (encode doc)
            releaseEvent mode = VersionField key (Just (object (if mode == VersionListRead then [] else ["license" .= person, "_npmUser" .= person])))
        forM_ [FullRead, SelectedRead key, VersionListRead] $ \mode ->
            forM_ [1, 7, 32768] $ \size -> do
                let chunks = sliceChunks size bytes
                result <- expectRight (parseJsonChunks (MetadataBodyLimit (BS.length bytes)) (npmFields 12 mode) (\events event -> Right (event : events)) [] chunks)
                events <- expectRight (streamValue result)
                events `shouldContain` [releaseEvent mode]
                when (mode == FullRead) $ do
                    events `shouldContain` [TagField "clé" (String key)]
                    events `shouldContain` [TimeField key (String person)]
                when (mode == SelectedRead key) $ events `shouldContain` [TimeField key (String person)]
                streamBytes result `shouldBe` BS.length bytes

    it "joins timestamps and tags when they precede versions across one-byte chunks" $ do
        streamed <-
            expectRight
                ( parseJsonChunks
                    (MetadataBodyLimit (BS.length body))
                    (npmFields (maxNestingDepth defaultLimits) FullRead)
                    (\acc field -> Right (treeStep name acc field))
                    emptyTreeRead
                    (byteChunks body)
                )
        projected <- expectRight (streamValue streamed)
        (info, _) <- expectRight (finishTree name "See source" projected)
        Map.keys (infoVersions info) `shouldBe` ["1.0.0"]

    it "retains no sibling release objects on selected reads" $ do
        streamed <-
            expectRight
                ( parseJsonChunks
                    (MetadataBodyLimit (BS.length body))
                    (npmFields (maxNestingDepth defaultLimits) (SelectedRead "absent"))
                    (\acc field -> Right (treeStep name acc field))
                    emptyTreeRead
                    [body]
                )
        projected <- expectRight (streamValue streamed)
        (_, compact) <- expectRight (finishTree name "See source" projected)
        fieldAt "versions" compact `shouldBe` Just (Object mempty)

    forM_
        [ (Null, Null)
        , (object [], object [])
        , (object ["install" .= ("run" :: Text)], object [])
        , (object ["a" .= Null, "z" .= ("run" :: Text)], Number 0)
        , (Array mempty, Number 0)
        , (String "run", Number 0)
        ]
        $ \(scripts, expected) ->
            it ("preserves the inventory script witness for " <> show scripts) $ do
                let raw = toStrict (encode (object ["versions" .= object ["1.0.0" .= withKeys [("scripts", scripts)] release]]))
                streamed <- expectRight (parseJsonChunks (MetadataBodyLimit (BS.length raw)) (npmFields 64 VersionListRead) (\acc event -> Right (event : acc)) [] [raw])
                events <- expectRight (streamValue streamed)
                [fieldAt "scripts" value | VersionField "1.0.0" (Just value) <- events] `shouldBe` [Just expected]

    forM_ [Array mempty, object ["install" .= ([] :: [Value])]] $ \scripts ->
        it ("drops invalid script containers in full, selected and inventory reads: " <> show scripts) $ do
            let malformed = case release of
                    Object fields -> Object (KeyMap.insert "scripts" scripts fields)
                    other -> other
                raw = toStrict (encode (object ["name" .= ("thing" :: Text), "versions" .= object ["1.0.0" .= malformed]]))
            (info, _) <- expectRight (projectNpmManifest defaultLimits name raw)
            infoVersions info `shouldSatisfy` Map.null
            selected <- expectRight (projectNpmVersion defaultLimits name (mkVersion Npm "1.0.0") raw)
            vrVersion selected `shouldBe` Nothing
            parseVersionBytes raw `shouldBe` Right []

    it "excludes entries with unusable discriminators from version lists" $ do
        let versions =
                object
                    [ "1.0.0" .= release
                    , "2.0.0" .= object ["name" .= ("thing" :: Text)]
                    , "3.0.0" .= invalidScripts
                    ]
            raw = toStrict (encode (object ["versions" .= versions]))
        fmap (map renderVersion) (parseVersionBytes raw) `shouldBe` Right ["1.0.0"]

name :: PackageName
name = unscopedNpm "thing"

body :: ByteString
body =
    toStrict
        ( encode
            ( object
                [ "time" .= object ["1.0.0" .= ("2020-01-01T00:00:00Z" :: Text)]
                , "dist-tags" .= object ["latest" .= ("1.0.0" :: Text)]
                , "versions" .= object ["1.0.0" .= release]
                , "name" .= ("thing" :: Text)
                , "unknown" .= T.replicate 65536 "x"
                ]
            )
        )

release :: Value
release =
    object
        [ "name" .= ("thing" :: Text)
        , "version" .= ("1.0.0" :: Text)
        , "dist" .= object ["tarball" .= ("https://registry.npmjs.org/thing/-/thing-1.0.0.tgz" :: Text)]
        , "dependencies" .= object ["dep" .= ("^2" :: Text)]
        , "_hasShrinkwrap" .= Bool True
        , "acceptDependencies" .= object ["dep" .= ("^3" :: Text)]
        , "typesVersions" .= typesVersions
        , "_npmUser" .= object ["name" .= ("publisher" :: Text), "unknown" .= T.replicate 65536 "x"]
        , "unknown" .= T.replicate 65536 "x"
        ]

typesVersions :: Value
typesVersions = object [">=4" .= object ["*" .= (["ts4/*"] :: [Text])]]

-- Supported release fields that the policy keeps whole, whatever their nesting.
unshapedFields :: [Text]
unshapedFields = ["bundleDependencies", "bundledDependencies", "os", "cpu", "libc", "man", "exports", "imports", "typesVersions", "files", "config", "sideEffects"]

invalidScripts :: Value
invalidScripts = case release of
    Object fields -> Object (KeyMap.insert "scripts" (object ["install" .= (3 :: Int)]) fields)
    other -> other

contractExpected :: Value
contractExpected = object [(Key.fromText key, expected) | (key, _, expected) <- contractFields]

contractSource :: Value
contractSource =
    withKeys
        [("unknown", object ["nested" .= ("omit" :: Text)]), ("author", object ["name" .= ("original author" :: Text)])]
        (object [(Key.fromText key, source) | (key, source, _) <- contractFields])

contractFields :: [(Text, Value, Value)]
contractFields =
    [(key, value, value) | (key, value) <- plainFields]
        <> [(key, withKeys [("unknown", String "omit")] value, value) | (key, value) <- shapedFields]
        <> [
               ( "dist"
               , withKeys
                    [ ("unknown", String "omit")
                    , ("signatures", toJSON [withKeys [("unknown", String "omit")] signature])
                    , ("attestations", withKeys [("unknown", String "omit"), ("provenance", withKeys [("unknown", String "omit")] provenance)] attestations)
                    ]
                    contractDist
               , contractDist
               )
           ,
               ( "dependenciesMeta"
               , object
                    [ "dep" .= object ["optional" .= True, "built" .= False, "unplugged" .= True, "unknown" .= ("omit" :: Text)]
                    , "@scope/dep" .= object ["optional" .= False]
                    , "dep@1.2.3" .= object ["optional" .= True]
                    ]
               , object
                    [ "dep" .= object ["optional" .= True]
                    , "@scope/dep" .= object ["optional" .= False]
                    , "dep@1.2.3" .= object ["optional" .= True]
                    ]
               )
           , ("peerDependenciesMeta", object ["peer" .= withKeys [("unknown", String "omit")] optionalPeer], object ["peer" .= optionalPeer])
           ,
               ( "devEngines"
               , withKeys
                    [ ("unknown", String "omit")
                    , ("runtime", toJSON [withKeys [("unknown", String "omit")] engine])
                    , ("packageManager", withKeys [("unknown", String "omit")] packageManager)
                    ]
                    devEngines
               , devEngines
               )
           ]
  where
    plainFields :: [(Text, Value)]
    plainFields =
        [ ("name", String "thing")
        , ("version", String "1.0.0")
        , ("author", String "See https://registry.npmjs.org/thing")
        , ("dependencies", object ["dep" .= ("^2" :: Text)])
        , ("acceptDependencies", object ["dep" .= ("^3" :: Text)])
        , ("devDependencies", object ["test-tool" .= ("^1" :: Text)])
        , ("optionalDependencies", object ["optional" .= ("^1" :: Text)])
        , ("peerDependencies", object ["peer" .= ("^4" :: Text)])
        , ("bundleDependencies", toJSON (["dep"] :: [Text]))
        , ("bundledDependencies", Bool False)
        , ("_hasShrinkwrap", Bool True)
        , ("hasInstallScript", Bool True)
        , ("scripts", object ["install" .= ("node install.js" :: Text)])
        , ("deprecated", String "use a later release")
        , ("engines", object ["node" .= (">=20" :: Text)])
        , ("engineStrict", Bool True)
        , ("os", toJSON (["linux", "darwin"] :: [Text]))
        , ("cpu", toJSON (["x64", "arm64"] :: [Text]))
        , ("libc", toJSON (["glibc"] :: [Text]))
        , ("bin", object ["thing" .= ("cli.js" :: Text)])
        , ("man", toJSON (["thing.1"] :: [Text]))
        , ("main", String "index.cjs")
        , ("module", String "index.mjs")
        , ("browser", object ["./node.js" .= False, "./index.js" .= ("./browser.js" :: Text)])
        , ("exports", object ["." .= object ["import" .= ("./index.mjs" :: Text), "require" .= ("./index.cjs" :: Text)]])
        , ("imports", object ["#internal" .= ("./internal.js" :: Text)])
        , ("type", String "module")
        , ("types", String "index.d.ts")
        , ("typings", String "legacy.d.ts")
        , ("typesVersions", typesVersions)
        , ("files", toJSON (["lib", "cli.js"] :: [Text]))
        , ("gypfile", Bool True)
        , ("preferGlobal", Bool False)
        , ("config", object ["port" .= (8080 :: Int)])
        , ("packageManager", String "npm@11.0.0")
        , ("sideEffects", toJSON (["*.css"] :: [Text]))
        ]
    shapedFields :: [(Text, Value)]
    shapedFields =
        [ ("_npmUser", object ["name" .= ("publisher" :: Text), "email" .= ("publisher@example.test" :: Text), "url" .= ("https://example.test/publisher" :: Text)])
        , ("license", object ["type" .= ("MIT" :: Text), "url" .= ("https://example.test/license" :: Text)])
        , ("funding", toJSON [String "https://example.test/fund", object ["type" .= ("opencollective" :: Text), "url" .= ("https://opencollective.example.test/thing" :: Text)]])
        , ("directories", object [Key.fromText key .= key | key <- ["lib", "bin", "man", "doc", "example", "test"]])
        ,
            ( "publishConfig"
            , object
                [ "registry" .= ("https://registry.example.test" :: Text)
                , "tag" .= ("next" :: Text)
                , "access" .= ("public" :: Text)
                , "provenance" .= True
                , "ignore-scripts" .= True
                , "directory" .= ("dist" :: Text)
                , "linkDirectory" .= False
                , "executableFiles" .= (["cli.js"] :: [Text])
                , "main" .= ("index.cjs" :: Text)
                , "module" .= ("index.mjs" :: Text)
                , "types" .= ("index.d.ts" :: Text)
                , "typings" .= ("legacy.d.ts" :: Text)
                , "exports" .= object ["." .= ("./index.js" :: Text)]
                , "imports" .= object ["#internal" .= ("./internal.js" :: Text)]
                , "bin" .= object ["thing" .= ("cli.js" :: Text)]
                , "browser" .= object ["./node.js" .= False]
                ]
            )
        , ("workspaces", object ["packages" .= (["packages/*"] :: [Text]), "nohoist" .= (["**/dep"] :: [Text])])
        ]
    optionalPeer :: Value
    optionalPeer = object ["optional" .= True]
    engine :: Value
    engine = object ["name" .= ("node" :: Text), "version" .= (">=20" :: Text), "onFail" .= ("error" :: Text)]
    packageManager :: Value
    packageManager = object ["name" .= ("npm" :: Text), "version" .= (">=11" :: Text), "onFail" .= ("warn" :: Text)]
    devEngines :: Value
    devEngines = object ["runtime" .= [engine], "packageManager" .= packageManager, "cpu" .= object ["name" .= ("x64" :: Text)], "os" .= [object ["name" .= ("linux" :: Text)]], "libc" .= object ["name" .= ("glibc" :: Text)]]

contractDist :: Value
contractDist = object ["tarball" .= ("https://registry.npmjs.org/thing/-/thing-1.0.0.tgz" :: Text), "shasum" .= validSha1, "integrity" .= validSha512Sri, "fileCount" .= (2 :: Int), "unpackedSize" .= (123 :: Int), "signatures" .= [signature], "attestations" .= attestations]

signature :: Value
signature = object ["keyid" .= ("SHA256:key" :: Text), "sig" .= ("signature" :: Text)]

attestations :: Value
attestations = object ["url" .= ("https://registry.npmjs.org/-/npm/v1/attestations/thing@1.0.0" :: Text), "provenance" .= provenance]

provenance :: Value
provenance = object ["predicateType" .= ("https://slsa.dev/provenance/v1" :: Text)]

retainedDepthSpec :: Spec
retainedDepthSpec = describe "retained field depth" $ do
    forM_ [FullRead, SelectedRead "1.0.0"] $ \mode ->
        forM_ releaseDepthCases $ \(label, levels, fields) ->
            depthBoundary mode label levels (object ["versions" .= object ["1.0.0" .= fields]])
    forM_ [FullRead, SelectedRead "1.0.0", VersionListRead] $ \mode -> do
        depthBoundary mode "root empty object" 1 (object [])
        depthBoundary mode "empty versions" 2 (object ["versions" .= object []])
        depthBoundary mode "empty release" 3 (object ["versions" .= object ["1.0.0" .= object []]])
        forM_ inventoryDepthCases $ \(label, levels, fields) ->
            depthBoundary mode label levels (object ["versions" .= object ["1.0.0" .= fields]])
    forM_ [FullRead, SelectedRead "1.0.0"] $ \mode ->
        forM_ [("time", "1.0.0"), ("dist-tags", "latest")] $ \(slot, entry) -> do
            depthBoundary mode (Key.toText slot <> " empty object") 2 (object [slot .= object []])
            depthBoundary mode (Key.toText slot <> " leaf") 3 (object [slot .= object [entry .= ("value" :: Text)]])
    it "lists usable versions while skipping installation metadata beyond the inventory depth" $ do
        let limits = defaultLimits{maxNestingDepth = 5}
            dependencyMeta = object ["dep" .= object ["optional" .= True]]
            source = object ["name" .= ("thing" :: Text), "versions" .= object ["1.0.0" .= withKeys [("dependenciesMeta", dependencyMeta)] release]]
            bytes = toStrict (encode source)
        result <- expectRight (walkJsonChunks (MetadataBodyLimit (BS.length bytes)) (npmVersionListWalk limits (collectVersionList limits) emptyVersionList) [bytes])
        (streamValue result >>= finishVersionList) `shouldBe` Right [mkVersion Npm "1.0.0"]
    forM_ [FullRead, SelectedRead "1.0.0", VersionListRead] $ \mode ->
        it ("skips unknown nested values beyond the retained depth: " <> show mode) $ do
            let source = object ["unknown" .= object ["nested" .= [object ["deeper" .= ([True] :: [Bool])]]]]
            result <- extractFields 1 mode source
            streamValue result `shouldBe` Right ()

depthBoundary :: NpmRead -> Text -> Int -> Value -> Spec
depthBoundary mode label levels source = do
    it (toString label <> " fits its exact depth in " <> show mode) $ do
        checkNestingDepth defaultLimits{maxNestingDepth = levels} source `shouldBe` Right source
        result <- extractFields levels mode source
        streamValue result `shouldBe` Right ()
    it (toString label <> " refuses one fewer level in " <> show mode) $ do
        result <- extractFields (levels - 1) mode source
        streamValue result `shouldBe` Left (ParseError nestingLimit)

-- The one release object retained when every supported field, and one unknown field, holds 'nestedValue'.
nestedRelease :: NpmRead -> IO (KeyMap.KeyMap Value)
nestedRelease mode = do
    let bytes = toStrict (encode (object ["versions" .= object ["1.0.0" .= object [(Key.fromText key, nestedValue) | key <- "unknown" : versionFields]]]))
    result <- expectRight (parseJsonChunks (MetadataBodyLimit (BS.length bytes)) (npmFields 12 mode) (\events event -> Right (event : events)) [] [bytes])
    events <- expectRight (streamValue result)
    case [fields | VersionField "1.0.0" (Just (Object fields)) <- events] of
        [fields] -> pure fields
        other -> fail ("expected one release object, got " <> show other)

nestedValue :: Value
nestedValue = object ["nested" .= object ["deeper" .= True]]

-- npm's recorded reads: the selected read, the mirror's pick from the full read, and the version list.
corpusRead :: CorpusRead
corpusRead =
    CorpusRead
        { crUpstream = npmCaptureUpstream
        , crRead = npmRead
        , crMetadata = renderingOf (adapterMetadata npmAdapter)
        , crVersionReads = \selected document version ->
            [("selected", rendered (selectedFacts <$> selected)), ("mirror", rendered (selectNpmVersionDoc version document))]
        , crDocumentReads = \_ raw -> [("versions", rendered (parseVersionBytes raw))]
        }

extractFields :: Int -> NpmRead -> Value -> IO (StreamResult ())
extractFields levels mode source = do
    let bytes = toStrict (encode source)
        chunks = byteChunks bytes
        bound = MetadataBodyLimit (BS.length bytes)
    reference <- expectRight (parseJsonChunks bound (npmFields levels mode) (\_ _ -> Right ()) () chunks)
    case mode of
        VersionListRead -> do
            walked <- expectRight (walkJsonChunks bound (npmVersionListWalk defaultLimits{maxNestingDepth = levels} (\_ _ -> Right ()) ()) chunks)
            streamValue walked `shouldBe` streamValue reference
            pure walked
        _ -> pure reference

inventoryDepthCases :: [(Text, Int, Value)]
inventoryDepthCases =
    [ ("release name", 4, object ["name" .= ("thing" :: Text)])
    , ("empty dist", 4, object ["dist" .= object []])
    , ("dist tarball leaf", 5, object ["dist" .= object ["tarball" .= ("https://registry.npmjs.org/thing/-/thing-1.0.0.tgz" :: Text)]])
    , ("empty scripts", 4, object ["scripts" .= object []])
    , ("script leaf", 5, object ["scripts" .= object ["install" .= ("node install.js" :: Text)]])
    ]

releaseDepthCases :: [(Text, Int, Value)]
releaseDepthCases =
    [ ("empty publisher", 4, object ["_npmUser" .= object []])
    , ("publisher leaf", 5, object ["_npmUser" .= object ["name" .= ("publisher" :: Text)]])
    , ("empty licence", 4, object ["license" .= object []])
    , ("licence leaf", 5, object ["license" .= object ["type" .= ("MIT" :: Text)]])
    , ("empty funding", 4, object ["funding" .= object []])
    , ("funding leaf", 5, object ["funding" .= object ["url" .= ("https://example.test/fund" :: Text)]])
    , ("funding list entry", 5, object ["funding" .= [object []]])
    , ("funding list leaf", 6, object ["funding" .= [object ["url" .= ("https://example.test/fund" :: Text)]]])
    , ("empty signatures", 5, object ["dist" .= object ["signatures" .= ([] :: [Value])]])
    , ("empty signature", 6, object ["dist" .= object ["signatures" .= [object []]]])
    , ("signature leaf", 7, object ["dist" .= object ["signatures" .= [object ["keyid" .= ("key" :: Text)]]]])
    , ("empty attestations", 5, object ["dist" .= object ["attestations" .= object []]])
    , ("attestation leaf", 6, object ["dist" .= object ["attestations" .= object ["url" .= ("https://example.test" :: Text)]]])
    , ("empty provenance", 6, object ["dist" .= object ["attestations" .= object ["provenance" .= object []]]])
    , ("provenance leaf", 7, object ["dist" .= object ["attestations" .= object ["provenance" .= provenance]]])
    , ("empty dependencies", 4, object ["dependencies" .= object []])
    , ("dependency leaf", 5, object ["dependencies" .= object ["dep" .= ("^1" :: Text)]])
    , ("empty directories", 4, object ["directories" .= object []])
    , ("directory leaf", 5, object ["directories" .= object ["lib" .= ("lib" :: Text)]])
    , ("empty devEngines", 4, object ["devEngines" .= object []])
    , ("empty runtime array", 5, object ["devEngines" .= object ["runtime" .= ([] :: [Value])]])
    , ("empty runtime object", 5, object ["devEngines" .= object ["runtime" .= object []]])
    , ("empty runtime entry", 6, object ["devEngines" .= object ["runtime" .= [object []]]])
    , ("runtime object leaf", 6, object ["devEngines" .= object ["runtime" .= object ["name" .= ("node" :: Text)]]])
    , ("runtime array leaf", 7, object ["devEngines" .= object ["runtime" .= [object ["name" .= ("node" :: Text)]]]])
    , ("empty publishConfig", 4, object ["publishConfig" .= object []])
    , ("publishConfig leaf", 5, object ["publishConfig" .= object ["registry" .= ("https://example.test" :: Text)]])
    , ("empty workspace array", 4, object ["workspaces" .= ([] :: [Value])])
    , ("workspace array leaf", 5, object ["workspaces" .= (["packages/*"] :: [Text])])
    , ("empty workspace object", 4, object ["workspaces" .= object []])
    , ("empty workspace packages", 5, object ["workspaces" .= object ["packages" .= ([] :: [Text])]])
    , ("workspace packages leaf", 6, object ["workspaces" .= object ["packages" .= (["packages/*"] :: [Text])]])
    ]
        <> [ (Key.toText field <> " empty map", 4, object [field .= object []])
           | field <- ["dependenciesMeta", "peerDependenciesMeta"]
           ]
        <> [ (Key.toText field <> " empty entry", 5, object [field .= object ["dep" .= object []]])
           | field <- ["dependenciesMeta", "peerDependenciesMeta"]
           ]
        <> [ (Key.toText field <> " optional leaf", 6, object [field .= object ["dep" .= object ["optional" .= True]]])
           | field <- ["dependenciesMeta", "peerDependenciesMeta"]
           ]

mirrorSelected :: Version -> VersionDoc -> IO ByteString
mirrorSelected version doc = do
    upload <- expectRight (checkedNpmUpload doc "")
    pure (npmPublishDocument (PublishPlan version) upload)
