-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | PyPI coordinate compatibility, projection, and allocation growth regressions.
module Ecluse.Core.Registry.PyPI.ProjectSpec (spec) where

import Data.Aeson (Value (Array, Null, String), object, toJSON, (.=))
import Data.Aeson.Types (parseEither, parseJSON)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Time (UTCTime (UTCTime), fromGregorian)
import GHC.Conc (getAllocationCounter)
import Hedgehog (Gen, cover, forAll, (===))
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)
import UnliftIO (evaluate)

import Ecluse.Core.Ecosystem (Ecosystem (PyPI))
import Ecluse.Core.Package (
    Artifact (..),
    Availability (Available, Yanked),
    CodeExecSignal (CodeExecUnknown, NoCodeOnInstall, RunsCodeOnInstall),
    DependencySources (DependencySourcesUnknown),
    Hash,
    HashAlg (SHA256),
    InvalidEntry (invalidKey, invalidKind, invalidValue),
    InvalidEntryKind (InvalidIndexFile),
    PackageDetails (..),
    PackageInfo (..),
    PackageName,
    canonicalise,
    hashAlg,
    hashValue,
    mkHash,
    mkInvalidEntry,
    parseHashAlg,
    renderPackageName,
 )
import Ecluse.Core.Package.Entry (EntryKey (ArrayEntry))
import Ecluse.Core.Registry (ParseError (ParseError))
import Ecluse.Core.Registry.PyPI.Project (
    DistributionKind (Sdist, Wheel),
    FileCoordinate (..),
    FilenameMemo,
    builtFileCoordinate,
    fcVersionKey,
    fileCoordinate,
    filenameMemo,
    isCanonicalName,
    projectFile,
    projectName,
    projectSimpleIndex,
    readCoordinate,
    readLatestCoordinate,
 )
import Ecluse.Core.Registry.PyPI.Wire (IndexFile (..), SimpleIndex (..), YankState (FileOffered, FileWithdrawn))
import Ecluse.Core.Registry.WireSupport (Projection (NameMismatch, Projected), checkNameAgreement)
import Ecluse.Core.Security (defaultLimits)
import Ecluse.Core.Strict (strictElements)
import Ecluse.Core.Version (Version, canonicalPep440, mkVersion, renderVersion, selectLatest)
import Ecluse.Core.Version.Token (withinVersionLength)
import Ecluse.Test.Corpus (CorpusPackage (cpPackage, cpPath), cpName, pypiCorpusPackages)
import Ecluse.Test.Json (encodeStrict, fieldAt)
import Ecluse.Test.Package (azureStorageBlob, requestsName, unscopedPyPI, validSha256)
import Ecluse.Test.Registry.PyPI (separatorHeavySdist, simpleFile, simpleIndex, withFileKeys, yankedForms)
import Ecluse.Test.Registry.PyPI.Metadata (projectPyPIIndex, projectPyPIVersion)
import Ecluse.Test.Registry.PyPI.Project (projectSimpleIndexFromValue, readThrough)
import Ecluse.Test.Support (decodeJsonOrFail, expectRight)
import Ecluse.Test.Version (genPyPI)

-- | Check filename coordinates and release projection through full and selected reads.
spec :: Spec
spec = do
    projectNameSpec
    canonicalNameSpec
    coordinateSpec
    builtCoordinateSpec
    wheelComponentSpec
    memoSpec
    captureSpec
    allocationSpec
    projectionSpec
    versionFoldSpec
    differentialSpec

projectNameSpec :: Spec
projectNameSpec = describe "projectName" $ do
    it "parses a canonical project name" $
        renderPackageName <$> projectName "requests" `shouldBe` Right "requests"

    it "keeps the published spelling while matching on the canonical key" $ do
        parsed <- expectRight (projectName "Zope.Interface")
        renderPackageName parsed `shouldBe` "Zope.Interface"
        parsed `shouldBe` unscopedPyPI "zope-interface"

    it "refuses an empty name" $
        projectName "" `shouldSatisfy` isLeft

    it "refuses a non-ASCII name, which renders two projects as one" $
        projectName "requ\1077sts" `shouldSatisfy` isLeft

    it "refuses a name that is not a safe path component" $
        projectName "../etc" `shouldSatisfy` isLeft

    it "refuses a name that opens or closes on a separator" $ do
        projectName "-requests" `shouldSatisfy` isLeft
        projectName "requests." `shouldSatisfy` isLeft

    it "refuses a name carrying a character outside PEP 508's grammar" $
        projectName "req~uests" `shouldSatisfy` isLeft

    it "refuses a name over PyPI's own cap" $
        projectName (T.replicate 101 "a") `shouldSatisfy` isLeft

canonicalNameSpec :: Spec
canonicalNameSpec = describe "isCanonicalName" $ do
    it "admits a PEP 503 canonical name" $
        isCanonicalName "zope-interface" `shouldBe` True

    it "refuses a spelling the route would have to redirect" $ do
        isCanonicalName "Zope.Interface" `shouldBe` False
        isCanonicalName "typing_extensions" `shouldBe` False

coordinateSpec :: Spec
coordinateSpec = describe "fileCoordinate" $ do
    it "reads a wheel's release" $
        fileCoordinate requestsName "requests-2.34.2-py3-none-any.whl"
            `shouldBe` Just (coordinate "2.34.2" Wheel)

    it "reads a wheel carrying a build tag" $
        fileCoordinate requestsName "requests-2.34.2-1-py3-none-any.whl"
            `shouldBe` Just (coordinate "2.34.2" Wheel)

    it "cross-normalises a wheel's underscored name onto the PEP 503 canonical key" $
        fileCoordinate azureStorageBlob "azure_storage_blob-12.14.0-py3-none-any.whl"
            `shouldBe` Just (coordinate "12.14" Wheel)

    it "reads a source distribution's release" $
        fileCoordinate requestsName "requests-2.34.2.tar.gz"
            `shouldBe` Just (coordinate "2.34.2" Sdist)

    it "takes the longest name part, so a project whose name carries a separator resolves" $
        fileCoordinate azureStorageBlob "azure-storage-blob-12.14.0.tar.gz"
            `shouldBe` Just (coordinate "12.14" Sdist)

    it "reads a source distribution whose version carries a separator" $
        fileCoordinate requestsName "requests-2.34.2-1.tar.gz"
            `shouldBe` Just (coordinate "2.34.2.post1" Sdist)

    it "preserves mixed separators, ignored edge runs, and every supported archive" $
        forM_ [".tar.gz", ".tgz", ".zip", ".tar.bz2", ".tar.xz"] $ \suffix ->
            fileCoordinate azureStorageBlob ("__Azure..Storage_-Blob---12.14.0" <> suffix)
                `shouldBe` Just (coordinate "12.14" Sdist)

    it "rejects missing boundaries and incomplete project names" $
        forM_ ["azure-storage-blob.tar.gz", "azure-storage-.tar.gz", "azure-storage-other-1.tar.gz"] $ \file ->
            fileCoordinate azureStorageBlob file `shouldBe` Nothing

    it "retains the canonicaliser's empty-name behaviour for domain values outside the project grammar" $ do
        let emptyName = unscopedPyPI ""
        fileCoordinate emptyName "___1.tar.gz" `shouldBe` Just (coordinate "1" Sdist)
        fileCoordinate emptyName "1.tar.gz" `shouldBe` Nothing

    it "canonicalises the release, so two spellings of it key alike" $
        fileCoordinate requestsName "requests-2.34.tar.gz" `shouldBe` fileCoordinate requestsName "requests-2.34.0.tar.gz"

    it "refuses a file naming another project, which on the artifact route is path confusion" $
        fileCoordinate requestsName "urllib3-2.0.0.tar.gz" `shouldBe` Nothing

    it "refuses a file whose name only starts like this project's" $
        fileCoordinate requestsName "requests_toolbelt-1.0.0.tar.gz" `shouldBe` Nothing

    it "refuses a version that is not PEP 440, which no resolver could install" $
        fileCoordinate requestsName "requests-nightly.tar.gz" `shouldBe` Nothing

    it "refuses an archive form a Python index does not serve" $
        fileCoordinate requestsName "requests-2.34.2.egg" `shouldBe` Nothing

    it "refuses a wheel with too few tag parts to be one" $
        fileCoordinate requestsName "requests-2.34.2-py3.whl" `shouldBe` Nothing

builtCoordinateSpec :: Spec
builtCoordinateSpec = describe "builtFileCoordinate" $ do
    it "refuses a version not led by a digit, which a build tool never writes" $
        for_ ["requests-v2.34.2.tar.gz", "requests-v2.34.2-py3-none-any.whl", "requests- 2.34.2.tar.gz"] $ \file -> do
            fileCoordinate requestsName file `shouldSatisfy` isJust
            builtFileCoordinate requestsName file `shouldBe` Nothing

    it "refuses a version holding a hyphen, which a store reads as part of the project" $ do
        fileCoordinate requestsName "requests-2.34.2-1.tar.gz" `shouldSatisfy` isJust
        builtFileCoordinate requestsName "requests-2.34.2-1.tar.gz" `shouldBe` Nothing

    it "refuses an sdist PEP 625 does not name: another project spelling or archive format" $
        for_ ["azure-storage-blob-12.14.0.tar.gz", "Azure_Storage_Blob-12.14.0.tar.gz", "azure.storage.blob-12.14.0.tar.gz", "_azure_storage_blob-12.14.0.tar.gz", "azure_storage_blob-12.14.0.zip", "azure_storage_blob-12.14.0.tgz", "azure_storage_blob-12.14.0.tar.bz2", "azure_storage_blob-12.14.0.tar.xz"] $ \file -> do
            fileCoordinate azureStorageBlob file `shouldSatisfy` isJust
            builtFileCoordinate azureStorageBlob file `shouldBe` Nothing

    it "agrees with fileCoordinate on every other file name" $ do
        for_ ["requests-2.34.2-py3-none-any.whl", "requests-2.34.2-1-py3-none-any.whl", "requests-2.34.2.tar.gz", "requests-1!2.0+local.1.tar.gz", "urllib3-2.0.0.tar.gz", "requests-2.34.2.egg"] $ \file ->
            builtFileCoordinate requestsName file `shouldBe` fileCoordinate requestsName file
        for_ ["azure_storage_blob-12.14.0.tar.gz", "Azure.Storage_Blob-12.14.0-py3-none-any.whl"] $ \file ->
            builtFileCoordinate azureStorageBlob file `shouldBe` fileCoordinate azureStorageBlob file

    describe "properties" $
        it "accepts only what fileCoordinate accepts, with the same coordinate" $
            hedgehog $ do
                file <- forAll genFilename
                case builtFileCoordinate azureStorageBlob file of
                    Nothing -> pass
                    built -> built === fileCoordinate azureStorageBlob file

wheelComponentSpec :: Spec
wheelComponentSpec = describe "filename components against base 3384fa96" $ do
    it "preserves five and six components with empty builds and tags" $
        for_ ["requests-1.0---.whl", "requests-1.0----.whl", "requests-1.0--py3-none-any.whl"] $ \file -> do
            baseFileCoordinate requestsName file `shouldBe` Just (coordinate "1" Wheel)
            fileCoordinate requestsName file `shouldBe` baseFileCoordinate requestsName file

    it "keeps a hyphenated version suffix in the build position" $ do
        let file = "requests-1.0-1-py3-none-any.whl"
        baseFileCoordinate requestsName file `shouldBe` Just (coordinate "1" Wheel)
        fileCoordinate requestsName file `shouldBe` baseFileCoordinate requestsName file

    it "preserves component, suffix, Unicode and project spelling boundaries" $
        for_ wheelBoundaryFiles $ \file ->
            for_ wheelBoundaryProjects $ \name ->
                fileCoordinate name file `shouldBe` baseFileCoordinate name file

    it "preserves the raw version bound and hostile filename results" $
        for_ wheelHostileFiles $ \file ->
            fileCoordinate requestsName file `shouldBe` baseFileCoordinate requestsName file

    it "matches both memo readers against the frozen parser" $
        for_ wheelBoundaryProjects $ \name ->
            for_ memoReads $ \(_, readName) ->
                snd (readThrough readName (filenameMemo name) wheelBoundaryFiles)
                    `shouldBe` map (baseFileCoordinate name) wheelBoundaryFiles

    describe "properties" $
        it "preserves filenames from the existing version and filename generators" $
            hedgehog $ do
                file <- forAll genFilename
                fileCoordinate azureStorageBlob file === baseFileCoordinate azureStorageBlob file

wheelBoundaryProjects :: [PackageName]
wheelBoundaryProjects = [requestsName, azureStorageBlob, unscopedPyPI "", unscopedPyPI "r\233quests"]

wheelBoundaryFiles :: [Text]
wheelBoundaryFiles =
    [ T.intercalate "-" (project : version : tags) <> suffix
    | project <- ["requests", "Requests", "__Requests..", "azure_storage_blob", "Azure.Storage.Blob", "azure-storage-blob", "", "r\233quests"]
    , version <- ["1", "1.0", "1.0RC1", "v1.0", "2!1.0", "1.0+Local.7", "1.0-1", "1.0.post1", "1.0dev", "", "nightly", "1..0", "\1633"]
    , tags <- [[], ["py3"], ["py3", "none"], ["py3", "none", "any"], ["1", "py3", "none", "any"], ["1", "2", "py3", "none", "any"], ["", "", ""], ["", "", "", ""], ["", "py3", "none", "any"], ["py3", "", "any"], ["py3", "none", ""], ["\955", "\9731", "any"], ["-", "none", "any"]]
    , suffix <- [".whl", ".WHL", ".whl.zip", ".tar.gz", ".tgz", ".zip", ".tar.bz2", ".tar.xz", ".egg", ""]
    ]

wheelHostileFiles :: [Text]
wheelHostileFiles =
    [ "requests-" <> T.replicate size "1" <> suffix
    | size <- [1023, 1024, 1025]
    , suffix <- ["---.whl", "----.whl", "-py3-none-any.whl", ".tar.gz"]
    ]
        <> [ file
           | size <- [1000, 2000, 4000, 8000]
           , file <-
                [ "requests-1" <> T.replicate size "-" <> ".whl"
                , "requests-1-py3-none-" <> T.replicate size "\9731" <> ".whl"
                , T.replicate size "_" <> "requests-1---.whl"
                , separatorHeavySdist "requests" size "wheel-components"
                ]
           ]

memoSpec :: Spec
memoSpec = describe "filenameMemo" $
    for_ memoReads $ \(readerName, readName) -> describe readerName $ do
        it "reads each filename as fileCoordinate does, whatever the memo remembered before" $
            hedgehog $ do
                files <- forAll (Gen.list (Range.linear 0 60) genFilename)
                snd (readThrough readName (filenameMemo azureStorageBlob) files) === map (fileCoordinate azureStorageBlob) files

        it "keeps each file's distribution kind when two files share a version text" $ do
            let (wheel, memo) = readName (filenameMemo requestsName) "requests-2.34.2-py3-none-any.whl"
            wheel `shouldBe` Just (coordinate "2.34.2" Wheel)
            fst (readName memo "requests-2.34.2.tar.gz") `shouldBe` Just (coordinate "2.34.2" Sdist)

        describe "properties" $
            modifyMaxSuccess (const 5000) $
                it "holds for each file name the version that parsing its canonical key builds" $
                    hedgehog $ do
                        earlier <- forAll (Gen.list (Range.linear 0 6) genNamedFile)
                        (spelling, file) <- forAll (Gen.frequency ((2, genNamedFile) : [(1, Gen.element earlier) | not (null earlier)]))
                        let (memo, _) = readThrough readName (filenameMemo azureStorageBlob) (map snd earlier)
                            held = fst (readName memo file)
                            key = maybe "" fcVersionKey held
                            mainPart = T.takeWhile (/= '+') key
                        cover 15 "a wheel" (fmap fcKind held == Just Wheel)
                        cover 15 "a source distribution" (fmap fcKind held == Just Sdist)
                        cover 15 "a name with no coordinate" (isNothing held)
                        cover 10 "a canonical key that differs from the name's version text" (isJust held && key /= spelling)
                        cover 8 "a version text the read met earlier" (isJust held && spelling `elem` map fst earlier)
                        cover 3 "an epoch" (T.any (== '!') key)
                        cover 5 "a pre-release" (T.any (`elem` ['a', 'b', 'c']) mainPart)
                        cover 5 "a post-release" (".post" `T.isInfixOf` key)
                        cover 5 "a dev release" (".dev" `T.isInfixOf` key)
                        cover 5 "a local part" (T.any (== '+') key)
                        cover 1 "a canonical key past the length bound" (isJust held && not (withinVersionLength key))
                        cover 1 "a version text past the length bound" (not (withinVersionLength spelling))
                        mismatched [held] === []

captureSpec :: Spec
captureSpec = describe "on the PyPI captures" $
    for_ ((,) <$> memoReads <*> pypiCorpusPackages) $ \((readerName, readName), package) ->
        it (readerName <> " holds for every file name of " <> cpPath package <> " the version that parsing its canonical key builds") $ do
            document <- readFileBS (cpPath package) >>= decodeJsonOrFail
            let names = [name | Just (Array files) <- [fieldAt "files" document], file <- toList files, Just (String name) <- [fieldAt "filename" file]]
                held = snd (readThrough readName (filenameMemo (cpPackage package)) names)
            Just (length names, length (catMaybes held)) `shouldBe` Map.lookup (cpName package) captureNames
            take 5 (mismatched held) `shouldBe` []
            take 5 [name | (name, found) <- zip names held, found /= fileCoordinate (cpPackage package) name] `shouldBe` []

captureNames :: Map Text (Int, Int)
captureNames = Map.fromList [("boto3", (4242, 4242)), ("numpy", (4232, 4198)), ("requests", (244, 243))]

type MemoRead = FilenameMemo -> Text -> (Maybe FileCoordinate, FilenameMemo)

memoReads :: [(String, MemoRead)]
memoReads = [("readCoordinate", readCoordinate), ("readLatestCoordinate", readLatestCoordinate)]

mismatched :: [Maybe FileCoordinate] -> [(Version, Version)]
mismatched held = [(version, rebuilt) | Just found <- held, let version = fcVersion found, let rebuilt = mkVersion PyPI (fcVersionKey found), version /= rebuilt]

coordinate :: Text -> DistributionKind -> FileCoordinate
coordinate = FileCoordinate . mkVersion PyPI

genFilename :: Gen Text
genFilename = snd <$> genNamedFile

-- A version text and a file name around it. Repeated spellings make later files reuse a remembered text.
genNamedFile :: Gen (Text, Text)
genNamedFile = do
    project <- Gen.frequency [(9, Gen.element ["azure-storage-blob", "azure_storage_blob", "Azure.Storage.Blob"]), (1, Gen.element ["azure-storage", "requests", ""])]
    version <-
        Gen.frequency
            [ (2, Gen.element ["1.0", "1.0.0", "1.0RC1", "1.0rc1", "v1.0", "1.0-1", "2!1.0", "1.0+Local.7", "nightly", "", "1..0"])
            , (2, genPyPI)
            , (4, genSpelling)
            , (2, genSpellingAtBound)
            ]
    suffix <- Gen.frequency [(4, pure "-py3-none-any.whl"), (2, pure "-1-py3-none-any.whl"), (3, pure ".tar.gz"), (2, pure ".zip"), (1, pure ".egg")]
    pure (version, project <> "-" <> version <> suffix)

genSpelling :: Gen Text
genSpelling = do
    prefix <- Gen.element ["", "", "", "v", "V"]
    epoch <- sometimes ((<> "!") <$> number)
    release <- T.intercalate "." <$> Gen.list (Range.linear 1 4) number
    pre <- sometimes (labelled ["a", "b", "c", "rc", "alpha", "beta", "pre", "preview", "RC", "Alpha"])
    post <- sometimes (Gen.choice [labelled ["post", "rev", "r", "POST"], ("-" <>) <$> number])
    dev <- sometimes (labelled ["dev", "DEV"])
    localPart <- sometimes (("+" <>) <$> (T.intercalate <$> Gen.element separators <*> Gen.list (Range.linear 1 3) (Gen.element ["ubuntu", "Local", "7", "07", "cp39"])))
    pure (prefix <> epoch <> release <> pre <> post <> dev <> localPart)
  where
    sometimes part = Gen.frequency [(2, pure ""), (1, part)]
    labelled labels = do
        leading <- Gen.element ("" : separators)
        label <- Gen.element labels
        trailing <- Gen.element ("" : separators)
        count <- Gen.frequency [(3, number), (1, pure "")]
        pure (leading <> label <> trailing <> count)
    number = Gen.element ["0", "1", "2", "10", "01", "007"]
    separators = [".", "-", "_"]

-- A version within a few characters of the 1024-character bound. Most suffixes grow in the canonical key.
genSpellingAtBound :: Gen Text
genSpellingAtBound = do
    suffix <- Gen.element ["a", "rc", "c1", ".post", "-1", "dev", "", ".dev0"]
    spare <- Gen.element [-1, 0, 0, 0, 1, 3]
    pure (T.replicate (1024 - T.length suffix - spare) "1" <> suffix)

allocationSpec :: Spec
allocationSpec = describe "filename allocation growth" $
    it "keeps malformed rejection below quadratic growth as separators double" $ do
        allocations <- forM [1000, 2000, 4000, 8000] $ \count -> do
            files <- evaluate (force [separatorHeavySdist "requests" count (show repetition) | repetition <- [1 :: Int .. 5]])
            allocationBefore <- getAllocationCounter
            rejected <- evaluate (length (filter (isNothing . fileCoordinate requestsName) files))
            allocationAfter <- getAllocationCounter
            rejected `shouldBe` length files
            pure (allocationBefore - allocationAfter)
        -- Each window has two reads accurate to about 4 KiB. Weight both windows by the 3x ratio.
        -- The resulting 32 KiB allowance covers counter granularity without admitting quadratic growth.
        forM_ (zip allocations (drop 1 allocations)) $ \(smaller, larger) ->
            larger `shouldSatisfy` (<= 3 * smaller + 32768)

projectionSpec :: Spec
projectionSpec = describe "projectSimpleIndexFromValue" $ do
    it "drops malformed separator-heavy upstream files while retaining normal releases" $
        forM_ [1000, 2000, 4000, 8000] $ \count -> do
            let filename = separatorHeavySdist "requests" count "projection"
            info <- shouldProject requestsName (indexOf [simpleFile filename, sdistFile "2.34.2", wheelFile "2.34.2"])
            artifactNames info "2.34.2" `shouldBe` Just ["requests-2.34.2.tar.gz", "requests-2.34.2-py3-none-any.whl"]
            map invalidKey (infoInvalidEntries info) `shouldBe` [filename]

    it "projects one release per canonical version, carrying every file of it" $ do
        info <- shouldProject requestsName (indexOf [sdistFile "2.34.2", wheelFile "2.34.2", wheelFile "2.34.1"])
        Map.keys (infoVersions info) `shouldBe` ["2.34.1", "2.34.2"]
        artifactNames info "2.34.2" `shouldBe` Just ["requests-2.34.2.tar.gz", "requests-2.34.2-py3-none-any.whl"]

    it "merges two spellings of one release into one entry" $ do
        info <- shouldProject requestsName (indexOf [wheelFile "2.34", wheelFile "2.34.0"])
        Map.keys (infoVersions info) `shouldBe` ["2.34"]

    it "projects sha256 through the shared hash vocabulary" $ do
        info <- shouldProject requestsName (indexOf [wheelFile "2.34.2"])
        map (\h -> (hashAlg h, hashValue h)) (artifactHashes info "2.34.2") `shouldBe` [(SHA256, validSha256)]

    it "drops a digest under an algorithm this build does not know" $ do
        info <- shouldProject requestsName (indexOf [withFileKeys [("hashes", object ["blake2b_256" .= ("ab" :: Text)])] (wheelFile "2.34.2")])
        artifactHashes info "2.34.2" `shouldBe` []

    -- An installer selects a file by its interpreter constraint. Nothing reads the provenance URL.
    it "drops a file whose requires-python is not text, and keeps one whose provenance is not" $ do
        let unshaped key = withFileKeys [(key, toJSON (5 :: Int))] (sdistFile "2.34.2")
            index = indexOf [unshaped "requires-python", withFileKeys [("provenance", toJSON (5 :: Int))] (wheelFile "2.34.2")]
        info <- shouldProject requestsName index
        (streamed, _) <- expectRight (projectPyPIIndex defaultLimits requestsName (encodeStrict index))
        for_ [info, streamed] $ \projected -> do
            artifactNames projected "2.34.2" `shouldBe` Just ["requests-2.34.2-py3-none-any.whl"]
            map invalidKind (infoInvalidEntries projected) `shouldBe` [InvalidIndexFile]

    it "points latest at the highest release, preferring a final over a pre-release" $ do
        info <- shouldProject requestsName (indexOf [wheelFile "2.34.2", wheelFile "3.0.0rc1"])
        fmap renderVersion (Map.lookup "latest" (infoDistTags info)) `shouldBe` Just "2.34.2"

    it "drops a file naming no release of this project and records it" $ do
        info <- shouldProject requestsName (indexOf [wheelFile "2.34.2", simpleFile "urllib3-2.0.0.tar.gz"])
        Map.keys (infoVersions info) `shouldBe` ["2.34.2"]
        map invalidKind (infoInvalidEntries info) `shouldBe` [InvalidIndexFile]
        map invalidKey (infoInvalidEntries info) `shouldBe` ["urllib3-2.0.0.tar.gz"]

    it "reduces a dropped file's location to its authority, which reaches a log line" $ do
        info <- shouldProject requestsName (indexOf [simpleFile "urllib3-2.0.0.tar.gz"])
        map invalidValue (infoInvalidEntries info) `shouldBe` [toJSON ("files.pythonhosted.org:443" :: Text)]

    it "agrees the index's self-reported name with the request through the shared check" $ do
        info <- shouldProject requestsName (simpleIndex "Requests" [wheelFile "2.34.2"])
        renderPackageName (infoName info) `shouldBe` "Requests"
        artifactNames info "2.34.2" `shouldBe` Just ["requests-2.34.2-py3-none-any.whl"]

    it "refuses an index self-reporting another project, carrying the reported name" $
        projectSimpleIndexFromValue requestsName (simpleIndex "urllib3" [])
            `shouldBe` Right (NameMismatch "urllib3")

    it "refuses an index that reports no usable name at all" $
        projectSimpleIndexFromValue requestsName (simpleIndex "" []) `shouldSatisfy` isLeft

versionFoldSpec :: Spec
versionFoldSpec = describe "the version-level folds over a release's files" $ do
    it "runs code on install when any file is a source distribution" $ do
        info <- shouldProject requestsName (indexOf [wheelFile "2.34.2", sdistFile "2.34.2"])
        pkgInstallCode <$> Map.lookup "2.34.2" (infoVersions info) `shouldSatisfy` maybe False runsCode

    it "runs no code on install for a release offering wheels alone" $ do
        info <- shouldProject requestsName (indexOf [wheelFile "2.34.2"])
        pkgInstallCode <$> Map.lookup "2.34.2" (infoVersions info) `shouldBe` Just NoCodeOnInstall

    it "ages a release from its newest file, so a late wheel does not shorten the quarantine" $ do
        info <-
            shouldProject
                requestsName
                ( indexOf
                    [ withFileKeys [("upload-time", toJSON ("2026-01-01T00:00:00Z" :: Text))] (sdistFile "2.34.2")
                    , withFileKeys [("upload-time", toJSON ("2026-06-01T00:00:00Z" :: Text))] (wheelFile "2.34.2")
                    ]
                )
        fmap show (pkgPublishedAt =<< Map.lookup "2.34.2" (infoVersions info))
            `shouldBe` Just ("2026-06-01 00:00:00 UTC" :: Text)

    it "withdraws a release only when every file of it is yanked" $ do
        partly <- shouldProject requestsName (indexOf [yanked (sdistFile "2.34.2"), wheelFile "2.34.2"])
        pkgAvailability <$> Map.lookup "2.34.2" (infoVersions partly) `shouldBe` Just Available
        wholly <- shouldProject requestsName (indexOf [yanked (sdistFile "2.34.2"), yanked (wheelFile "2.34.2")])
        pkgAvailability <$> Map.lookup "2.34.2" (infoVersions wholly) `shouldBe` Just Yanked

    for_ yankedForms $ \(form, member, withdrawn) ->
        it ("reads " <> form <> " on every file, and on either file of two, alike on the full and the selected read") $ do
            let marked = withFileKeys member
                expected = if withdrawn then Yanked else Available
            bothReads (indexOf [marked (sdistFile "2.34.2"), marked (wheelFile "2.34.2")]) `shouldReturn` (Just expected, Just expected)
            bothReads (indexOf [marked (sdistFile "2.34.2"), wheelFile "2.34.2"]) `shouldReturn` (Just Available, Just Available)
            bothReads (indexOf [sdistFile "2.34.2", marked (wheelFile "2.34.2")]) `shouldReturn` (Just Available, Just Available)

differentialSpec :: Spec
differentialSpec = describe "release projection against the base implementation" $ do
    it "preserves every ordered pair of distribution, age and withdrawal facts" $
        forM_ factFiles $ \firstFile ->
            forM_ factFiles $ \lastFile -> do
                let value = indexOf [firstFile, wheelFile "2.34.1", lastFile]
                projectSimpleIndexFromValue requestsName value
                    `shouldBe` referenceSimpleIndexFromValue requestsName value

    it "preserves empty, malformed, duplicate and boundary entries and their order" $
        forM_ boundaryIndexes $ \value ->
            projectSimpleIndexFromValue requestsName value
                `shouldBe` referenceSimpleIndexFromValue requestsName value

    it "matches the reference through full and selected reads with an unknown age in each position" $
        forM_ (replicateM 3 ageFiles) $ \files -> do
            let value = indexOf (wheelFile "2.34.1" : files)
                body = encodeStrict value
            expected <- shouldProject requestsName value
            referenceSimpleIndexFromValue requestsName value `shouldBe` Right (Projected expected)
            (full, _) <- expectRight (projectPyPIIndex defaultLimits requestsName body)
            full `shouldBe` expected
            selected <- expectRight (projectPyPIVersion defaultLimits requestsName (mkVersion PyPI "2.34.2") body)
            selected `shouldBe` Map.lookup "2.34.2" (infoVersions expected)

    it "preserves filename quirks and invalid-entry order through both streaming reads" $ do
        let files =
                [ simpleFile "requests-1.0---.whl"
                , Null
                , simpleFile "requests-1.0-1-py3-none-any.whl"
                , simpleFile "requests-1.0-----py3-none-any.whl"
                , simpleFile "Requests-1.0--py3-none-any.whl"
                , simpleFile "requests-2.0-\955-\9731-any.whl"
                , simpleFile "__Requests---2.0.tar.gz"
                , simpleFile "requests-2.0-py3-none-any.WHL"
                , simpleFile "requests-2.0-py3-none-any.whl.zip"
                ]
            value = indexOf files
            body = encodeStrict value
        expected <- shouldProject requestsName value
        referenceSimpleIndexFromValue requestsName value `shouldBe` Right (Projected expected)
        (full, _) <- expectRight (projectPyPIIndex defaultLimits requestsName body)
        full `shouldBe` expected
        for_ (Map.elems (infoVersions expected)) $ \details -> do
            selected <- expectRight (projectPyPIVersion defaultLimits requestsName (pkgVersion details) body)
            selected `shouldBe` Just details

    describe "properties" $
        modifyMaxSuccess (const 1000) $
            it "groups runs of a release's files as the base projection does, split runs and stray files included" $
                hedgehog $ do
                    files <- forAll genReleaseRuns
                    invalid <- forAll (Gen.subsequence [decodeDrop "files.0", decodeDrop "files.3"])
                    let keys = [fcVersionKey found | (_, Just found) <- files]
                        released = [file | (file, Just _) <- files]
                    cover 30 "a release with adjacent files" (or (zipWith (==) keys (drop 1 keys)))
                    cover 20 "a release split across runs" (length (NE.group keys) > length (ordNub keys))
                    cover 20 "a stray file between release files" (any (isNothing . snd) files)
                    cover 20 "a release file with no upload time" (any (isNothing . ifUploadTime) released)
                    cover 20 "a withdrawn release file" (any ((== FileWithdrawn) . ifYanked) released)
                    projectSimpleIndex requestsName invalid (reverse [projectFile file found | (file, found) <- files])
                        === referenceSimpleIndex requestsName invalid files

    for_ pypiCorpusPackages $ \package ->
        it ("preserves the full projection and selected releases of " <> toString (cpName package)) $ do
            body <- readFileBS (cpPath package)
            value <- decodeJsonOrFail body
            expected <- shouldProject (cpPackage package) value
            referenceSimpleIndexFromValue (cpPackage package) value `shouldBe` Right (Projected expected)
            (full, _) <- expectRight (projectPyPIIndex defaultLimits (cpPackage package) body)
            full `shouldBe` expected
            for_ (Map.lookupMax (infoVersions expected)) $ \(_, details) -> do
                selected <- expectRight (projectPyPIVersion defaultLimits (cpPackage package) (pkgVersion details) body)
                selected `shouldBe` Just details

factFiles :: [Value]
factFiles =
    [ withFileKeys (age <> withdrawal) file
    | file <- [sdistFile "2.34.2", wheelFile "2.34.2.0"]
    , age <- [[], [("upload-time", Null)], [("upload-time", String "2026-06-01T00:00:00Z")]]
    , (_, withdrawal, _) <- yankedForms
    ]

ageFiles :: [Value]
ageFiles =
    [ yanked (withFileKeys [("upload-time", String "2026-01-01T00:00:00Z")] (sdistFile "2.34.2"))
    , withFileKeys [("upload-time", Null)] (wheelFile "2.34.2")
    , yanked (withFileKeys [("upload-time", String "2026-06-01T00:00:00Z")] (wheelFile "2.34.2.0"))
    ]

boundaryIndexes :: [Value]
boundaryIndexes =
    [ indexOf []
    , simpleIndex "urllib3" [wheelFile "2.34.2"]
    , simpleIndex "" []
    , withFileKeys [("files", String "not an array")] (indexOf [])
    , withFileKeys [("meta", object ["api-version" .= ("2.0" :: Text)])] (indexOf [])
    , withFileKeys [("versions", toJSON [String "2.34.2", Null, object []])] (indexOf [Null, simpleFile "urllib3-2.tar.gz", wheelFile "2.34.2"])
    ]
        <> [ indexOf files
           | file <- boundaryFiles
           , files <- [[file], [file, wheelFile "2.34.1", sdistFile "2.34.2"], [wheelFile "2.34.2", wheelFile "2.34.1", file], [Null, file, object []]]
           ]
  where
    boundaryFiles =
        [ Null
        , object []
        , simpleFile "urllib3-2.0.tar.gz"
        , simpleFile "requests-nightly.tar.gz"
        , simpleFile (separatorHeavySdist "requests" 1000 "projection")
        , sdistFile "2.34.2.0"
        , wheelFile "3.0rc1"
        ]
            <> [simpleFile ("requests-" <> T.replicate count "1" <> ".tar.gz") | count <- [1023, 1024, 1025]]
            <> [ withFileKeys [field] (wheelFile "2.34.2")
               | field <-
                    [ ("url", toJSON (5 :: Int))
                    , ("url", String "https://files.pythonhosted.org/duplicate?variant=2")
                    , ("hashes", object ["sha256" .= ("bad" :: Text), "unknown" .= validSha256])
                    , ("hashes", object ["sha256" .= (5 :: Int)])
                    , ("requires-python", toJSON (5 :: Int))
                    , ("provenance", toJSON (5 :: Int))
                    , ("upload-time", String "not a timestamp")
                    , ("upload-time", toJSON (5 :: Int))
                    , ("size", Null)
                    , ("size", toJSON (-1 :: Int))
                    , ("size", toJSON (0 :: Int))
                    , ("size", toJSON (maxBound :: Int))
                    , ("size", toJSON (toInteger (maxBound :: Int) + 1))
                    ]
               ]

-- Frozen coordinate parser from 3384fa96dd2bf732fdbf051e02edf58df125e0bb, including sdist fallback.
baseFileCoordinate :: PackageName -> Text -> Maybe FileCoordinate
baseFileCoordinate name file = do
    (version, kind) <- baseFilenameParts (baseFileProject name) file
    (`FileCoordinate` kind) <$> canonicalPep440 version

data BaseFileProject = BaseFileProject
    { baseFpCanonical :: Text
    , baseFpChunks :: [Text]
    }

baseFileProject :: PackageName -> BaseFileProject
baseFileProject name = BaseFileProject canonical (T.splitOn "-" canonical)
  where
    canonical = baseCanonicalName name

baseFilenameParts :: BaseFileProject -> Text -> Maybe (Text, DistributionKind)
baseFilenameParts project file = baseWheelParts project file <|> baseSdistParts project file

baseWheelParts :: BaseFileProject -> Text -> Maybe (Text, DistributionKind)
baseWheelParts project file = do
    stem <- T.stripSuffix ".whl" file
    parts <- nonEmpty (T.splitOn "-" stem)
    guard (length parts == 5 || length parts == 6)
    guard (canonicalise PyPI (NE.head parts) == baseFpCanonical project)
    version <- toList parts !!? 1
    pure (version, Wheel)

baseSdistParts :: BaseFileProject -> Text -> Maybe (Text, DistributionKind)
baseSdistParts project file = do
    stem <- asum (map (`T.stripSuffix` file) baseSdistSuffixes)
    version <- baseAfterProjectName project stem
    pure (version, Sdist)

baseSdistSuffixes :: [Text]
baseSdistSuffixes = [".tar.gz", ".tgz", ".zip", ".tar.bz2", ".tar.xz"]

baseAfterProjectName :: BaseFileProject -> Text -> Maybe Text
baseAfterProjectName project stem
    | T.null (baseFpCanonical project) = do
        (separator, _) <- T.uncons stem
        guard (baseIsNameSeparator separator)
        pure (T.dropWhile baseIsNameSeparator stem)
    | otherwise = baseMatchProjectChunks (baseFpChunks project) (T.dropWhile baseIsNameSeparator stem)

baseMatchProjectChunks :: [Text] -> Text -> Maybe Text
baseMatchProjectChunks [] rest = Just rest
baseMatchProjectChunks (expected : remaining) rest = do
    let (chunk, separated) = T.break baseIsNameSeparator rest
    guard (canonicalise PyPI chunk == expected)
    guard (not (T.null separated))
    baseMatchProjectChunks remaining (T.dropWhile baseIsNameSeparator separated)

baseIsNameSeparator :: Char -> Bool
baseIsNameSeparator c = c == '-' || c == '_' || c == '.'

baseCanonicalName :: PackageName -> Text
baseCanonicalName = canonicalise PyPI . renderPackageName

referenceSimpleIndexFromValue :: PackageName -> Value -> Either ParseError (Projection PackageInfo)
referenceSimpleIndexFromValue requested value = do
    index <- first (ParseError . toText) (parseEither parseJSON value)
    reported <- projectName (siName index)
    let files = [(file, baseFileCoordinate reported (ifFilename file)) | file <- siFiles index]
    pure (checkNameAgreement requested reported (referenceSimpleIndex reported (siInvalidEntries index) files))

-- The base projection at 1a53a01, independent of the production release accumulator.
referenceSimpleIndex :: PackageName -> [InvalidEntry] -> [(IndexFile, Maybe FileCoordinate)] -> PackageInfo
referenceSimpleIndex name invalid files =
    PackageInfo
        { infoName = name
        , infoVersions = versions
        , infoDistTags = maybe Map.empty (Map.singleton "latest") (selectLatest Nothing (map pkgVersion (Map.elems versions)))
        , infoInvalidEntries = strictElements (invalid <> drops)
        }
  where
    versions = Map.map (referenceDetails name) grouped
    (grouped, drops) = foldr place (Map.empty, []) files
    place (file, found) (byVersion, dropAcc) = case found of
        Just coordinateFound ->
            (Map.insertWith (<>) (fcVersionKey coordinateFound) ((file, coordinateFound) :| []) byVersion, dropAcc)
        Nothing ->
            ( byVersion
            , mkInvalidEntry InvalidIndexFile (ifFilename file) (toJSON (ifUrl file)) "file name names no PEP 440 release of this project" : dropAcc
            )

referenceDetails :: PackageName -> NonEmpty (IndexFile, FileCoordinate) -> PackageDetails
referenceDetails name entries =
    PackageDetails
        { pkgName = name
        , pkgVersion = fcVersion (snd (NE.head entries))
        , pkgPublishedAt = (\(instant :| rest) -> foldl' max instant rest) <$!> traverse ifUploadTime files
        , pkgInstallCode =
            if any ((== Sdist) . fcKind . snd) entries
                then RunsCodeOnInstall "offers a source distribution, which runs its own build"
                else NoCodeOnInstall
        , pkgDependencySources = DependencySourcesUnknown
        , pkgAvailability = if all ((== FileWithdrawn) . ifYanked) files then Yanked else Available
        , pkgArtifacts = strictElements (fmap referenceArtifact files)
        }
  where
    files = fmap fst entries

-- Runs of one release's files over a few keys, two spellings of one among them, with stray files inside runs.
genReleaseRuns :: Gen [(IndexFile, Maybe FileCoordinate)]
genReleaseRuns = zipWith runFile [0 ..] . concat <$> Gen.list (Range.constant 0 8) genRun
  where
    genRun = do
        spelling <- Gen.element ["1.0", "1.0.0", "1.1", "2.0rc1", "2.0"]
        Gen.list (Range.linear 1 4) $
            (,,)
                <$> Gen.frequency [(6, Just . (spelling,) <$> Gen.element [Sdist, Wheel]), (1, pure Nothing)]
                <*> Gen.frequency [(3, Just <$> Gen.element [UTCTime (fromGregorian 2026 1 1) 0, UTCTime (fromGregorian 2026 6 1) 0]), (1, pure Nothing)]
                <*> Gen.element [FileOffered, FileWithdrawn]

runFile :: Int -> (Maybe (Text, DistributionKind), Maybe UTCTime, YankState) -> (IndexFile, Maybe FileCoordinate)
runFile position (release, uploaded, withdrawal) =
    ( IndexFile
        { ifEntryKey = ArrayEntry position
        , ifFilename = filename
        , ifUrl = "https://files.pythonhosted.org/packages/" <> filename
        , ifHashes = Map.singleton "sha256" validSha256
        , ifRequiresPython = Nothing
        , ifSize = Nothing
        , ifUploadTime = uploaded
        , ifYanked = withdrawal
        , ifCoreMetadata = Nothing
        }
    , release >>= \(spelling, kind) -> (`FileCoordinate` kind) <$> canonicalPep440 spelling
    )
  where
    filename = maybe ("urllib3-" <> show position <> ".tar.gz") releaseName release
    releaseName = \case
        (spelling, Sdist) -> "requests-" <> spelling <> ".tar.gz"
        (spelling, Wheel) -> "requests-" <> spelling <> "-py3-none-any.whl"

decodeDrop :: Text -> InvalidEntry
decodeDrop key = mkInvalidEntry InvalidIndexFile key Null "not a file object"

referenceArtifact :: IndexFile -> Artifact
referenceArtifact file =
    Artifact
        { artEntryKey = ifEntryKey file
        , artFilename = ifFilename file
        , artUrl = ifUrl file
        , artHashes = strictElements (mapMaybe referenceHash (Map.toAscList (ifHashes file)))
        , artCoreMetadata = ifCoreMetadata file
        , artSize = ifSize file
        }

referenceHash :: (Text, Text) -> Maybe Hash
referenceHash (algorithm, digest) = do
    algo <- rightToMaybe (parseHashAlg algorithm)
    rightToMaybe (mkHash algo digest)

bothReads :: Value -> IO (Maybe Availability, Maybe Availability)
bothReads index = do
    (full, _) <- expectRight (projectPyPIIndex defaultLimits requestsName body)
    selected <- expectRight (projectPyPIVersion defaultLimits requestsName (mkVersion PyPI "2.34.2") body)
    pure (pkgAvailability <$> Map.lookup "2.34.2" (infoVersions full), pkgAvailability <$> selected)
  where
    body = encodeStrict index

shouldProject :: PackageName -> Value -> IO PackageInfo
shouldProject name value = case projectSimpleIndexFromValue name value of
    Left err -> fail (show err)
    Right (NameMismatch reported) -> fail (toString ("index self-reported " <> reported))
    Right (Projected info) -> pure info

runsCode :: CodeExecSignal -> Bool
runsCode = \case
    RunsCodeOnInstall _ -> True
    NoCodeOnInstall -> False
    CodeExecUnknown -> False

artifactsOf :: PackageInfo -> Text -> [Artifact]
artifactsOf info version = maybe [] (toList . pkgArtifacts) (Map.lookup version (infoVersions info))

artifactNames :: PackageInfo -> Text -> Maybe [Text]
artifactNames info version = map artFilename . toList . pkgArtifacts <$> Map.lookup version (infoVersions info)

artifactHashes :: PackageInfo -> Text -> [Hash]
artifactHashes info version = concatMap artHashes (take 1 (artifactsOf info version))

indexOf :: [Value] -> Value
indexOf = simpleIndex "requests"

wheelFile :: Text -> Value
wheelFile version = simpleFile ("requests-" <> version <> "-py3-none-any.whl")

sdistFile :: Text -> Value
sdistFile version = simpleFile ("requests-" <> version <> ".tar.gz")

yanked :: Value -> Value
yanked = withFileKeys [("yanked", toJSON ("withdrawn" :: Text))]
