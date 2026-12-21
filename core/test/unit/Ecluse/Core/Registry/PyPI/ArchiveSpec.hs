-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT
{-# LANGUAGE ImportQualifiedPost #-}
{-# LANGUAGE PackageImports #-}

-- | Native archive fixtures exercise complete traversal and bounded metadata extraction.
module Ecluse.Core.Registry.PyPI.ArchiveSpec (spec) where

import Codec.Archive.Tar qualified as Tar
import Codec.Archive.Tar.Entry qualified as Tar
import Codec.Compression.BZip qualified as BZip
import Codec.Compression.GZip qualified as GZip
import Control.Concurrent.MVar qualified as MVar
import Data.ByteString qualified as BS
import Data.ByteString.Lazy qualified as BSL
import Hedgehog (evalIO)
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog, modifyMaxShrinks)
import UnliftIO.Async (AsyncCancelled (..), cancel, race_, wait, waitCatch, withAsync)
import UnliftIO.Exception (throwIO)
import "lzma" Codec.Compression.Lzma qualified as Lzma

import Ecluse.Core.Ecosystem (Ecosystem (PyPI))
import Ecluse.Core.Package (mkPackageName)
import Ecluse.Core.Registry (ParseError (..))
import Ecluse.Core.Registry.PyPI.Archive (archiveMetadata)
import Ecluse.Core.Security.Limits (Limits (..), defaultLimits)
import Ecluse.Core.Version (mkVersion)
import Ecluse.Test.Mutation (damageShrinks, survivesDamage)
import Ecluse.Test.Registry.Archive (paxRecord, tarBytes)
import Ecluse.Test.Registry.PyPI.Archive (metadata, zip64Bytes, zipBytes, zipBzipBytes, zipLzmaBytes, zipTruncatedBytes)
import Ecluse.Test.Support (expectRight)

spec :: Spec
spec = do
    extractionSpec
    damagedSpec

extractionSpec :: Spec
extractionSpec = describe "archiveMetadata" $ do
    for_ [(".tar.gz", GZip.compress), (".tgz", GZip.compress), (".tar.bz2", BZip.compress), (".tar.xz", Lzma.compress)] $ \(suffix, compress) -> do
        it ("extracts exact PKG-INFO from " <> toString suffix) $ do
            tar <- tarBytes [("example-1/PKG-INFO", metadata), ("example-1/package.py", "print('never execute')")]
            extract defaultLimits ("example-1" <> suffix) (BSL.toStrict (compress tar)) `shouldReturn` Right metadata
        it ("opens a fresh decoder for linked PKG-INFO in " <> toString suffix) $ do
            aliasPath <- expectRight (Tar.toTarPath False "example-1/PKG-INFO")
            targetPath <- expectRight (Tar.toTarPath False "example-1/metadata.txt")
            target <- maybe (fail "invalid fixture link target") pure (Tar.toLinkTarget "metadata.txt")
            let archive = Tar.write [Tar.simpleEntry aliasPath (Tar.SymbolicLink target), Tar.fileEntry targetPath (BSL.fromStrict metadata)]
            extract defaultLimits ("example-1" <> suffix) (BSL.toStrict (compress archive)) `shouldReturn` Right metadata
        it ("rejects truncated " <> toString suffix) $ do
            tar <- tarBytes [("example-1/PKG-INFO", metadata)]
            let compressed = BSL.toStrict (compress tar)
            extract defaultLimits ("example-1" <> suffix) (BS.take (BS.length compressed - 5) compressed) >>= (`shouldSatisfy` isLeft)
        it ("rejects an inflated-byte bomb in " <> toString suffix) $ do
            tar <- tarBytes [("example-1/PKG-INFO", metadata), ("example-1/padding", BS.replicate 65536 65)]
            extract defaultLimits{maxMirrorArtifactBytes = 8192} ("example-1" <> suffix) (BSL.toStrict (compress tar)) >>= (`shouldSatisfy` isLeft)
    for_ [("example-1-py3-none-any.whl", "example-1.dist-info/METADATA"), ("example-1.zip", "example-1/PKG-INFO")] $ \(filename, path) ->
        it ("reads metadata from " <> toString filename) $ do
            bytes <- zipBytes [(path, metadata), ("example/data", "unchanged")]
            extract defaultLimits filename bytes `shouldReturn` Right metadata
    for_ [("BZIP2", zipBzipBytes), ("LZMA", zipLzmaBytes)] $ \(method, bytes) -> do
        it ("reads Python zipfile " <> method <> " members") $
            extract defaultLimits "example-1-py3-none-any.whl" bytes `shouldReturn` Right metadata
        it ("checks " <> method <> " compressed data") $ do
            let corrupt = BS.take 60 bytes <> BS.singleton 255 <> BS.drop 61 bytes
            extract defaultLimits "example-1-py3-none-any.whl" corrupt >>= (`shouldSatisfy` isLeft)
    for_ zipTruncatedBytes $ \(method, bytes) ->
        it ("refuses a truncated " <> method <> " payload inside complete ZIP framing") $
            extract defaultLimits "example-1-py3-none-any.whl" bytes >>= (`shouldSatisfy` isLeft)
    it "refuses malformed and excessive ZIP LZMA properties" $ do
        for_ [(60, 4), (62, 255), (66, 127)] $ \(offset, value) -> do
            let bytes = BS.take offset zipLzmaBytes <> BS.singleton value <> BS.drop (offset + 1) zipLzmaBytes
            extract defaultLimits "example-1-py3-none-any.whl" bytes >>= (`shouldSatisfy` isLeft)
    it "rejects duplicate, unsafe, and conflicting metadata entries"
        $ for_
            [ [("example-1.dist-info/METADATA", metadata), ("example-1.dist-info/METADATA", metadata)]
            , [("../example-1.dist-info/METADATA", metadata)]
            , [("other-1.dist-info/METADATA", metadata)]
            , [("example-1.dist-info/METADATA", metadata), ("example-1.0.dist-info/METADATA", metadata)]
            ]
        $ \entries -> do
            bytes <- zipBytes entries
            extract defaultLimits "example-1-py3-none-any.whl" bytes >>= (`shouldSatisfy` isLeft)
    it "rejects missing metadata and an exceeded metadata budget" $ do
        bytes <- zipBytes [("example-1.dist-info/METADATA", metadata), ("example/data", "x")]
        extract defaultLimits{maxMetadataBytes = 20} "example-1-py3-none-any.whl" bytes >>= (`shouldSatisfy` isLeft)
        absent <- zipBytes [("example/data", "x")]
        extract defaultLimits "example-1-py3-none-any.whl" absent >>= (`shouldSatisfy` isLeft)
    it "checks the whole ZIP directory and compressed trailer" $ do
        bytes <- zipBytes [("example-1.dist-info/METADATA", metadata)]
        extract defaultLimits "example-1-py3-none-any.whl" (BS.take (BS.length bytes - 10) bytes) >>= (`shouldSatisfy` isLeft)
        extract defaultLimits "example-1-py3-none-any.whl" (bytes <> "junk") >>= (`shouldSatisfy` isLeft)
    it "refuses a tar without its trailer even when metadata is complete" $ do
        tar <- tarBytes [("example-1/PKG-INFO", metadata)]
        extract defaultLimits "example-1.tar.gz" (BSL.toStrict (GZip.compress (BSL.take 1024 tar))) >>= (`shouldSatisfy` isLeft)
    it "refuses nonzero tar trailing bytes and bounded zero padding bombs" $ do
        tar <- tarBytes [("example-1/PKG-INFO", metadata)]
        extract defaultLimits "example-1.tar.gz" (BSL.toStrict (GZip.compress (tar <> "junk"))) >>= (`shouldSatisfy` isLeft)
        extract defaultLimits{maxMirrorArtifactBytes = 8192} "example-1.tar.gz" (BSL.toStrict (GZip.compress (tar <> BSL.replicate 65536 0))) >>= (`shouldSatisfy` isLeft)
    it "reads a bounded pax path override and refuses an escaping override" $ do
        for_ [("example-1/PKG-INFO", True), ("../PKG-INFO", False)] $ \(path, accepted) -> do
            headerPath <- expectRight (Tar.toTarPath False "PaxHeaders/metadata")
            filePath <- expectRight (Tar.toTarPath False "placeholder")
            let record = paxRecord ("path=" <> path <> "\n")
                archive = Tar.write [Tar.simpleEntry headerPath (Tar.OtherEntryType 'x' record (BSL.length record)), Tar.fileEntry filePath (BSL.fromStrict metadata)]
            result <- extract defaultLimits "example-1.tar.gz" (BSL.toStrict (GZip.compress archive))
            if accepted then result `shouldBe` Right metadata else result `shouldSatisfy` isLeft
    it "rejects dangling tar links and a corrupted header checksum" $ do
        path <- expectRight (Tar.toTarPath False "example-1/PKG-INFO")
        link <- maybe (fail "invalid fixture link target") pure (Tar.toLinkTarget "other")
        let linked = Tar.write [Tar.simpleEntry path (Tar.SymbolicLink link)]
        extract defaultLimits "example-1.tar.gz" (BSL.toStrict (GZip.compress linked)) >>= (`shouldSatisfy` isLeft)
        tar <- tarBytes [("example-1/PKG-INFO", metadata)]
        extract defaultLimits "example-1.tar.gz" (BSL.toStrict (GZip.compress ("X" <> BSL.drop 1 tar))) >>= (`shouldSatisfy` isLeft)
    it "refuses an XZ dictionary above its memory ceiling before inflation" $ do
        extract defaultLimits "example-1.tar.xz" ordinaryDictionaryArchive `shouldReturn` Right metadata
        extract defaultLimits "example-1.tar.xz" oversizedDictionaryArchive >>= (`shouldSatisfy` isLeft)
    it "accepts bounded ZIP64 local and global records" $ do
        bytes <- zip64Bytes [("example-1.dist-info/METADATA", metadata)]
        extract defaultLimits "example-1-py3-none-any.whl" bytes `shouldReturn` Right metadata
    it "rejects trailing compressed junk after a valid gzip member" $ do
        tar <- tarBytes [("example-1/PKG-INFO", metadata)]
        let compressed = BSL.toStrict (GZip.compress tar)
        extract defaultLimits "example-1.tar.gz" compressed `shouldReturn` Right metadata
        extract defaultLimits "example-1.tar.gz" (compressed <> "junk") >>= (`shouldSatisfy` isLeft)
    it "rejects a central offset redirected into another member's payload" $ do
        extract defaultLimits "example-1-py3-none-any.whl" embeddedHeaderControl `shouldReturn` Right metadata
        extract defaultLimits "example-1-py3-none-any.whl" redirectedHeaderArchive >>= (`shouldSatisfy` isLeft)
    it "checks local declarations against the central directory before reading metadata" $ do
        extract defaultLimits "example-1-py3-none-any.whl" embeddedHeaderControl `shouldReturn` Right metadata
        for_
            [ (4, "\x40\x00", "unsupported ZIP encryption flags or version")
            , (6, "\x01\x00", "ZIP entry compression flags disagree")
            , (8, "\x08\x00", "ZIP entry compression flags disagree")
            , (30, "X", "ZIP directory names another local entry")
            , (14, BS.replicate 4 0, "ZIP entry CRC declarations disagree")
            , (22, "\x3e\x00\x00\x00", "ZIP entry size declarations disagree")
            ]
            $ \(offset, replacement, reason) ->
                extract defaultLimits "example-1-py3-none-any.whl" (replaceArchiveBytes offset replacement embeddedHeaderControl)
                    `shouldReturn` Left (ParseError reason)
    it "checks payload CRC after agreeing local and central declarations" $ do
        BS.take 8 (BS.drop 58 embeddedHeaderControl) `shouldBe` "Metadata"
        extract defaultLimits "example-1-py3-none-any.whl" (replaceArchiveBytes 58 "X" embeddedHeaderControl)
            `shouldReturn` Left (ParseError "ZIP entry integrity check failed")
    it "refuses ZIP links and multi-disk members with otherwise intact framing" $ do
        let (prefix, directory) = BS.breakSubstring "PK\x01\x02" embeddedHeaderControl
            offset = BS.length prefix
        BS.take 4 directory `shouldBe` "PK\x01\x02"
        extract defaultLimits "example-1-py3-none-any.whl" (replaceArchiveBytes (offset + 40) "\x00\xa0" embeddedHeaderControl)
            `shouldReturn` Left (ParseError "ZIP contains a link or special file")
        extract defaultLimits "example-1-py3-none-any.whl" (replaceArchiveBytes (offset + 34) "\x01\x00" embeddedHeaderControl)
            `shouldReturn` Left (ParseError "multi-disk ZIP member is unsupported")
    it "refuses a ZIP64 data descriptor whose CRC disagrees with its directory" $ do
        bytes <- zip64Bytes [("example-1.dist-info/METADATA", metadata)]
        let (prefix, directory) = BS.breakSubstring "PK\x01\x02" bytes
            descriptor = BS.length prefix - 24
        BS.take 4 directory `shouldBe` "PK\x01\x02"
        BS.take 4 (BS.drop descriptor bytes) `shouldBe` "PK\x07\x08"
        extract defaultLimits "example-1-py3-none-any.whl" bytes `shouldReturn` Right metadata
        extract defaultLimits "example-1-py3-none-any.whl" (replaceArchiveBytes (descriptor + 4) (BS.replicate 4 0) bytes)
            `shouldReturn` Left (ParseError "ZIP descriptor disagrees with central directory")
    it "checks integrity for unrelated members after metadata extraction" $ do
        BS.take 6 (BS.drop 161 embeddedHeaderControl) `shouldBe` "prefix"
        extract defaultLimits "example-1-py3-none-any.whl" (replaceArchiveBytes 161 "X" embeddedHeaderControl)
            `shouldReturn` Left (ParseError "ZIP entry integrity check failed")
    it "charges a tiny ZIP independently of configured metadata ceilings" $ do
        bytes <- zipBytes [("example-1.dist-info/METADATA", metadata)]
        small <- observedCharge defaultLimits{maxMetadataBytes = 1024 * 1024} "example-1-py3-none-any.whl" bytes
        generous <- observedCharge defaultLimits "example-1-py3-none-any.whl" bytes
        small `shouldBe` generous
        generous `shouldSatisfy` (< 1024 * 1024)
    it "charges retained ZIP entries and selected metadata as they grow" $ do
        tiny <- zipBytes [("example-1.dist-info/METADATA", metadata)]
        indexed <- zipBytes (("example-1.dist-info/METADATA", metadata) : [("example/data-" <> show n, "x") | n <- [1 .. 2000 :: Int]])
        large <- zipBytes [("example-1.dist-info/METADATA", metadata <> BS.replicate (128 * 1024) 65)]
        baseCharge <- observedCharge defaultLimits "example-1-py3-none-any.whl" tiny
        observedCharge defaultLimits "example-1-py3-none-any.whl" indexed >>= (`shouldSatisfy` (> baseCharge))
        observedCharge defaultLimits "example-1-py3-none-any.whl" large >>= (`shouldSatisfy` (> baseCharge))
    it "does not charge discarded tar payload bytes as retained workspace" $ do
        small <- tarBytes [("example-1/PKG-INFO", metadata), ("example-1/data", BS.replicate 65536 65)]
        large <- tarBytes [("example-1/PKG-INFO", metadata), ("example-1/data", BS.replicate (2 * 1024 * 1024) 65)]
        a <- observedCharge defaultLimits "example-1.tar.gz" (BSL.toStrict (GZip.compress small))
        b <- observedCharge defaultLimits "example-1.tar.gz" (BSL.toStrict (GZip.compress large))
        b `shouldBe` a
    it "restarts absolute workspace requests for a sequential file" $ do
        bytes <- zipBytes [("example-1.dist-info/METADATA", metadata)]
        requests <- newIORef []
        let charge wanted = modifyIORef' requests (wanted :)
            extractAgain = archiveMetadata defaultLimits charge (mkPackageName PyPI Nothing "example") (mkVersion PyPI "1") "example-1-py3-none-any.whl" bytes
        void (extractAgain >>= expectRight)
        initialCharges <- reverse <$> readIORef requests
        void (extractAgain >>= expectRight)
        both <- reverse <$> readIORef requests
        both `shouldBe` initialCharges <> initialCharges
    it "uses the bzip2 block-size declaration rather than an XZ reservation" $ do
        tar <- tarBytes [("example-1/PKG-INFO", metadata)]
        let compressed level = BSL.toStrict (BZip.compressWith BZip.defaultCompressParams{BZip.compressBlockSize = BZip.BlockSize level} tar)
        small <- observedCharge defaultLimits "example-1.tar.bz2" (compressed 1)
        large <- observedCharge defaultLimits "example-1.tar.bz2" (compressed 9)
        large `shouldSatisfy` (> small)
        large `shouldSatisfy` (< 8 * 1024 * 1024)
    it "does not classify a late admission failure as malformed archive bytes" $ do
        bytes <- zipBytes [("example-1.dist-info/METADATA", metadata <> BS.replicate 65536 65)]
        let stop requested = when (requested > 200000) (throwIO ChargeStopped)
        archiveMetadata defaultLimits stop (mkPackageName PyPI Nothing "example") (mkVersion PyPI "1") "example-1-py3-none-any.whl" bytes `shouldThrow` (== ChargeStopped)
    it "propagates cancellation from a workspace reservation" $ do
        bytes <- zipBytes [("example-1.dist-info/METADATA", metadata <> BS.replicate 65536 65)]
        ready <- MVar.newEmptyMVar
        blocked <- MVar.newEmptyMVar
        let stop requested = when (requested > 200000) (MVar.putMVar ready () >> MVar.takeMVar blocked)
        withAsync (archiveMetadata defaultLimits stop (mkPackageName PyPI Nothing "example") (mkVersion PyPI "1") "example-1-py3-none-any.whl" bytes) $ \worker -> do
            race_ (MVar.takeMVar ready) (wait worker)
            cancel worker
            result <- waitCatch worker
            case result of
                Left fault -> (fromException fault :: Maybe AsyncCancelled) `shouldBe` Just AsyncCancelled
                Right _ -> expectationFailure "archive cancellation did not propagate"
    it "refuses an unsupported suffix and an inconsistent filename" $ do
        extract defaultLimits "example-1.egg" "archive" >>= (`shouldSatisfy` isLeft)
        extract defaultLimits "other-1.tar.gz" "archive" >>= (`shouldSatisfy` isLeft)
  where
    extract limits = archiveMetadata limits (const (pure ())) (mkPackageName PyPI Nothing "example") (mkVersion PyPI "1")

damagedSpec :: Spec
damagedSpec = describe "damaged input" . modifyMaxShrinks (const damageShrinks) $ do
    it "answers every damaged wheel with its metadata or a refusal" $ hedgehog $ do
        ordinary <- evalIO (zipBytes [("example-1.dist-info/METADATA", metadata), ("example/data", "unchanged")])
        survivesDamage (ordinary :| [zipBzipBytes, zipLzmaBytes]) decodeUtf8 (extract "example-1-py3-none-any.whl")
    -- Damage to the compressed stream reaches each decompressor, liblzma's binding among them.
    for_ [(".tar.gz", GZip.compress), (".tar.bz2", BZip.compress), (".tar.xz", Lzma.compress)] $ \(suffix, compress) ->
        it ("answers every damaged " <> toString suffix <> " sdist with its metadata or a refusal") $ hedgehog $ do
            tars <- evalIO sdistTars
            survivesDamage (fmap (BSL.toStrict . compress . BSL.fromStrict) tars) decodeUtf8 (extract ("example-1" <> suffix))
    -- Damage under intact compression reaches the tar reader.
    it "answers every sdist with a damaged tar under intact gzip with its metadata or a refusal" $ hedgehog $ do
        tars <- evalIO sdistTars
        survivesDamage tars decodeUtf8 (extract "example-1.tar.gz" . BSL.toStrict . GZip.compress . BSL.fromStrict)
  where
    extract = archiveMetadata defaultLimits (const (pure ())) (mkPackageName PyPI Nothing "example") (mkVersion PyPI "1")

-- Uncompressed sdist trees: the metadata alone, and the metadata among sources and a nested package.
sdistTars :: IO (NonEmpty ByteString)
sdistTars = do
    bare <- tarBytes [("example-1/PKG-INFO", metadata)]
    sources <- tarBytes [("example-1/PKG-INFO", metadata), ("example-1/setup.cfg", "[metadata]\nname = example\n"), ("example-1/src/example/__init__.py", "VERSION = '1'\n")]
    pure (BSL.toStrict bare :| [BSL.toStrict sources])

-- Python tarfile/lzma fixture. Its partner changes only the dictionary property and the block-header CRC.
ordinaryDictionaryArchive :: ByteString
ordinaryDictionaryArchive = BS.pack [0xfd, 0x37, 0x7a, 0x58, 0x5a, 0x00, 0x00, 0x04, 0xe6, 0xd6, 0xb4, 0x46, 0x02, 0x00, 0x21, 0x01, 0x0c, 0x00, 0x00, 0x00, 0x8f, 0x98, 0x41, 0x9c, 0xe0, 0x27, 0xff, 0x00, 0x98, 0x5d, 0x00, 0x32, 0x9e, 0x08, 0x46, 0x81, 0x33, 0x76, 0xe4, 0x2b, 0x65, 0x2b, 0x45, 0xfd, 0xd2, 0xe4, 0x28, 0x73, 0xd8, 0xe2, 0xeb, 0x69, 0x5d, 0x7c, 0x93, 0x62, 0x41, 0x40, 0xf2, 0x2c, 0x94, 0x2b, 0xae, 0x49, 0x3a, 0x96, 0xaa, 0x31, 0x77, 0xf0, 0x53, 0x76, 0x92, 0xae, 0x38, 0xae, 0xf4, 0x79, 0x57, 0xee, 0x26, 0x2f, 0xf1, 0x7e, 0x5d, 0x28, 0xde, 0x65, 0xbe, 0x53, 0x1c, 0x80, 0x66, 0x98, 0x90, 0x90, 0x00, 0xe6, 0xc4, 0xdd, 0xda, 0xa8, 0xe5, 0x06, 0xe8, 0xd4, 0xac, 0x2f, 0x28, 0x19, 0x14, 0xcc, 0x63, 0x69, 0x47, 0x6d, 0x07, 0x69, 0x28, 0x0b, 0x28, 0x15, 0xb8, 0xca, 0xa2, 0x6d, 0x88, 0xbb, 0x6a, 0x7e, 0xbb, 0xc8, 0x53, 0xc5, 0xd1, 0x32, 0xd9, 0x0a, 0x16, 0x53, 0xde, 0x64, 0xc7, 0xb0, 0x72, 0x7f, 0x30, 0x8d, 0x20, 0xcc, 0xb5, 0xd9, 0xe9, 0x4d, 0xba, 0xff, 0xab, 0xf4, 0x36, 0x98, 0xc2, 0x47, 0x99, 0x3b, 0xf4, 0x04, 0x01, 0x07, 0x7f, 0xfa, 0x12, 0x03, 0x71, 0x60, 0x43, 0x1a, 0x45, 0x85, 0x4c, 0x27, 0x81, 0xc1, 0x00, 0x00, 0xa4, 0x98, 0x66, 0x8f, 0xa2, 0xdc, 0xcc, 0xc8, 0x00, 0x01, 0xb4, 0x01, 0x80, 0x50, 0x00, 0x00, 0x85, 0x34, 0x8b, 0xfe, 0xb1, 0xc4, 0x67, 0xfb, 0x02, 0x00, 0x00, 0x00, 0x00, 0x04, 0x59, 0x5a]

oversizedDictionaryArchive :: ByteString
oversizedDictionaryArchive = BS.pack [0xfd, 0x37, 0x7a, 0x58, 0x5a, 0x00, 0x00, 0x04, 0xe6, 0xd6, 0xb4, 0x46, 0x02, 0x00, 0x21, 0x01, 0x28, 0x00, 0x00, 0x00, 0xe6, 0xa0, 0x11, 0xb3, 0xe0, 0x27, 0xff, 0x00, 0x98, 0x5d, 0x00, 0x32, 0x9e, 0x08, 0x46, 0x81, 0x33, 0x76, 0xe4, 0x2b, 0x65, 0x2b, 0x45, 0xfd, 0xd2, 0xe4, 0x28, 0x73, 0xd8, 0xe2, 0xeb, 0x69, 0x5d, 0x7c, 0x93, 0x62, 0x41, 0x40, 0xf2, 0x2c, 0x94, 0x2b, 0xae, 0x49, 0x3a, 0x96, 0xaa, 0x31, 0x77, 0xf0, 0x53, 0x76, 0x92, 0xae, 0x38, 0xae, 0xf4, 0x79, 0x57, 0xee, 0x26, 0x2f, 0xf1, 0x7e, 0x5d, 0x28, 0xde, 0x65, 0xbe, 0x53, 0x1c, 0x80, 0x66, 0x98, 0x90, 0x90, 0x00, 0xe6, 0xc4, 0xdd, 0xda, 0xa8, 0xe5, 0x06, 0xe8, 0xd4, 0xac, 0x2f, 0x28, 0x19, 0x14, 0xcc, 0x63, 0x69, 0x47, 0x6d, 0x07, 0x69, 0x28, 0x0b, 0x28, 0x15, 0xb8, 0xca, 0xa2, 0x6d, 0x88, 0xbb, 0x6a, 0x7e, 0xbb, 0xc8, 0x53, 0xc5, 0xd1, 0x32, 0xd9, 0x0a, 0x16, 0x53, 0xde, 0x64, 0xc7, 0xb0, 0x72, 0x7f, 0x30, 0x8d, 0x20, 0xcc, 0xb5, 0xd9, 0xe9, 0x4d, 0xba, 0xff, 0xab, 0xf4, 0x36, 0x98, 0xc2, 0x47, 0x99, 0x3b, 0xf4, 0x04, 0x01, 0x07, 0x7f, 0xfa, 0x12, 0x03, 0x71, 0x60, 0x43, 0x1a, 0x45, 0x85, 0x4c, 0x27, 0x81, 0xc1, 0x00, 0x00, 0xa4, 0x98, 0x66, 0x8f, 0xa2, 0xdc, 0xcc, 0xc8, 0x00, 0x01, 0xb4, 0x01, 0x80, 0x50, 0x00, 0x00, 0x85, 0x34, 0x8b, 0xfe, 0xb1, 0xc4, 0x67, 0xfb, 0x02, 0x00, 0x00, 0x00, 0x00, 0x04, 0x59, 0x5a]

embeddedHeaderControl :: ByteString
embeddedHeaderControl = BS.pack [0x50, 0x4b, 0x03, 0x04, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x6d, 0xa5, 0x4b, 0x5d, 0x71, 0x21, 0xfd, 0x53, 0x3d, 0x00, 0x00, 0x00, 0x3d, 0x00, 0x00, 0x00, 0x1c, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2d, 0x31, 0x2e, 0x64, 0x69, 0x73, 0x74, 0x2d, 0x69, 0x6e, 0x66, 0x6f, 0x2f, 0x4d, 0x45, 0x54, 0x41, 0x44, 0x41, 0x54, 0x41, 0x4d, 0x65, 0x74, 0x61, 0x64, 0x61, 0x74, 0x61, 0x2d, 0x56, 0x65, 0x72, 0x73, 0x69, 0x6f, 0x6e, 0x3a, 0x20, 0x32, 0x2e, 0x34, 0x0a, 0x4e, 0x61, 0x6d, 0x65, 0x3a, 0x20, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x0a, 0x56, 0x65, 0x72, 0x73, 0x69, 0x6f, 0x6e, 0x3a, 0x20, 0x31, 0x0a, 0x0a, 0x44, 0x65, 0x73, 0x63, 0x72, 0x69, 0x70, 0x74, 0x69, 0x6f, 0x6e, 0x2e, 0x0a, 0x50, 0x4b, 0x03, 0x04, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x6d, 0xa5, 0x4b, 0x5d, 0x47, 0xc9, 0x86, 0xe0, 0x6d, 0x00, 0x00, 0x00, 0x6d, 0x00, 0x00, 0x00, 0x0c, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2f, 0x64, 0x61, 0x74, 0x61, 0x70, 0x72, 0x65, 0x66, 0x69, 0x78, 0x50, 0x4b, 0x03, 0x04, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x8f, 0x44, 0x3f, 0x68, 0x2d, 0x00, 0x00, 0x00, 0x2d, 0x00, 0x00, 0x00, 0x1c, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2d, 0x31, 0x2e, 0x64, 0x69, 0x73, 0x74, 0x2d, 0x69, 0x6e, 0x66, 0x6f, 0x2f, 0x4d, 0x45, 0x54, 0x41, 0x44, 0x41, 0x54, 0x41, 0x4d, 0x65, 0x74, 0x61, 0x64, 0x61, 0x74, 0x61, 0x2d, 0x56, 0x65, 0x72, 0x73, 0x69, 0x6f, 0x6e, 0x3a, 0x20, 0x32, 0x2e, 0x34, 0x0a, 0x4e, 0x61, 0x6d, 0x65, 0x3a, 0x20, 0x6f, 0x74, 0x68, 0x65, 0x72, 0x0a, 0x56, 0x65, 0x72, 0x73, 0x69, 0x6f, 0x6e, 0x3a, 0x20, 0x31, 0x0a, 0x50, 0x4b, 0x01, 0x02, 0x14, 0x03, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x6d, 0xa5, 0x4b, 0x5d, 0x71, 0x21, 0xfd, 0x53, 0x3d, 0x00, 0x00, 0x00, 0x3d, 0x00, 0x00, 0x00, 0x1c, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x80, 0x01, 0x00, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2d, 0x31, 0x2e, 0x64, 0x69, 0x73, 0x74, 0x2d, 0x69, 0x6e, 0x66, 0x6f, 0x2f, 0x4d, 0x45, 0x54, 0x41, 0x44, 0x41, 0x54, 0x41, 0x50, 0x4b, 0x01, 0x02, 0x14, 0x03, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x6d, 0xa5, 0x4b, 0x5d, 0x47, 0xc9, 0x86, 0xe0, 0x6d, 0x00, 0x00, 0x00, 0x6d, 0x00, 0x00, 0x00, 0x0c, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x80, 0x01, 0x77, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2f, 0x64, 0x61, 0x74, 0x61, 0x50, 0x4b, 0x05, 0x06, 0x00, 0x00, 0x00, 0x00, 0x02, 0x00, 0x02, 0x00, 0x84, 0x00, 0x00, 0x00, 0x0e, 0x01, 0x00, 0x00, 0x00, 0x00]

redirectedHeaderArchive :: ByteString
redirectedHeaderArchive = BS.pack [0x50, 0x4b, 0x03, 0x04, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x6d, 0xa5, 0x4b, 0x5d, 0x71, 0x21, 0xfd, 0x53, 0x3d, 0x00, 0x00, 0x00, 0x3d, 0x00, 0x00, 0x00, 0x1c, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2d, 0x31, 0x2e, 0x64, 0x69, 0x73, 0x74, 0x2d, 0x69, 0x6e, 0x66, 0x6f, 0x2f, 0x4d, 0x45, 0x54, 0x41, 0x44, 0x41, 0x54, 0x41, 0x4d, 0x65, 0x74, 0x61, 0x64, 0x61, 0x74, 0x61, 0x2d, 0x56, 0x65, 0x72, 0x73, 0x69, 0x6f, 0x6e, 0x3a, 0x20, 0x32, 0x2e, 0x34, 0x0a, 0x4e, 0x61, 0x6d, 0x65, 0x3a, 0x20, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x0a, 0x56, 0x65, 0x72, 0x73, 0x69, 0x6f, 0x6e, 0x3a, 0x20, 0x31, 0x0a, 0x0a, 0x44, 0x65, 0x73, 0x63, 0x72, 0x69, 0x70, 0x74, 0x69, 0x6f, 0x6e, 0x2e, 0x0a, 0x50, 0x4b, 0x03, 0x04, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x6d, 0xa5, 0x4b, 0x5d, 0x47, 0xc9, 0x86, 0xe0, 0x6d, 0x00, 0x00, 0x00, 0x6d, 0x00, 0x00, 0x00, 0x0c, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2f, 0x64, 0x61, 0x74, 0x61, 0x70, 0x72, 0x65, 0x66, 0x69, 0x78, 0x50, 0x4b, 0x03, 0x04, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x8f, 0x44, 0x3f, 0x68, 0x2d, 0x00, 0x00, 0x00, 0x2d, 0x00, 0x00, 0x00, 0x1c, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2d, 0x31, 0x2e, 0x64, 0x69, 0x73, 0x74, 0x2d, 0x69, 0x6e, 0x66, 0x6f, 0x2f, 0x4d, 0x45, 0x54, 0x41, 0x44, 0x41, 0x54, 0x41, 0x4d, 0x65, 0x74, 0x61, 0x64, 0x61, 0x74, 0x61, 0x2d, 0x56, 0x65, 0x72, 0x73, 0x69, 0x6f, 0x6e, 0x3a, 0x20, 0x32, 0x2e, 0x34, 0x0a, 0x4e, 0x61, 0x6d, 0x65, 0x3a, 0x20, 0x6f, 0x74, 0x68, 0x65, 0x72, 0x0a, 0x56, 0x65, 0x72, 0x73, 0x69, 0x6f, 0x6e, 0x3a, 0x20, 0x31, 0x0a, 0x50, 0x4b, 0x01, 0x02, 0x14, 0x03, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x6d, 0xa5, 0x4b, 0x5d, 0x8f, 0x44, 0x3f, 0x68, 0x2d, 0x00, 0x00, 0x00, 0x2d, 0x00, 0x00, 0x00, 0x1c, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x80, 0x01, 0xa7, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2d, 0x31, 0x2e, 0x64, 0x69, 0x73, 0x74, 0x2d, 0x69, 0x6e, 0x66, 0x6f, 0x2f, 0x4d, 0x45, 0x54, 0x41, 0x44, 0x41, 0x54, 0x41, 0x50, 0x4b, 0x01, 0x02, 0x14, 0x03, 0x14, 0x00, 0x00, 0x00, 0x00, 0x00, 0x6d, 0xa5, 0x4b, 0x5d, 0x47, 0xc9, 0x86, 0xe0, 0x6d, 0x00, 0x00, 0x00, 0x6d, 0x00, 0x00, 0x00, 0x0c, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x00, 0x80, 0x01, 0x77, 0x00, 0x00, 0x00, 0x65, 0x78, 0x61, 0x6d, 0x70, 0x6c, 0x65, 0x2f, 0x64, 0x61, 0x74, 0x61, 0x50, 0x4b, 0x05, 0x06, 0x00, 0x00, 0x00, 0x00, 0x02, 0x00, 0x02, 0x00, 0x84, 0x00, 0x00, 0x00, 0x0e, 0x01, 0x00, 0x00, 0x00, 0x00]

data ChargeStopped = ChargeStopped
    deriving stock (Eq, Show)

instance Exception ChargeStopped

observedCharge :: Limits -> Text -> ByteString -> IO Int
observedCharge limits filename bytes = do
    peak <- newIORef 0
    let charge requested = modifyIORef' peak (max requested)
    result <- archiveMetadata limits charge (mkPackageName PyPI Nothing "example") (mkVersion PyPI "1") filename bytes
    void (expectRight result)
    readIORef peak

replaceArchiveBytes :: Int -> ByteString -> ByteString -> ByteString
replaceArchiveBytes offset replacement bytes = BS.take offset bytes <> replacement <> BS.drop (offset + BS.length replacement) bytes
