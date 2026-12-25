-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Merge precedence, divergence signals, and accumulator laws.
module Ecluse.Core.Package.MergeSpec (spec) where

import Data.Aeson (object, (.=))
import Data.Aeson.Key qualified as Key
import Data.List (lookup, nub)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T
import Data.Time (UTCTime (..), fromGregorian)
import GHC.Conc (getAllocationCounter)
import Hedgehog (Gen, forAll, (===))
import Hedgehog qualified as H
import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog, modifyMaxSuccess)
import UnliftIO (evaluate)

import Ecluse.Core.Ecosystem (Ecosystem (..))
import Ecluse.Core.Package
import Ecluse.Core.Package.Entry (AdmittedEntry (..), EntryKey (..))
import Ecluse.Core.Package.Hash (canonicalHashValue)
import Ecluse.Core.Package.Integrity (VersionIntegrity (MeetsFloor), assertedAlg, classifyDigests)
import Ecluse.Core.Package.Merge hiding (contribute, mergePackuments)
import Ecluse.Core.Package.Merge qualified as Merge

import Ecluse.Core.Registry.WireSupport (Projection (Projected))
import Ecluse.Core.Snapshot (Snapshot (..))
import Ecluse.Core.Version (Version, mkVersion, renderVersion, selectLatest)
import Ecluse.Test.Package (hexSha1Of, hexSha256Of, sriSha256Of, sriSha512Of, thingName, unsafeHash, validSha256, validSha256Sri)
import Ecluse.Test.Package qualified as Package
import Ecluse.Test.Registry.Npm qualified as NpmFixture
import Ecluse.Test.Registry.Npm.Project (parsePackageInfoFromValue)
import Ecluse.Test.Registry.PyPI (simpleFile, withFileKeys)
import Ecluse.Test.Registry.PyPI.Project (projectSimpleIndexFromValue)
import Ecluse.Test.Snapshot (digestOf, syntheticSnapshot)

mergePackuments :: [(Provenance, PackageInfo)] -> Maybe MergePlan
mergePackuments = Merge.mergePackuments . map (second syntheticSnapshot)

contribute :: Provenance -> PackageInfo -> Merge
contribute provenance = Merge.contribute provenance . syntheticSnapshot

name :: PackageName
name = thingName

-- Every version shares a filename because comparison keys include the artifact file.
artifactWith :: [Hash] -> Artifact
artifactWith hs =
    (Package.artifactWith hs)
        { artFilename = "thing.tgz"
        , artUrl = "https://example.test/thing.tgz"
        }

-- A file under another name, for a version that carries more than the fixture tarball.
wheelWith :: Text -> [Hash] -> Artifact
wheelWith fileName hs =
    (artifactWith hs){artFilename = fileName, artUrl = "https://example.test/" <> fileName}

detailsWith :: Text -> [Hash] -> PackageDetails
detailsWith rawVer hs =
    (Package.sampleDetails name (mkVersion Npm rawVer))
        { pkgPublishedAt = Just t0
        , pkgArtifacts = artifactWith hs :| []
        }

t0 :: UTCTime
t0 = UTCTime (fromGregorian 2026 1 1) 0

-- A lone source keeps its lexically highest version as the fixture's latest tag.
packumentWith :: [(Text, [Hash])] -> PackageInfo
packumentWith vs =
    PackageInfo
        { infoName = name
        , infoVersions = Map.fromList [(v, detailsWith v hs) | (v, hs) <- vs]
        , infoDistTags = case sortOn Down (map fst vs) of
            [] -> Map.empty
            (hi : _) -> Map.singleton "latest" (mkVersion Npm hi)
        , infoInvalidEntries = []
        }

withArtifacts :: NonEmpty Artifact -> PackageInfo -> PackageInfo
withArtifacts arts info = info{infoVersions = Map.map (\d -> d{pkgArtifacts = arts}) (infoVersions info)}

withPublishedAt :: UTCTime -> PackageInfo -> PackageInfo
withPublishedAt t info =
    info{infoVersions = Map.map (\d -> d{pkgPublishedAt = Just t}) (infoVersions info)}

packument :: [(Text, Text)] -> PackageInfo
packument vs = packumentWith [(v, [unsafeHash SRI d]) | (v, d) <- vs]

-- The fixture with its @latest@ tag aimed at one version, replacing the default.
latestAt :: Text -> PackageInfo -> PackageInfo
latestAt raw info = info{infoDistTags = Map.singleton "latest" (mkVersion Npm raw)}

-- A well-formed sha512 SRI derived from a mnemonic label. Distinct labels yield distinct
-- digests, and the same label always yields the same digest.
validSriOf :: Text -> Text
validSriOf = sriSha512Of . encodeUtf8

-- Well-formed hex SHA-1 / SHA-256 digests derived from a label (40- / 64-hex).
validSha1Of, validSha256Of :: Text -> Text
validSha1Of = hexSha1Of . encodeUtf8
validSha256Of = hexSha256Of . encodeUtf8

-- A well-formed sha256 SRI (@sha256-\<base64\>@) derived from a label. A recomputing
-- mirror serves this in place of, or beside, npm's sha512.
validSha256SriOf :: Text -> Text
validSha256SriOf = sriSha256Of . encodeUtf8

-- Mnemonic SRI tokens (each a distinct, well-formed sha512 SRI), named for the role
-- each plays in the collision / divergence tests.
sriAaa, sriBbb, sriCcc, sriPriv, sriPrivate, sriPub, sriPublic, sriSame :: Text
sriAaa = validSriOf "aaa"
sriBbb = validSriOf "bbb"
sriCcc = validSriOf "ccc"
sriPriv = validSriOf "priv"
sriPrivate = validSriOf "private"
sriPub = validSriOf "pub"
sriPublic = validSriOf "public"
sriSame = validSriOf "same"

sriX, sriY, sriT, sriG1, sriG2, sriCapA, sriCapB, sriLowA, sriLowB, sriLowC :: Text
sriX = validSriOf "X"
sriY = validSriOf "Y"
sriT = validSriOf "T"
sriG1 = validSriOf "G1"
sriG2 = validSriOf "G2"
sriCapA = validSriOf "A"
sriCapB = validSriOf "B"
sriLowA = validSriOf "a"
sriLowB = validSriOf "b"
sriLowC = validSriOf "c"

-- SHA-1 / SHA-256 mnemonic digests for the shared-algorithm cross-check tests.
sha1Abc, sha1Dead, sha256Def :: Text
sha1Abc = validSha1Of "abc"
sha1Dead = validSha1Of "deadbeef"
sha256Def = validSha256Of "def"

sriPair :: Text -> (Text, Maybe HashAlg, Text)
sriPair s = ("thing.tgz", sriAlgorithm s, sriBody s)

survivorKeys :: MergePlan -> [Text]
survivorKeys = sort . Map.keys . mpSurvivors

winnerOf :: Text -> MergePlan -> Maybe SourceId
winnerOf key = Map.lookup key . mpSurvivors

latestKey :: MergePlan -> Maybe Text
latestKey p = renderVersion <$> Map.lookup "latest" (mpDistTags p)

winnerProvenances :: [(Provenance, PackageInfo)] -> MergePlan -> Map Text Provenance
winnerProvenances inputs plan =
    -- Index the inputs by 'SourceId' (their list position) up front, so the lookup
    -- is total, with no partial indexing into the list.
    Map.mapMaybe (`Map.lookup` byId) (mpSurvivors plan)
  where
    byId = Map.fromList (zip [0 ..] (map fst inputs))

genDigest :: Gen Text
genDigest = validSriOf <$> Gen.text (Range.singleton 6) Gen.alphaNum

-- | An arbitrary 40-hex-character SHA-1 shasum (npm's @dist.shasum@ wire form).
genSha1 :: Gen Text
genSha1 = Gen.text (Range.singleton 40) Gen.hexit

-- | A simple numeric semver so generated versions always parse and order.
genVersionStr :: Gen Text
genVersionStr = do
    a <- Gen.int (Range.linear 0 9)
    b <- Gen.int (Range.linear 0 9)
    c <- Gen.int (Range.linear 0 9)
    pure (show a <> "." <> show b <> "." <> show c)

genSource :: Gen (Provenance, PackageInfo)
genSource = do
    prov <- Gen.element [TrustedSource, GatedSource]
    n <- Gen.int (Range.linear 0 5)
    vers <- Gen.list (Range.singleton n) genVersionStr
    let distinct = nub vers
    pairs <- forM distinct (\v -> (,) v <$> genDigest)
    pure (prov, packument pairs)

genSources :: Gen [(Provenance, PackageInfo)]
genSources = Gen.list (Range.linear 1 4) genSource

-- An empty source list yields 'mempty', so the law checks cover the identity too.
genMerge :: Gen Merge
genMerge = foldMap (uncurry contribute) <$> Gen.list (Range.linear 0 3) genSource

type Triples = [(Text, Maybe HashAlg, Text)]

-- Each divergence as plain facts, because a spec cannot build an 'IntegrityFingerprint'.
divergenceFacts :: MergePlan -> Set (Text, Triples, Triples)
divergenceFacts =
    Set.map (\d -> (divVersion d, integrityHashes (divWinning d), integrityHashes (divLosing d))) . mpDivergences

-- Each version's copies in precedence order, the winner first.
copiesByVersion :: [(Provenance, PackageInfo)] -> Map Text (NonEmpty PackageDetails)
copiesByVersion = fmap (fmap snd) . rankedCopies

-- Each version's copies with their precedence rank, the winner first.
rankedCopies :: [(Provenance, PackageInfo)] -> Map Text (NonEmpty ((Provenance, SourceId), PackageDetails))
rankedCopies sources =
    NE.sortWith fst
        <$> Map.fromListWith
            (<>)
            [ (key, one ((prov, position), details))
            | (position, (prov, info)) <- zip [0 ..] sources
            , (key, details) <- Map.toList (infoVersions info)
            ]

-- What a render reads from the plan, in strict fields, so a deferred field compares by value.
data RenderFields = RenderFields (Map Text SourceId) (Map Text Version) (Map Text (NonEmpty AdmittedEntry)) (Map Text UTCTime)
    deriving stock (Eq, Show)

renderFields :: MergePlan -> RenderFields
renderFields plan = RenderFields (mpSurvivors plan) (mpDistTags plan) (mpArtifacts plan) (mpTime plan)

-- Each version's winning copy, each tag from its highest-precedence source, and @latest@ from the shared selector.
referenceRenderFields :: [(Provenance, PackageInfo)] -> RenderFields
referenceRenderFields sources =
    RenderFields (snd . fst <$> winners) tags (Map.mapMaybe admitted winners) (Map.mapMaybe (pkgPublishedAt . snd) winners)
  where
    ranked = sortOn fst [((prov, position), info) | (position, (prov, info)) <- zip [0 ..] sources]
    winners = NE.head <$> rankedCopies sources
    digests = Map.fromList [(rank, snapshotDigest (syntheticSnapshot info)) | (rank, info) <- ranked]
    admitted (rank, details) = (\digest -> admittedAs digest <$> pkgArtifacts details) <$> Map.lookup rank digests
    admittedAs digest art = AdmittedEntry digest (artEntryKey art) (artFilename art)
    carried = Map.filter ((`Map.member` winners) . renderVersion) (Map.unions (map (infoDistTags . snd) ranked))
    -- The public tag alone once a public source contributes, and the private one only where none did.
    tagSources = if any ((== GatedSource) . fst) sources then GatedSource else TrustedSource
    chosenLatest = listToMaybe [v | ((prov, _), info) <- ranked, prov == tagSources, Just v <- [Map.lookup "latest" (infoDistTags info)]]
    tags = maybe (Map.delete "latest" carried) (\v -> Map.insert "latest" v carried) (selectLatest chosenLatest (map (pkgVersion . snd) (Map.elems winners)))

-- The divergence set from the fingerprint test and then the contradiction test alone, over every
-- copy of a version. The merge must agree with it whatever it tests first.
referenceDivergences :: [(Provenance, PackageInfo)] -> Set (Text, Triples, Triples)
referenceDivergences sources =
    Set.fromList
        [ (key, win, lose)
        | (key, copies@(winner :| _)) <- Map.toList (copiesByVersion sources)
        , let win = referenceFingerprint winner
        , candidate <- toList copies
        , let lose = referenceFingerprint candidate
        , lose /= win
        , referenceContradicts winner candidate
        ]

referenceFingerprint :: PackageDetails -> Triples
referenceFingerprint details =
    sort [(artFilename art, assertedAlg h, spelledBody h) | art <- toList (pkgArtifacts details), h <- artHashes art]
  where
    spelledBody h = if hashAlg h == SRI then sriBody (hashValue h) else hashValue h

referenceContradicts :: PackageDetails -> PackageDetails -> Bool
referenceContradicts a b = or (Map.intersectionWith (/=) (digests a) (digests b))
  where
    digests details =
        Map.fromListWith
            Set.union
            [ ((artFilename art, assertedAlg h), Set.singleton (fromMaybe (hashValue h) (canonicalHashValue h)))
            | art <- toList (pkgArtifacts details)
            , h <- artHashes art
            ]

-- How a losing copy of a version relates to the winning one, for the coverage classes.
data Relation = Relation
    { relSpelledAlike :: Bool
    -- ^ The same file names and hashes, as written and in the same order.
    , relFingerprintsDiffer :: Bool
    , relContradicts :: Bool
    , relFileSetsDiffer :: Bool
    }

relations :: [(Provenance, PackageInfo)] -> [Relation]
relations sources =
    [ Relation
        { relSpelledAlike = asWritten loser == asWritten winner
        , relFingerprintsDiffer = referenceFingerprint loser /= referenceFingerprint winner
        , relContradicts = referenceContradicts winner loser
        , relFileSetsDiffer = fileNames loser /= fileNames winner
        }
    | winner :| losers <- Map.elems (copiesByVersion sources)
    , loser <- losers
    ]
  where
    asWritten = map (\art -> (artFilename art, artHashes art)) . toList . pkgArtifacts
    fileNames = sort . map artFilename . toList . pkgArtifacts

-- Text that 'mkHash' refuses, as a record update can leave it. The two share one fingerprint
-- entry and differ in the body the merge compares.
forgedSri, forgedHex :: Hash
forgedSri = (unsafeHash SRI validSha256Sri){hashValue = "sha256-forged"}
forgedHex = (unsafeHash SHA256 validSha256){hashValue = "forged"}

-- One payload's digest in each spelling the merge compares.
spellingsOf :: ByteString -> [Hash]
spellingsOf bytes =
    [ unsafeHash SHA1 (hexSha1Of bytes)
    , unsafeHash SHA256 (hexSha256Of bytes)
    , unsafeHash SHA256 (T.toUpper (hexSha256Of bytes))
    , unsafeHash SRI (sriSha256Of bytes)
    , unsafeHash SRI (sriSha512Of bytes)
    ]

genRelease :: Text -> Gen PackageDetails
genRelease rawVer = do
    files <- Gen.nonEmpty (Range.linear 1 2) genFile
    pure (detailsWith rawVer []){pkgArtifacts = files}
  where
    genFile = wheelWith <$> Gen.element ["thing.tgz", "thing.whl"] <*> Gen.list (Range.linear 0 3) genHash
    genHash = Gen.frequency [(2, Gen.element (spellingsOf "a" <> spellingsOf "b")), (1, Gen.element [forgedSri, forgedHex])]

-- Another source's copy of a release: the same, reordered, with its forged digests respelled, with
-- each digest replaced by that of other bytes, or unrelated.
genCopy :: (Text, PackageDetails) -> Gen (Text, PackageDetails)
genCopy (key, release) =
    (,) key
        <$> Gen.frequency
            [ (3, pure release)
            , (2, pure (overFiles (NE.reverse . fmap (overHashes reverse))))
            , (2, pure (overFiles (fmap (overHashes (map (swapping [forgedSri] [forgedHex]))))))
            , (2, pure (overFiles (fmap (overHashes (map (swapping (spellingsOf "a") (spellingsOf "b")))))))
            , (3, genRelease key)
            ]
  where
    overFiles f = release{pkgArtifacts = f (pkgArtifacts release)}
    overHashes f art = art{artHashes = f (artHashes art)}
    swapping xs ys h = fromMaybe h (lookup h (zip (xs <> ys) (ys <> xs)))

-- Sources over four releases whose copies differ in publish time and file, with tags aimed at a release or an absent version.
genRenderedSources :: Gen [(Provenance, PackageInfo)]
genRenderedSources = Gen.list (Range.linear 1 4) $ do
    prov <- Gen.element [TrustedSource, GatedSource]
    copies <- traverse genCopyOf =<< Gen.subsequence releases
    tags <- Gen.list (Range.constant 0 3) ((,) <$> Gen.element ["latest", "next", "beta"] <*> Gen.element (map (mkVersion Npm) ("9.9.9" : releases)))
    pure (prov, (packumentWith []){infoVersions = Map.fromList copies, infoDistTags = Map.fromList tags})
  where
    releases = ["1.0.0", "1.1.0", "2.0.0-rc.1", "2.0.0"]
    genCopyOf key = do
        published <- Gen.frequency [(1, pure Nothing), (2, Just . (`UTCTime` 0) . fromGregorian 2026 1 <$> Gen.int (Range.constant 1 28))]
        file <- Gen.element ["thing.tgz", "thing.whl"]
        pure (key, (detailsWith key []){pkgPublishedAt = published, pkgArtifacts = wheelWith file [] :| []})

-- Two or three sources over three releases, each carrying its own copy of some of them.
genContestedSources :: Gen [(Provenance, PackageInfo)]
genContestedSources = do
    releases <- traverse (\key -> (,) key <$> genRelease key) ["1.0.0", "2.0.0", "3.0.0"]
    Gen.list (Range.linear 2 3) $ do
        prov <- Gen.element [TrustedSource, GatedSource]
        carried <- Gen.frequency [(1, pure []), (3, Gen.subsequence releases), (6, pure releases)]
        copies <- traverse genCopy carried
        pure (prov, (packumentWith []){infoVersions = Map.fromList copies})

agreeingVersions :: Int64
agreeingVersions = 1024

-- A source of two-file releases, each file carrying the same digests.
agreeingSource :: Int -> PackageInfo
agreeingSource digestsPerFile =
    withArtifacts files (packumentWith [(show i <> ".0.0", []) | i <- [1 .. agreeingVersions]])
  where
    digests = [unsafeHash SRI (validSriOf (show j)) | j <- [1 .. digestsPerFile]]
    files = artifactWith digests :| [wheelWith "thing.whl" digests]

-- The bytes a merge of sources that do not diverge allocates.
mergeAllocation :: [(Provenance, PackageInfo)] -> IO Int64
mergeAllocation sources = do
    let inputs = map (second syntheticSnapshot) sources
    _ <- evaluate (T.length (show inputs))
    allocationBefore <- getAllocationCounter
    divergences <- evaluate (maybe (-1) wholePlanDivergences (Merge.mergePackuments inputs))
    allocationAfter <- getAllocationCounter
    divergences `shouldBe` 0
    pure (allocationBefore - allocationAfter)

-- The merge allocation of alike copies from these sources, with one digest per file and then sixteen.
alikeAllocations :: [Provenance] -> IO (Int64, Int64)
alikeAllocations provenances = (,) <$> alike 1 <*> alike 16
  where
    alike digests = mergeAllocation [(prov, agreeingSource digests) | prov <- provenances]

-- Every field forced, as an npm render forces them, so the allocation bounds price the whole plan.
wholePlanDivergences :: MergePlan -> Int
wholePlanDivergences plan = mpDistTags plan `seq` mpArtifacts plan `seq` mpAdditions plan `seq` mpTime plan `seq` Set.size (mpDivergences plan)

spec :: Spec
spec = do
    describe "integrityDivergences" $ do
        it "compares only overlapping versions and preserves the trusted fingerprint" $ do
            let trusted = packument [("1.0.0", sriPriv), ("3.0.0", sriSame)]
                public = packument [("1.0.0", sriPub), ("2.0.0", sriPublic)]
                conflicts = integrityDivergences (infoVersions trusted) (infoVersions public)
            Just conflicts `shouldBe` (mpDivergences <$> mergePackuments [(TrustedSource, trusted), (GatedSource, public)])
            map divVersion (Set.toList conflicts) `shouldBe` ["1.0.0"]
            map (integrityHashes . divWinning) (Set.toList conflicts) `shouldBe` [[sriPair sriPriv]]

        it "ignores absent algorithms and matching digests but retains unequal digest sets" $ do
            let versions hashes = Map.singleton "1.0.0" (detailsWith "1.0.0" hashes)
                trusted = versions [unsafeHash SRI sriPriv]
            integrityDivergences trusted Map.empty `shouldBe` Set.empty
            integrityDivergences Map.empty trusted `shouldBe` Set.empty
            integrityDivergences trusted (versions [unsafeHash SRI (validSha256SriOf "public")]) `shouldBe` Set.empty
            integrityDivergences trusted (versions [unsafeHash SRI sriPriv, unsafeHash SHA1 sha1Abc]) `shouldBe` Set.empty
            Set.size (integrityDivergences trusted (versions [unsafeHash SRI sriPriv, unsafeHash SRI sriPub])) `shouldBe` 1

    describe "withoutTrustedReleases" $ do
        let cargoInfo raws = (packument [(raw, sriSame) | raw <- raws]){infoVersions = Map.fromList [(raw, (detailsWith raw [unsafeHash SRI sriSame]){pkgVersion = mkVersion Cargo raw}) | raw <- raws]}
            remaining trusted gated = Map.keys (infoVersions (withoutTrustedReleases (infoVersions trusted) gated))
        it "drops a gated version whose release a trusted build-metadata spelling claims" $
            remaining (cargoInfo ["1.0.7+corp"]) (cargoInfo ["1.0.7", "1.0.8"]) `shouldBe` ["1.0.8"]
        it "drops a gated build-metadata spelling of a trusted release" $
            remaining (cargoInfo ["1.0.7"]) (cargoInfo ["1.0.7+build"]) `shouldBe` []
        it "keeps an exact key collision for the merge to resolve" $
            remaining (cargoInfo ["1.0.7"]) (cargoInfo ["1.0.7"]) `shouldBe` ["1.0.7"]
        it "keeps a prerelease and a different patch" $
            remaining (cargoInfo ["1.0.7+corp"]) (cargoInfo ["1.0.7-rc.1", "1.0.8"]) `shouldBe` ["1.0.7-rc.1", "1.0.8"]
        it "keeps npm versions that differ only in build metadata" $
            remaining (packument [("1.0.0+a", sriSame)]) (packument [("1.0.0+b", sriSame)]) `shouldBe` ["1.0.0+b"]
        it "leaves the package name and dist-tags unchanged" $ do
            let gated = cargoInfo ["1.0.7", "1.0.8"]
                kept = withoutTrustedReleases (infoVersions (cargoInfo ["1.0.7+corp"])) gated
            infoName kept `shouldBe` infoName gated
            infoDistTags kept `shouldBe` infoDistTags gated

    describe "mergePackuments" $ do
        it "returns Nothing on an empty input (nothing to serve)" $
            mergePackuments [] `shouldBe` Nothing

        it "names the plan after the first input" $ do
            let info = packument [("1.0.0", sriAaa)]
            (mpName <$> mergePackuments [(GatedSource, info)]) `shouldBe` Just name

        it "carries mpName from a contribution, never a manufactured value" $ do
            -- Name validation runs upstream of the merge, so every contribution shares one
            -- validated identity.
            let a = packument [("1.0.0", sriAaa)]
                b = packument [("2.0.0", sriBbb)]
                inputs = [(TrustedSource, a), (GatedSource, b)]
            (mpName <$> mergePackuments inputs) `shouldBe` Just (infoName a)

        it "is the identity on a single input (survivors, tags, time)" $ do
            -- A lone source: every version survives, all won by source 0, with its
            -- own latest kept and its times carried whole.
            let info = packument [("1.0.0", sriAaa), ("2.0.0", sriBbb)]
                plan = mergePackuments [(GatedSource, info)]
            (Map.keys . mpSurvivors <$> plan) `shouldBe` Just ["1.0.0", "2.0.0"]
            (Map.elems . mpSurvivors <$> plan) `shouldBe` Just [0, 0]
            (latestKey =<< plan) `shouldBe` Just "2.0.0"
            (sort . Map.keys . mpTime <$> plan) `shouldBe` Just ["1.0.0", "2.0.0"]

        it "unions versions across sources" $ do
            let trusted = packument [("1.0.0", sriAaa)]
                gated = packument [("2.0.0", sriBbb)]
            (survivorKeys <$> mergePackuments [(TrustedSource, trusted), (GatedSource, gated)])
                `shouldBe` Just ["1.0.0", "2.0.0"]

        it "counts an empty source's position and takes artifacts from the winning snapshot" $ do
            let digest = digestOf "trusted source bytes"
                tarball = (artifactWith [unsafeHash SRI sriSame]){artEntryKey = ObjectEntry "1.0.0"}
                wheel = (wheelWith "thing.whl" [unsafeHash SRI sriSame]){artEntryKey = ArrayEntry 7}
                trusted = withArtifacts (tarball :| [wheel]) (packument [("1.0.0", sriSame)])
                plan =
                    Merge.mergePackuments
                        [ (GatedSource, syntheticSnapshot (packument []))
                        , (GatedSource, syntheticSnapshot (packument [("1.0.0", sriSame)]))
                        , (TrustedSource, Snapshot digest trusted)
                        , (TrustedSource, syntheticSnapshot trusted)
                        ]
            (mpSurvivors <$> plan) `shouldBe` Just (Map.singleton "1.0.0" 2)
            (mpArtifacts <$> plan)
                `shouldBe` Just
                    ( Map.singleton
                        "1.0.0"
                        (AdmittedEntry digest (ObjectEntry "1.0.0") "thing.tgz" :| [AdmittedEntry digest (ArrayEntry 7) "thing.whl"])
                    )

        it "reports no divergence when a collision's integrity agrees" $ do
            let trusted = packument [("1.0.0", sriSame)]
                gated = packument [("1.0.0", sriSame)]
                plan = mergePackuments [(TrustedSource, trusted), (GatedSource, gated)]
            (mpDivergences <$> plan) `shouldBe` Just Set.empty

        it "repoints latest to the highest surviving version when the chosen tag is gone" $ do
            -- Neither source's latest (9.9.9) is in the union, so selectLatest repoints to the
            -- highest stable survivor (3.0.0).
            let trusted =
                    latestAt "9.9.9" (packument [("1.0.0", sriAaa)])
                gated =
                    latestAt "9.9.9" (packument [("3.0.0", sriBbb), ("2.0.0", sriCcc)])
            (latestKey =<< mergePackuments [(TrustedSource, trusted), (GatedSource, gated)])
                `shouldBe` Just "3.0.0"

        it "drops a dist-tag whose target is absent from the union" $ do
            -- A source advertises a "next" tag pointing at a version it does not
            -- actually carry. The merge drops it rather than serving a dangling tag.
            let info =
                    (packument [("1.0.0", sriAaa)])
                        { infoDistTags =
                            Map.fromList
                                [ ("latest", mkVersion Npm "1.0.0")
                                , ("next", mkVersion Npm "9.9.9")
                                ]
                        }
            (Map.keys . mpDistTags <$> mergePackuments [(GatedSource, info)])
                `shouldBe` Just ["latest"]

        it "restricts time to surviving versions" $ do
            let trusted = packument [("1.0.0", sriAaa)]
                gated = packument [("2.0.0", sriBbb)]
            (sort . Map.keys . mpTime <$> mergePackuments [(TrustedSource, trusted), (GatedSource, gated)])
                `shouldBe` Just ["1.0.0", "2.0.0"]

    describe "collision resolution & divergence correction (the supply-chain signal)" $ do
        -- A cross-provenance collision goes to the trusted copy. Disagreeing integrity is flagged
        -- as a tampering signal, never dropped: fail-closed is the caller's decision.
        let trusted = packument [("1.0.0", sriPrivate)] -- source 0
            gated = packument [("1.0.0", sriPublic)] -- source 1
            plan = mergePackuments [(TrustedSource, trusted), (GatedSource, gated)]

        it "keeps the divergent version, won by the trusted source (flags, does not drop)" $ do
            (survivorKeys <$> plan) `shouldBe` Just ["1.0.0"]
            (winnerOf "1.0.0" =<< plan) `shouldBe` Just 0

        it "records the winning (trusted) and losing (gated) integrity for the audit trail" $
            case Set.toList . mpDivergences <$> plan of
                Just [d] -> do
                    divVersion d `shouldBe` "1.0.0"
                    integrityHashes (divWinning d) `shouldBe` [sriPair sriPrivate]
                    integrityHashes (divLosing d) `shouldBe` [sriPair sriPublic]
                other -> expectationFailure ("expected exactly one divergence, got " <> show other)

    describe "copies whose digests are spelled alike" $
        it "cost the same merge whether a file carries one digest or sixteen" $ do
            (oneDigest, sixteenDigests) <- alikeAllocations [TrustedSource, GatedSource]
            -- A fingerprint entry is over 100 bytes. The allowance is 32 for each added digest: fifteen
            -- in each of two files, in each of two copies.
            sixteenDigests `shouldSatisfy` (<= oneDigest + 32 * 15 * 2 * 2 * agreeingVersions)

    describe "three copies whose digests are spelled alike" $
        it "cost the same merge whether a file carries one digest or sixteen" $ do
            (oneDigest, sixteenDigests) <- alikeAllocations [TrustedSource, GatedSource, GatedSource]
            sixteenDigests `shouldSatisfy` (<= oneDigest + 32 * 15 * 2 * 3 * agreeingVersions)

    describe "a version only one source carries" $
        it "is decided before anything is built for a comparison" $ do
            single <- mergeAllocation [(GatedSource, agreeingSource 1)]
            -- Each version costs 822 bytes under the coverage build and 551 under a plain one. Splitting
            -- a one-copy set for the divergence walk adds 120, which this bound catches under coverage.
            single `shouldSatisfy` (<= 885 * agreeingVersions)

    describe "a release both registries carry, file by file" $ do
        let release ecosystem files =
                PackageInfo
                    { infoName = mkPackageName ecosystem Nothing "demo"
                    , infoVersions =
                        Map.fromList
                            [ ("1.0", (Package.sampleDetails (mkPackageName ecosystem Nothing "demo") (mkVersion ecosystem "1.0")){pkgPublishedAt = Just t0, pkgArtifacts = arts})
                            | arts <- maybeToList (nonEmpty [wheelWith file hashes | (file, hashes) <- files])
                            ]
                    , infoDistTags = Map.empty
                    , infoInvalidEntries = []
                    }
            sha256 = unsafeHash SHA256 . validSha256Of
            sha1 = unsafeHash SHA1 . validSha1Of
            listed ecosystem held offered = do
                plan <- mergePackuments [(TrustedSource, release ecosystem held), (GatedSource, release ecosystem offered)]
                describing <- Map.lookup "1.0" (mpSurvivors plan)
                let names = toList . fmap admittedFilename
                pure
                    ( (describing, foldMap names (Map.lookup "1.0" (mpArtifacts plan)))
                    , second names <$> Map.lookup "1.0" (mpAdditions plan)
                    )
            wheelOne = ("one.whl", [sha256 "one"])
            wheelTwo = ("two.whl", [sha256 "two"])
            wheelOwn = ("own.whl", [sha256 "own"])
        forM_ [PyPI, RubyGems, Cargo] $ \ecosystem -> do
            it (show ecosystem <> ": lists the files a half copy still lacks, as the public release describes them") $
                listed ecosystem [wheelOne] [wheelOne, wheelTwo] `shouldBe` Just ((1, ["one.whl", "two.whl"]), Nothing)
            it (show ecosystem <> ": adds a file only the private registry holds to a copied release") $
                listed ecosystem [wheelOne, wheelOwn] [wheelOne, wheelTwo] `shouldBe` Just ((1, ["one.whl", "two.whl"]), Just (0, ["own.whl"]))
            it (show ecosystem <> ": keeps a private release that shares no file with its public namesake") $
                listed ecosystem [wheelOwn] [wheelOne, wheelTwo] `shouldBe` Just ((0, ["own.whl"]), Nothing)
            it (show ecosystem <> ": keeps a private release whose shared file differs from the public one, though another matches") $
                listed ecosystem [wheelOne, ("two.whl", [sha256 "other"])] [wheelOne, wheelTwo] `shouldBe` Just ((0, ["one.whl", "two.whl"]), Nothing)
            it (show ecosystem <> ": keeps a private release that gives no digest to compare") $
                listed ecosystem [("one.whl", [])] [wheelOne, wheelTwo] `shouldBe` Just ((0, ["one.whl"]), Nothing)
            it (show ecosystem <> ": does not take a SHA-1 match for a copy") $ do
                listed ecosystem [("one.whl", [sha1 "one"])] [("one.whl", [sha1 "one"]), wheelTwo] `shouldBe` Just ((0, ["one.whl"]), Nothing)
                listed ecosystem [("one.whl", [sha1 "one"])] [("one.whl", [sha1 "one"])] `shouldBe` Just ((0, ["one.whl"]), Nothing)
        it "npm: keeps the private document, which is the one the author published" $
            listed Npm [wheelOne] [wheelOne] `shouldBe` Just ((0, ["one.whl"]), Nothing)
        it "lists the same files whichever source comes first" $ do
            let held = release PyPI [wheelOne, wheelOwn]
                offered = release PyPI [wheelOne, wheelTwo]
                files plan = sort (foldMap (toList . fmap admittedFilename) (mpArtifacts plan) <> foldMap (toList . fmap admittedFilename . snd) (mpAdditions plan))
            (files <$> mergePackuments [(GatedSource, offered), (TrustedSource, held)]) `shouldBe` Just ["one.whl", "own.whl", "two.whl"]

    describe "divergent private versions retain their listing entries" $ do
        let trusted =
                (packument [("1.0.0", sriSame), ("2.0.0", sriPrivate)])
                    { infoDistTags = Map.fromList [("latest", mkVersion Npm "2.0.0"), ("private-tag", mkVersion Npm "2.0.0")]
                    }
            gated = packument [("1.0.0", sriSame), ("2.0.0", sriPublic)]
            plan = mergePackuments [(TrustedSource, trusted), (GatedSource, gated)]

        it "keeps the private version and latest tag alongside the alarm" $ do
            (survivorKeys <$> plan) `shouldBe` Just ["1.0.0", "2.0.0"]
            (Map.lookup "latest" . mpDistTags <$> plan)
                `shouldBe` Just (Just (mkVersion Npm "2.0.0"))
            (Set.null . mpDivergences <$> plan) `shouldBe` Just False
            (Map.lookup "private-tag" . mpDistTags <$> plan) `shouldBe` Just (Just (mkVersion Npm "2.0.0"))
            (Map.lookup "2.0.0" . mpTime <$> plan) `shouldBe` Just (Just t0)

    describe "divergence compares on shared algorithms, not the whole digest set" $ do
        -- A divergence needs two copies to contradict on a shared algorithm. An asymmetric digest
        -- set is not one: a legacy shasum alone against that shasum plus an SRI is the same bytes.
        let sha1 = unsafeHash SHA1
            sri = unsafeHash SRI

        it "agreeing on the shared SRI is not a divergence though one also carries SHA-1" $ do
            let trusted = (TrustedSource, packumentWith [("1.0.0", [sri sriX, sha1 sha1Dead])])
                gated = (GatedSource, packumentWith [("1.0.0", [sri sriX])])
            (mpDivergences <$> mergePackuments [trusted, gated]) `shouldBe` Just Set.empty

        it "contradicting on the shared SRI is a divergence even when SHA-1 agrees" $ do
            -- A SHA-1 agreement never rescues a contradicting secure digest, so the merge flags the
            -- SRI contradiction anyway.
            let trusted = (TrustedSource, packumentWith [("1.0.0", [sri sriX, sha1 sha1Abc])])
                gated = (GatedSource, packumentWith [("1.0.0", [sri sriY, sha1 sha1Abc])])
                plan = mergePackuments [trusted, gated]
            (map divVersion . Set.toList . mpDivergences <$> plan) `shouldBe` Just ["1.0.0"]

        it "private SHA-1 vs public SHA-1+SHA-256 cross-checks on the shared SHA-1 (not a divergence)" $ do
            -- The sanctioned asymmetric-trust case: the copies share SHA-1 and it agrees, so the
            -- cross-check passes. The public copy clears the admission floor on its SHA-256 alone.
            let trusted = (TrustedSource, packumentWith [("1.0.0", [sha1 sha1Abc])])
                gated = (GatedSource, packumentWith [("1.0.0", [sha1 sha1Abc, unsafeHash SHA256 sha256Def])])
            (mpDivergences <$> mergePackuments [trusted, gated]) `shouldBe` Just Set.empty

        it "SRI+SHA-1 vs SHA-1-only, agreeing on the shared SHA-1, is not a divergence" $ do
            -- The single shared algorithm agrees, so there is no divergence. Whether a weak-only
            -- agreement is itself suspicious is a stricter policy this fold does not decide.
            let trusted = (TrustedSource, packumentWith [("1.0.0", [sri sriX, sha1 sha1Abc])])
                gated = (GatedSource, packumentWith [("1.0.0", [sha1 sha1Abc])])
            (mpDivergences <$> mergePackuments [trusted, gated]) `shouldBe` Just Set.empty

        -- A version may carry several artifacts, each with its own hashes, so one algorithm can
        -- hold several digests. Copies agree on a shared algorithm only when those sets match.
        it "agrees when a shared algorithm carries the same set of digests in any order" $ do
            -- The same two SRI digests on both copies, listed in opposite order: the
            -- per-algorithm set is identical, so this is not a divergence.
            let trusted = (TrustedSource, packumentWith [("1.0.0", [sri sriX, sri sriY])])
                gated = (GatedSource, packumentWith [("1.0.0", [sri sriY, sri sriX])])
            (mpDivergences <$> mergePackuments [trusted, gated]) `shouldBe` Just Set.empty

        it "contradicts when a shared algorithm's set of digests differs" $
            -- One copy offers two SRI digests for the key, the other only one of them.
            -- The digest sets for the shared algorithm differ, so the merge flags it.
            let trusted = (TrustedSource, packumentWith [("1.0.0", [sri sriX, sri sriY])])
                gated = (GatedSource, packumentWith [("1.0.0", [sri sriX])])
             in case Set.toList . mpDivergences <$> mergePackuments [trusted, gated] of
                    Just [d] -> do
                        divVersion d `shouldBe` "1.0.0"
                        integrityHashes (divWinning d) `shouldBe` sort [sriPair sriX, sriPair sriY]
                        integrityHashes (divLosing d) `shouldBe` [sriPair sriX]
                    other -> expectationFailure ("expected exactly one divergence, got " <> show other)

    describe "divergence keys per artifact, not per version (#739)" $ do
        -- A multi-artifact ecosystem spreads a version's digests across files, so the fingerprint
        -- keys each digest by its file: only a shared file's shared algorithm can contradict.
        let sri = unsafeHash SRI

        it "a mirror carrying fewer files than the index is availability, not a divergence" $ do
            -- No shared file contradicts, so the extra wheel is availability, not substituted
            -- bytes.
            let sharedFile = artifactWith [sri sriX]
                extraWheel = wheelWith "thing-extra.whl" [sri sriY]
                trusted = (TrustedSource, withArtifacts (one sharedFile) (packumentWith [("1.0.0", [])]))
                gated = (GatedSource, withArtifacts (sharedFile :| [extraWheel]) (packumentWith [("1.0.0", [])]))
            (mpDivergences <$> mergePackuments [trusted, gated]) `shouldBe` Just Set.empty

        it "a shared file contradicting under a shared algorithm diverges even amid differing file sets" $ do
            -- The tampering signal survives the per-artifact keying. The shared thing.tgz
            -- disagrees, so the version diverges though the file sets also differ.
            let extraWheel = wheelWith "thing-extra.whl" [sri sriY]
                trusted = (TrustedSource, withArtifacts (one (artifactWith [sri sriX])) (packumentWith [("1.0.0", [])]))
                gated = (GatedSource, withArtifacts (artifactWith [sri sriY] :| [extraWheel]) (packumentWith [("1.0.0", [])]))
            (map divVersion . Set.toList . mpDivergences <$> mergePackuments [trusted, gated])
                `shouldBe` Just ["1.0.0"]

        it "the same digest under a renamed file is asymmetric, not a divergence" $ do
            -- A file renamed across the two sides shares no (file, algorithm) key, so nothing can
            -- contradict. Absence reads fail-open, as with an asymmetric algorithm.
            let trusted = (TrustedSource, withArtifacts (one (artifactWith [sri sriX])) (packumentWith [("1.0.0", [])]))
                gated = (GatedSource, withArtifacts (one (wheelWith "renamed.tgz" [sri sriY])) (packumentWith [("1.0.0", [])]))
            (mpDivergences <$> mergePackuments [trusted, gated]) `shouldBe` Just Set.empty

    describe "divergence keys on the resolved algorithm, not the raw digest tag" $ do
        -- Bucketing by the asserted algorithm, not the opaque SRI wrapper tag, closes a false
        -- positive (two algorithms over the same bytes) and a false negative (one, spelled twice).

        it "a sha256 SRI and a sha512 SRI for the same bytes are asymmetric, not a divergence" $ do
            -- A private mirror may recompute integrity as sha256 while the public copy serves
            -- sha512 over the same bytes. They share no resolved algorithm, so it is asymmetry.
            let trusted = (TrustedSource, packumentWith [("1.0.0", [unsafeHash SRI (validSha256SriOf "same")])])
                gated = (GatedSource, packumentWith [("1.0.0", [unsafeHash SRI (validSriOf "same")])])
            (mpDivergences <$> mergePackuments [trusted, gated]) `shouldBe` Just Set.empty

        it "a hex SHA-256 and an sha256 SRI that disagree are a divergence (same resolved algorithm)" $ do
            -- Hex SHA-256 on one side and an sha256 SRI on the other, with different digests. Both
            -- resolve to SHA-256, so the comparison catches the contradiction.
            let trusted = (TrustedSource, packumentWith [("1.0.0", [unsafeHash SHA256 (validSha256Of "aaa")])])
                gated = (GatedSource, packumentWith [("1.0.0", [unsafeHash SRI (validSha256SriOf "bbb")])])
                plan = mergePackuments [trusted, gated]
            (map divVersion . Set.toList . mpDivergences <$> plan) `shouldBe` Just ["1.0.0"]

    describe "canonical digest sets" $ do
        it "merges npm SHA-1 case variants beside identical admitted SRI" $ do
            let sri = sriSha512Of "same bytes"
                hex = hexSha1Of "same bytes"
                values = [hex, T.toUpper hex]
                document wire = NpmFixture.packumentValue "thing" "1.2.3" [("1.2.3", manifest wire)] [] []
                manifest wire =
                    NpmFixture.versionValue
                        (NpmFixture.versionSpec "thing" "1.2.3" "https://registry.npmjs.org/thing/-/thing-1.2.3.tgz")
                            { NpmFixture.vsIntegrity = Just sri
                            , NpmFixture.vsShasum = Just wire
                            }
            case traverse (parsePackageInfoFromValue name . document) values of
                Right [Projected trusted, Projected public] -> do
                    forM_ (zip values [trusted, public]) $ \(wire, info) -> do
                        let details = Map.elems (infoVersions info)
                            hashes = [h | version <- details, art <- toList (pkgArtifacts version), h <- artHashes art]
                        [hashValue h | h <- hashes, hashAlg h == SHA1] `shouldBe` [wire]
                        [hashValue h | h <- hashes, hashAlg h == SRI] `shouldBe` [sri]
                        map (classifyDigests Package.defaultMinIntegrity . foldMap artHashes . pkgArtifacts) details `shouldBe` [MeetsFloor]
                    let plan = mergePackuments [(TrustedSource, trusted), (GatedSource, public)]
                    (mpDivergences <$> plan) `shouldBe` Just Set.empty
                    (mpSurvivors <$> plan) `shouldBe` Just (Map.singleton "1.2.3" 0)
                other -> expectationFailure ("expected both npm projections, got " <> show other)

        forM_
            [ (SHA256, Package.hexSha256Of, Package.sriSha256Of)
            , (SHA384, Package.hexSha384Of, Package.sriSha384Of)
            , (SHA512, Package.hexSha512Of, Package.sriSha512Of)
            ]
            $ \(alg, hexOf, sriOf) -> do
                let hex bytes = unsafeHash alg (hexOf bytes)
                    upper bytes = unsafeHash alg (T.toUpper (hexOf bytes))
                    sri bytes = unsafeHash SRI (sriOf bytes)
                    -- Hold fetch scopes fixed while varying only hash representations.
                    mergeHashes left right =
                        Merge.mergePackuments
                            [ (TrustedSource, packumentWith [("1.0.0", left)] <$ syntheticSnapshot ("trusted" :: Text))
                            , (GatedSource, packumentWith [("1.0.0", right)] <$ syntheticSnapshot ("public" :: Text))
                            ]

                it ("merges equal hex bytes preserved by PyPI projection for " <> show alg) $ do
                    let projectName = mkPackageName PyPI Nothing "thing"
                        index wire =
                            object
                                [ "name" .= ("thing" :: Text)
                                , "files" .= [withFileKeys [("hashes", object [Key.fromText (renderHashAlg alg) .= wire])] (simpleFile "thing-1.2.3.tar.gz")]
                                ]
                        values = [hexOf "same bytes", T.toUpper (hexOf "same bytes")]
                    case traverse (projectSimpleIndexFromValue projectName . index) values of
                        Right [Projected trusted, Projected public] -> do
                            forM_ (zip values [trusted, public]) $ \(wire, info) ->
                                [hashValue h | details <- Map.elems (infoVersions info), art <- toList (pkgArtifacts details), h <- artHashes art]
                                    `shouldBe` [wire]
                            let plan = mergePackuments [(TrustedSource, trusted), (GatedSource, public)]
                            (mpDivergences <$> plan) `shouldBe` Just Set.empty
                            -- The trusted file is a copy of the public one, so the public row describes it.
                            (mpSurvivors <$> plan) `shouldBe` Just (Map.singleton "1.2.3" 1)
                        other -> expectationFailure ("expected both PyPI projections, got " <> show other)

                it ("agrees across hex case and SRI for " <> show alg) $
                    forM_ [upper "A", sri "A"] $ \equivalent ->
                        (mpDivergences <$> mergeHashes [hex "A"] [equivalent]) `shouldBe` Just Set.empty

                it ("collapses equivalent encodings within a " <> show alg <> " digest set") $
                    (mpDivergences <$> mergeHashes [hex "A"] [hex "A", upper "A", sri "A"])
                        `shouldBe` Just Set.empty

                it ("retains strict set equality for " <> show alg) $
                    forM_ [[sri "B"], [sri "A", sri "B"]] $ \different -> do
                        let plan = mergeHashes [hex "A", upper "A", sri "A", hex "A"] different
                        (map divVersion . Set.toList . mpDivergences <$> plan) `shouldBe` Just ["1.0.0"]
                        (map (integrityHashes . divWinning) . Set.toList . mpDivergences <$> plan)
                            `shouldBe` Just [sort [("thing.tgz", Just alg, body) | body <- [hexOf "A", T.toUpper (hexOf "A"), sriBody (sriOf "A"), hexOf "A"]]]

                it ("keeps distinct diagnostic spellings for losing " <> show alg <> " copies") $ do
                    let plan =
                            mergePackuments
                                [ (TrustedSource, packumentWith [("1.0.0", [hex "A"])])
                                , (GatedSource, packumentWith [("1.0.0", [hex "B"])])
                                , (GatedSource, packumentWith [("1.0.0", [upper "B"])])
                                ]
                    (map (integrityHashes . divLosing) . Set.toList . mpDivergences <$> plan)
                        `shouldBe` Just (sort [[("thing.tgz", Just alg, hexOf "B")], [("thing.tgz", Just alg, T.toUpper (hexOf "B"))]])

                it ("preserves serving decisions and divergence presence across " <> show alg <> " representations") $
                    hedgehog $ do
                        bytesA <- forAll (Gen.bytes (Range.linear 0 200))
                        bytesB <- forAll (Gen.bytes (Range.linear 0 200))
                        extra <- forAll Gen.bool
                        let left = [hex bytesA]
                            right = hex bytesA : [hex bytesB | extra]
                            representedLeft = [upper bytesA, sri bytesA]
                            representedRight = sri bytesA : [sri bytesB | extra]
                        original <- H.evalMaybe (mergeHashes left right)
                        represented <- H.evalMaybe (mergeHashes representedLeft representedRight)
                        mpSurvivors original === mpSurvivors represented
                        mpArtifacts original === mpArtifacts represented
                        mpDistTags original === mpDistTags represented
                        mpTime original === mpTime represented
                        Set.null (mpDivergences original) === Set.null (mpDivergences represented)

        it "retains invalid record-update text in divergence diagnostics" $ do
            let original = unsafeHash SRI sriX
                invalid = original{hashValue = "sha256-invalid"}
                trusted = (TrustedSource, packumentWith [("1.0.0", [invalid])])
                gated = (GatedSource, packumentWith [("1.0.0", [unsafeHash SHA256 sha256Def])])
            (map (integrityHashes . divWinning) . Set.toList . mpDivergences <$> mergePackuments [trusted, gated])
                `shouldBe` Just [[("thing.tgz", Just SHA256, "invalid")]]

    describe "precedence is by provenance, not input order" $ do
        -- dist-tags and time must resolve collisions by provenance (trusted wins),
        -- so the plan is identical whichever order the caller passes the upstreams.
        let trusted =
                ( TrustedSource
                , withPublishedAt tTrusted $
                    (packument [("1.0.0", sriPriv)])
                        { infoDistTags = Map.fromList [("latest", mkVersion Npm "1.0.0"), ("beta", mkVersion Npm "1.0.0")]
                        }
                )
            gated =
                ( GatedSource
                , withPublishedAt tGated $
                    (packument [("1.0.0", sriPub)])
                        { infoDistTags = Map.fromList [("latest", mkVersion Npm "1.0.0"), ("beta", mkVersion Npm "1.0.0")]
                        }
                )
            tTrusted = UTCTime (fromGregorian 2026 3 3) 0
            tGated = UTCTime (fromGregorian 2020 1 1) 0

        it "resolves identically whichever order trusted/gated is passed" $ do
            -- Every provenance-resolved decision is order-independent: survivors, tags, times, and
            -- divergences. Only the winner's 'SourceId' differs, pointing at the trusted position.
            let forward = mergePackuments [trusted, gated]
                backward = mergePackuments [gated, trusted]
            (Map.keys . mpSurvivors <$> forward) `shouldBe` (Map.keys . mpSurvivors <$> backward)
            (mpDistTags <$> forward) `shouldBe` (mpDistTags <$> backward)
            (mpTime <$> forward) `shouldBe` (mpTime <$> backward)
            (mpDivergences <$> forward) `shouldBe` (mpDivergences <$> backward)

        it "a non-latest tag resolves to the trusted target regardless of order" $ do
            -- Both sources tag 'beta' at 1.0.0, with different integrity behind that key.
            let forward = winnerOf "1.0.0" =<< mergePackuments [trusted, gated]
                backward = winnerOf "1.0.0" =<< mergePackuments [gated, trusted]
            -- trusted is index 0 forward and index 1 backward. Both must name trusted.
            forward `shouldBe` Just 0
            backward `shouldBe` Just 1

        it "time resolves to the trusted source's instant regardless of order" $ do
            (Map.lookup "1.0.0" . mpTime =<< mergePackuments [trusted, gated])
                `shouldBe` Just tTrusted
            (Map.lookup "1.0.0" . mpTime =<< mergePackuments [gated, trusted])
                `shouldBe` Just tTrusted

    describe "a version's served time comes from the source that won its manifest" $ do
        -- The served publish time comes off the SAME winning candidate that supplies the
        -- manifest, so no other source can stamp those bytes.
        it "does not borrow a losing source's time for a winning manifest (no false time)" $ do
            -- Trusted wins 1.0.0's manifest but knows no publish time for it, and the
            -- gated copy carries a date. The served time must not be that gated date.
            let trustedNoTime =
                    ( TrustedSource
                    , (packument [("1.0.0", sriPriv)]){infoVersions = noTime (infoVersions (packument [("1.0.0", sriPriv)]))}
                    )
                gatedDated = (GatedSource, withPublishedAt tGated (packument [("1.0.0", sriPub)]))
                tGated = UTCTime (fromGregorian 2019 9 9) 0
                noTime = Map.map (\d -> d{pkgPublishedAt = Nothing})
            (Map.lookup "1.0.0" . mpTime =<< mergePackuments [trustedNoTime, gatedDated])
                `shouldBe` Nothing
            (Map.lookup "1.0.0" . mpTime =<< mergePackuments [gatedDated, trustedNoTime])
                `shouldBe` Nothing

        it "serves the winning manifest's own time when it has one (not the loser's)" $ do
            -- Both sources carry a date. Trusted wins the manifest, so the plan serves its date.
            let tWin = UTCTime (fromGregorian 2026 4 4) 0
                tLose = UTCTime (fromGregorian 2018 2 2) 0
                trustedDated = (TrustedSource, withPublishedAt tWin (packument [("1.0.0", sriPriv)]))
                gatedDated = (GatedSource, withPublishedAt tLose (packument [("1.0.0", sriPub)]))
            (Map.lookup "1.0.0" . mpTime =<< mergePackuments [trustedDated, gatedDated])
                `shouldBe` Just tWin
            (Map.lookup "1.0.0" . mpTime =<< mergePackuments [gatedDated, trustedDated])
                `shouldBe` Just tWin

    describe "latest via the shared selector" $ do
        -- 'Ecluse.Core.Version.selectLatest' resolves latest and has its own exhaustive spec.
        -- These cases pin the chosen input: the public tag, or the private one where no public source contributed.
        it "keeps the public latest when its target survives (no promotion)" $ do
            -- The public source holds latest at the older 1.0.0 on purpose, and that version
            -- survives, so the tag stays there though 2.0.0 is also in the union.
            let trusted =
                    ( TrustedSource
                    , latestAt "2.0.0" (packument [("2.0.0", sriAaa)])
                    )
                gated =
                    ( GatedSource
                    , latestAt "1.0.0" (packument [("1.0.0", sriBbb), ("2.0.0", sriAaa)])
                    )
            (latestKey =<< mergePackuments [trusted, gated]) `shouldBe` Just "1.0.0"

        it "takes the public latest over the private tag when both survive" $ do
            -- The mirror's stored tag names 1.0.0 while the public registry has moved on to the
            -- admitted 2.0.0. The served tag follows the public registry.
            let trusted =
                    ( TrustedSource
                    , latestAt "1.0.0" (packument [("1.0.0", sriAaa)])
                    )
                gated =
                    ( GatedSource
                    , latestAt "2.0.0" (packument [("2.0.0", sriBbb)])
                    )
            (latestKey =<< mergePackuments [trusted, gated]) `shouldBe` Just "2.0.0"

        it "repoints past a public latest naming a version the input never carried" $ do
            -- The serve path prunes a held-back target before the merge, so this shape reaches
            -- the merge only from an unpruned caller. The private tag still does not stand in.
            let trusted =
                    ( TrustedSource
                    , latestAt "1.0.0" (packument [("1.0.0", sriAaa)])
                    )
                gated =
                    ( GatedSource
                    , latestAt "9.9.9" (packument [("2.0.0", sriBbb), ("3.0.0", sriCcc)])
                    )
            (latestKey =<< mergePackuments [trusted, gated]) `shouldBe` Just "3.0.0"

        it "keeps the private latest when no public source contributed" $ do
            -- A first-party name, or a public outage served from the store. The team published
            -- 2.0.0 under another tag, so the private tag still names 1.0.0 and it stands.
            let trusted =
                    ( TrustedSource
                    , latestAt "1.0.0" (packument [("1.0.0", sriAaa), ("2.0.0", sriBbb)])
                    )
            (latestKey =<< mergePackuments [trusted]) `shouldBe` Just "1.0.0"

        it "projects over the survivors when a lone private latest names no survivor" $ do
            let trusted =
                    ( TrustedSource
                    , latestAt "9.9.9" (packument [("1.0.0", sriAaa), ("2.0.0", sriBbb)])
                    )
            (latestKey =<< mergePackuments [trusted]) `shouldBe` Just "2.0.0"

        it "projects over the survivors when the public source carried no latest" $ do
            -- The production shape of a held-back tag: the serve path strips it before the merge,
            -- so the gated contribution offers no latest and the private tag does not stand in.
            let trusted =
                    ( TrustedSource
                    , latestAt "1.0.0" (packument [("1.0.0", sriAaa)])
                    )
                gatedUntagged =
                    (GatedSource, (packument [("3.0.0", sriCcc)]){infoDistTags = Map.empty})
            (latestKey =<< mergePackuments [trusted, gatedUntagged]) `shouldBe` Just "3.0.0"

        it "repoints to the highest stable survivor over a prerelease when chosen is gone" $ do
            -- The chosen latest (5.0.0) was denied or absent. Among the survivors, a
            -- stable release wins over a higher prerelease.
            let info =
                    latestAt "5.0.0" (packument [("2.0.0", sriAaa), ("3.0.0-rc.1", sriBbb)])
            (latestKey =<< mergePackuments [(GatedSource, info)]) `shouldBe` Just "2.0.0"

        it "falls back to a surviving prerelease when no stable survivor exists" $ do
            -- No stable survives and the public tag is gone, so the repoint takes the greatest
            -- surviving prerelease, over the private tag's lower one.
            let trusted =
                    ( TrustedSource
                    , latestAt "3.0.0-beta" (packument [("3.0.0-beta", sriBbb)])
                    )
                gated =
                    ( GatedSource
                    , latestAt "5.0.0" (packument [("3.0.0-rc.1", sriAaa), ("3.0.0-beta", sriBbb)])
                    )
            (latestKey =<< mergePackuments [trusted, gated]) `shouldBe` Just "3.0.0-rc.1"

    describe "properties" $ do
        it "the survivors are exactly the union of every source's keys" $
            hedgehog $ do
                sources <- forAll genSources
                plan <- H.evalMaybe (mergePackuments sources)
                let expected = sort (nub (concatMap (Map.keys . infoVersions . snd) sources))
                survivorKeys plan === expected

        it "every surviving dist-tag target is a surviving version key" $
            hedgehog $ do
                sources <- forAll genSources
                plan <- H.evalMaybe (mergePackuments sources)
                let keys = Map.keys (mpSurvivors plan)
                    targets = map renderVersion (Map.elems (mpDistTags plan))
                H.assert (all (`elem` keys) targets)

        it "latest, when present, is a surviving key" $
            hedgehog $ do
                sources <- forAll genSources
                plan <- H.evalMaybe (mergePackuments sources)
                case latestKey plan of
                    Nothing -> H.success
                    Just k -> H.assert (k `elem` Map.keys (mpSurvivors plan))

        it "time keys are a subset of the survivors" $
            hedgehog $ do
                sources <- forAll genSources
                plan <- H.evalMaybe (mergePackuments sources)
                let keys = Map.keys (mpSurvivors plan)
                H.assert (all (`elem` keys) (Map.keys (mpTime plan)))

        -- Fewer tests let "a version two sources carry" fall under its bar by chance.
        modifyMaxSuccess (const 200) . it "the render's fields equal a strict copy built from each version's winning copy" $
            hedgehog $ do
                sources <- forAll genRenderedSources
                plan <- H.evalMaybe (mergePackuments sources)
                let copies = rankedCopies sources
                    targets = concatMap (Map.elems . infoDistTags . snd) sources
                H.cover 20 "a version two sources carry" (any ((> 1) . length) copies)
                H.cover 30 "a copy with no publish time" (any (any (isNothing . pkgPublishedAt . snd)) copies)
                H.cover 10 "a tag aimed at an absent version" (any (\v -> Map.notMember (renderVersion v) copies) targets)
                H.cover 10 "a public latest" (any (\(prov, info) -> prov == GatedSource && Map.member "latest" (infoDistTags info)) sources)
                renderFields plan === referenceRenderFields sources

        it "a single input is the identity over the plan" $
            hedgehog $ do
                src@(_, info) <- forAll genSource
                plan <- H.evalMaybe (mergePackuments [src])
                Map.keys (mpSurvivors plan) === Map.keys (infoVersions info)
                nub (Map.elems (mpSurvivors plan)) === ([0 | not (Map.null (infoVersions info))])
                -- Every test version carries a folded publish time, so the reconstructed
                -- served @time@ keys are exactly the surviving version keys.
                Map.keys (mpTime plan) === Map.keys (infoVersions info)
                mpDivergences plan === Set.empty

        it "the surviving set and time union are order-independent" $
            hedgehog $ do
                -- Disjoint sources never collide, so the survivor set and time union are a pure
                -- set operation any permutation reproduces. A permutation relabels 'SourceId'.
                sources <- forAll genDisjointSources
                perm <- forAll (Gen.shuffle sources)
                a <- H.evalMaybe (mergePackuments sources)
                b <- H.evalMaybe (mergePackuments perm)
                Map.keys (mpSurvivors a) === Map.keys (mpSurvivors b)
                mpTime a === mpTime b

        it "the private copy wins the tiebreak regardless of source order" $
            hedgehog $ do
                ver <- forAll genVersionStr
                privDigest <- forAll genDigest
                pubDigest <- forAll (Gen.filter (/= privDigest) genDigest)
                let trusted = (TrustedSource, packument [(ver, privDigest)])
                    gated = (GatedSource, packument [(ver, pubDigest)])
                -- trusted at index 0 forward and index 1 backward. The survivor must
                -- name the trusted source either way.
                forward <- H.evalMaybe (winnerOf ver =<< mergePackuments [trusted, gated])
                backward <- H.evalMaybe (winnerOf ver =<< mergePackuments [gated, trusted])
                forward === 0
                backward === 1

        it "a divergence is detected iff a shared version's integrity differs" $
            hedgehog $ do
                ver <- forAll genVersionStr
                d1 <- forAll genDigest
                d2 <- forAll genDigest
                let trusted = (TrustedSource, packument [(ver, d1)])
                    gated = (GatedSource, packument [(ver, d2)])
                plan <- H.evalMaybe (mergePackuments [trusted, gated])
                let diverged = not (Set.null (mpDivergences plan))
                diverged === (d1 /= d2)

        it "an extra SHA-1 on one copy never diverges while the shared SRI agrees" $
            hedgehog $ do
                -- The asymmetric-digest invariant: whatever legacy SHA-1 one mirror adds, two
                -- copies that agree on the shared SRI are the same bytes and never diverge.
                ver <- forAll genVersionStr
                sri <- forAll genDigest
                extra <- forAll genSha1
                let trusted = (TrustedSource, packumentWith [(ver, [unsafeHash SRI sri, unsafeHash SHA1 extra])])
                    gated = (GatedSource, packumentWith [(ver, [unsafeHash SRI sri])])
                plan <- H.evalMaybe (mergePackuments [trusted, gated])
                mpDivergences plan === Set.empty

        modifyMaxSuccess (const 1000) $
            it "the divergence set is that of the fingerprint and contradiction tests alone" $
                hedgehog $ do
                    sources <- forAll genContestedSources
                    plan <- H.evalMaybe (mergePackuments sources)
                    let copies = copiesByVersion sources
                        files = [art | (_, info) <- sources, details <- Map.elems (infoVersions info), art <- toList (pkgArtifacts details)]
                        seen p = any p (relations sources)
                        agreeing r = not (relFingerprintsDiffer r) && not (relContradicts r)
                    H.cover 40 "copies spelled alike" (seen relSpelledAlike)
                    H.cover 10 "the same digests listed in another order" (seen (\r -> agreeing r && not (relSpelledAlike r)))
                    H.cover 20 "agreeing digests behind different fingerprints" (seen (\r -> relFingerprintsDiffer r && not (relContradicts r)))
                    H.cover 20 "agreeing digests across differing file sets" (seen (\r -> relFileSetsDiffer r && not (relContradicts r)))
                    H.cover 15 "a divergence" (seen (\r -> relFingerprintsDiffer r && relContradicts r))
                    H.cover 3 "contradicting digests behind one fingerprint" (seen (\r -> not (relFingerprintsDiffer r) && relContradicts r))
                    H.cover 30 "a version one source alone carries" (any (null . NE.tail) copies)
                    H.cover 5 "three copies of one version" (any ((> 2) . length) copies)
                    H.cover 15 "a source with no versions" (any (Map.null . infoVersions . snd) sources)
                    H.cover 60 "a file with no digests" (any (null . artHashes) files)
                    divergenceFacts plan === referenceDivergences sources

    describe "the merge accumulator is a lawful Monoid" $ do
        -- The 'Merge' accumulator is associative and has an identity, but it is not commutative,
        -- because the 'SourceId' tiebreak is positional.
        it "is associative: (a <> b) <> c === a <> (b <> c)" $
            hedgehog $ do
                a <- forAll genMerge
                b <- forAll genMerge
                c <- forAll genMerge
                (a <> b) <> c === a <> (b <> c)

        it "has mempty as a left identity: mempty <> a === a" $
            hedgehog $ do
                a <- forAll genMerge
                let emptyMerge = mempty
                emptyMerge <> a === a

        it "has mempty as a right identity: a <> mempty === a" $
            hedgehog $ do
                a <- forAll genMerge
                let emptyMerge = mempty
                a <> emptyMerge === a

        it "is intentionally NOT commutative (SourceId labels are positional)" $ do
            -- 'SourceId' must name the input's position so the serve layer can index back to a
            -- raw Value. Swapping operands swaps the labels while the decision stays the same.
            let trusted = contribute TrustedSource (packument [("1.0.0", sriPriv)])
                gated = contribute GatedSource (packument [("1.0.0", sriPub)])
                forward = planFrom (trusted <> gated)
                backward = planFrom (gated <> trusted)
            -- Same decision (trusted wins) but opposite positional labels, so the two plans and the two
            -- accumulators are not equal.
            (trusted <> gated == gated <> trusted) `shouldBe` False
            (winnerOf "1.0.0" =<< forward) `shouldBe` Just 0
            (winnerOf "1.0.0" =<< backward) `shouldBe` Just 1

        it "the public latest is stable under regrouping the fold" $ do
            -- The public tag folds like every other ranked contribution, so regrouping the
            -- associative fold cannot move the served latest.
            let t = contribute TrustedSource (latestAt "1.0.0" (packument [("1.0.0", sriPriv)]))
                g1 = contribute GatedSource (latestAt "2.0.0" (packument [("2.0.0", sriG1)]))
                g2 = contribute GatedSource (packument [("3.0.0", sriG2)])
            (latestKey =<< planFrom ((t <> g1) <> g2)) `shouldBe` Just "2.0.0"
            (latestKey =<< planFrom (t <> (g1 <> g2))) `shouldBe` Just "2.0.0"

        it "mergePackuments is planFrom . foldMap contribute" $
            hedgehog $ do
                sources <- forAll (Gen.list (Range.linear 0 5) genSource)
                mergePackuments sources === planFrom (foldMap (uncurry contribute) sources)

        it "mergePackuments equals the accumulator regrouped at any source over contested copies" $
            hedgehog $ do
                sources <- forAll genContestedSources
                (left, right) <- forAll (flip splitAt sources <$> Gen.int (Range.linear 0 (length sources)))
                let folded = foldMap (uncurry contribute)
                mergePackuments sources === planFrom (folded left <> folded right)

    describe "the laws do not erode the trust hierarchy" $ do
        it "the trust order IS the hierarchy: TrustedSource < GatedSource (keystone -- do not reorder)" $
            -- Not a trivial Ord check: "smallest wins" in 'Set.findMin' and 'keepBetter' is what
            -- gives the private upstream its authority. Reorder these and a tampered copy wins.
            compare TrustedSource GatedSource `shouldBe` LT

        it "the merged set is the mixed-provenance union trusted ∪ filtered(public)" $ do
            -- Versions unique to each upstream are all present. The trust split does
            -- not drop a side, it unions them.
            let trusted = (TrustedSource, packument [("1.0.0", sriLowA), ("1.1.0", sriLowB)])
                gated = (GatedSource, packument [("2.0.0", sriLowC), ("1.1.0", sriLowB)])
            (survivorKeys <$> mergePackuments [trusted, gated])
                `shouldBe` Just ["1.0.0", "1.1.0", "2.0.0"]

        it "a 3+-copy collision fans the winner out against each distinct loser" $ do
            -- Three copies of one key with three distinct fingerprints, one trusted and two
            -- gated. The winner is recorded against each distinct loser exactly once.
            let t = (TrustedSource, packument [("1.0.0", sriT)]) -- index 0, wins
                g1 = (GatedSource, packument [("1.0.0", sriG1)]) -- index 1
                g2 = (GatedSource, packument [("1.0.0", sriG2)]) -- index 2
                plan = mergePackuments [t, g1, g2]
            (winnerOf "1.0.0" =<< plan) `shouldBe` Just 0
            let expected =
                    Set.fromList
                        [ ("1.0.0", [sriPair sriT], [sriPair sriG1])
                        , ("1.0.0", [sriPair sriT], [sriPair sriG2])
                        ]
            (divergenceFacts <$> plan) `shouldBe` Just expected

        it "a 3+-copy collision's divergences are associativity-stable (regroup the fold)" $ do
            -- A pairwise winner-versus-loser fold would break this: regrouping would change the
            -- pairs.
            let t = contribute TrustedSource (packument [("1.0.0", sriT)])
                g1 = contribute GatedSource (packument [("1.0.0", sriG1)])
                g2 = contribute GatedSource (packument [("1.0.0", sriG2)])
                left = planFrom ((t <> g1) <> g2)
                right = planFrom (t <> (g1 <> g2))
            (mpDivergences <$> left) `shouldBe` (mpDivergences <$> right)

        it "dist-tags: latest from the public source, every other tag by provenance" $ do
            -- 'beta' survives at the trusted source's target, 'next' drops because its target
            -- 9.9.9 is absent from the union, and only latest leaves the trust order.
            let trusted =
                    ( TrustedSource
                    , (packument [("1.0.0", sriLowA)])
                        { infoDistTags =
                            Map.fromList
                                [ ("latest", mkVersion Npm "1.0.0")
                                , ("beta", mkVersion Npm "1.0.0")
                                , ("next", mkVersion Npm "9.9.9")
                                ]
                        }
                    )
                gated =
                    ( GatedSource
                    , (packument [("2.0.0", sriLowB)])
                        { infoDistTags =
                            Map.fromList
                                [ ("latest", mkVersion Npm "2.0.0")
                                , ("beta", mkVersion Npm "2.0.0")
                                ]
                        }
                    )
                plan = mergePackuments [gated, trusted]
            (latestKey =<< plan) `shouldBe` Just "2.0.0"
            (Map.lookup "beta" . mpDistTags <$> plan) `shouldBe` Just (Just (mkVersion Npm "1.0.0"))
            (sort . Map.keys . mpDistTags <$> plan) `shouldBe` Just ["beta", "latest"]

        it "the always-invariant decisions survive any permutation of any inputs" $
            hedgehog $ do
                -- 'genSources' collides keys freely, same-provenance included, so only the key set
                -- and the winning provenance are order-independent. 'SourceId' labels move.
                sources <- forAll genSources
                perm <- forAll (Gen.shuffle sources)
                base <- H.evalMaybe (mergePackuments sources)
                shuffled <- H.evalMaybe (mergePackuments perm)
                sort (Map.keys (mpSurvivors base)) === sort (Map.keys (mpSurvivors shuffled))
                winnerProvenances sources base === winnerProvenances perm shuffled

        it "every decision is order-independent in the npm (1 trusted, 1 gated) topology" $
            hedgehog $ do
                -- The architecture's topology is exactly one trusted and one gated upstream, so
                -- every collision is cross-provenance and every decision is order-independent.
                trusted <- forAll (snd <$> genSource)
                gated <- forAll (snd <$> genSource)
                let fwd = [(TrustedSource, trusted), (GatedSource, gated)]
                    bwd = [(GatedSource, gated), (TrustedSource, trusted)]
                forward <- H.evalMaybe (mergePackuments fwd)
                backward <- H.evalMaybe (mergePackuments bwd)
                sort (Map.keys (mpSurvivors forward)) === sort (Map.keys (mpSurvivors backward))
                winnerProvenances fwd forward === winnerProvenances bwd backward
                mpDivergences forward === mpDivergences backward
                mpDistTags forward === mpDistTags backward
                mpTime forward === mpTime backward

        it "within one provenance, the divergence winner is positional (documented boundary)" $ do
            -- A same-provenance tie falls to the lower 'SourceId'. Collisions always cross
            -- provenance in the npm topology, so this is the order-independence boundary.
            let a = (GatedSource, packument [("1.0.0", sriCapA)]) -- earlier wins
                b = (GatedSource, packument [("1.0.0", sriCapB)])
                forward = Set.toList . mpDivergences <$> mergePackuments [a, b]
                backward = Set.toList . mpDivergences <$> mergePackuments [b, a]
            (map (integrityHashes . divWinning) <$> forward) `shouldBe` Just [[sriPair sriCapA]]
            (map (integrityHashes . divWinning) <$> backward) `shouldBe` Just [[sriPair sriCapB]]

{- | Sources with pairwise-disjoint version keys, so the merge is a pure set union
with no collisions: the regime in which order cannot matter at all.
-}
genDisjointSources :: Gen [(Provenance, PackageInfo)]
genDisjointSources = do
    n <- Gen.int (Range.linear 1 4)
    pure [oneSource i | i <- [1 .. n]]
  where
    -- Source @i@ owns the single version @i.0.0@, so no two sources share a key.
    oneSource i =
        let ver = show (i :: Int) <> ".0.0"
         in (if even i then TrustedSource else GatedSource, packument [(ver, validSriOf ver)])
