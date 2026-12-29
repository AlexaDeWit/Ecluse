-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | How one public read becomes availability evidence for the Dredger.
Only a document the registry served carries a flag. Every failure leaves the flag unread.
-}
module Ecluse.Core.Registry.Sweep.UpstreamSpec (spec) where

import Data.Aeson (Value (Null))
import Data.Map.Strict qualified as Map
import Data.Time (NominalDiffTime, UTCTime (UTCTime), addUTCTime, fromGregorian)
import Test.Hspec
import UnliftIO.Exception (throwIO, tryAny)

import Ecluse.Core.Ecosystem (Ecosystem (RubyGems))
import Ecluse.Core.Fault (RetryAfter (RetryAfter))
import Ecluse.Core.Package (Availability (Available, Yanked), InvalidEntryKind (InvalidVersionManifest, UnsupportedArtifact), PackageDetails (pkgAvailability), PackageInfo (infoInvalidEntries, infoVersions), PackageName, mkInvalidEntry, mkPackageName, pkgEcosystem, renderPackageName)
import Ecluse.Core.Registry (FetchFault (FetchCooldown))
import Ecluse.Core.Registry.Metadata (Manifest (manifestInfo), MetadataError (..))
import Ecluse.Core.Registry.Sweep.Upstream (UpstreamEvidence (UpstreamEvidence, ueOpen), UpstreamFacts (..), UpstreamWalk (uwCompleted, uwOutpaces, uwRead, uwSettled, uwUnread, uwVisits), YankList, documentEvidence, recheckedEvery, refusalWaitPerWalk, unanswered, upstreamAvailability, upstreamFacts, yankListEvidence)
import Ecluse.Core.Rules.Types (Fact (Known, Unread))
import Ecluse.Core.Version (mkVersion)
import Ecluse.Test.Package (leftPadName, npmVersion, sampleManifest, unscopedNpm)
import Ecluse.Test.Support (TestContractEscape (TestContractEscape))
import Ecluse.Test.Sweep (walkAnswering)

spec :: Spec
spec = do
    describe "upstreamFacts" $ do
        it "takes a served document as current evidence" $
            case upstreamFacts (Right yankedManifest) of
                UpstreamCurrent _ -> pass
                other -> expectationFailure ("expected current evidence, got " <> describeFacts other)

        it "takes a 404 as absence, never as a yank" $
            case upstreamFacts (Left MetadataAbsent) of
                UpstreamAbsent -> pass
                other -> expectationFailure ("expected absence, got " <> describeFacts other)

        for_ [MetadataHttpFailure 503 Nothing, MetadataAuthorisationFailure 403, MetadataUndecodable, MetadataFetch (FetchCooldown (RetryAfter 30)), MetadataNameMismatch "other"] $ \failure ->
            it ("takes " <> show failure <> " as an unread answer") $
                case upstreamFacts (Left failure) of
                    UpstreamUnread _ -> pass
                    other -> expectationFailure ("expected an unread answer, got " <> describeFacts other)

    describe "upstreamAvailability" $ do
        it "reads the flag the registry serves for the version" $
            upstreamAvailability (UpstreamCurrent (manifestInfo yankedManifest)) (npmVersion "1.0.0") `shouldBe` Known Yanked

        it "reads an available flag as a known fact, so the yank deny can decline" $
            upstreamAvailability (UpstreamCurrent (manifestInfo (sampleManifest leftPadName [npmVersion "1.0.0"]))) (npmVersion "1.0.0") `shouldBe` Known Available

        it "leaves a version the registry no longer lists unread" $
            upstreamAvailability (UpstreamCurrent (manifestInfo yankedManifest)) (npmVersion "2.0.0") `shouldBe` Unread

        for_ [UpstreamAbsent, UpstreamSilent, UpstreamUnasked, UpstreamUnread "connection reset"] $ \facts ->
            it ("leaves every version unread after " <> describeFacts facts) $
                upstreamAvailability facts (npmVersion "1.0.0") `shouldBe` Unread

    refusalSpec
    yankListSpec
    recheckSpec
  where
    yankedManifest =
        let manifest = sampleManifest leftPadName [npmVersion "1.0.0"]
            info = manifestInfo manifest
         in manifest{manifestInfo = info{infoVersions = fmap (\details -> details{pkgAvailability = Yanked}) (infoVersions info)}}

-- A public registry that answers from a script, one answer per request, and records what it was asked.
scripted :: [Either MetadataError a] -> IO (Text -> IO (Either MetadataError a), IO [Text])
scripted answers = do
    left <- newIORef answers
    asked <- newIORef []
    let answer label = do
            modifyIORef' asked (label :)
            readIORef left >>= \case
                [] -> pure (Left MetadataUndecodable)
                next : rest -> next <$ writeIORef left rest
    pure (answer, reverse <$> readIORef asked)

cooling :: Int -> Either MetadataError a
cooling = Left . MetadataFetch . FetchCooldown . RetryAfter

served :: PackageName -> [Text] -> Either MetadataError Manifest
served name = Right . sampleManifest name . map (mkVersion (pkgEcosystem name))

-- A refusal costs the walk time, bounded per walk, and never the flags of the names behind it.
refusalSpec :: Spec
refusalSpec = describe "a public registry that refuses" $ do
    it "waits out one refusal and asks for the same package again" $ do
        (facts, waits, asked) <- reading [cooling 60, served leftPadName ["1.0.0"], served leftPadName ["1.0.0"]] 2
        facts `shouldBe` ["current evidence", "current evidence"]
        waits `shouldBe` [60]
        asked `shouldBe` 3

    it "stops asking after two refusals running, and warns once" $ do
        (facts, waits, asked) <- reading [cooling 60, cooling 60] 3
        facts `shouldBe` ["an unread answer (the public registry kept refusing, so this cycle asks it nothing further)", "no question", "no question"]
        waits `shouldBe` [60]
        asked `shouldBe` 2

    it "waits again for a later refusal while the walk's allowance lasts" $ do
        (facts, waits, _) <- reading [cooling 400, served leftPadName [], cooling 200, served leftPadName [], cooling 1] 3
        facts `shouldBe` ["current evidence", "current evidence", "an unread answer (the public registry kept refusing, so this cycle asks it nothing further)"]
        waits `shouldBe` [400, 200]

    it "never waits past the walk's allowance" $ do
        (_, waits, asked) <- reading [cooling (refusalWaitPerWalk + 1)] 2
        waits `shouldBe` []
        asked `shouldBe` 1

    it "starts each walk with a full allowance" $ do
        (answer, _) <- scripted [cooling 60, cooling 60, served leftPadName ["1.0.0"]]
        let evidence = documentEvidence (const pass) (const (answer "document"))
        walks <- replicateM 2 (ueOpen evidence >>= \walk -> uwRead walk leftPadName)
        map describeFacts walks `shouldBe` ["an unread answer (the public registry kept refusing, so this cycle asks it nothing further)", "current evidence"]

    it "never waits for a failure that is not a refusal" $ do
        (facts, waits, _) <- reading [Left (MetadataHttpFailure 503 (Just (RetryAfter 30))), served leftPadName []] 2
        facts `shouldBe` ["an unread answer (the public registry answered HTTP 503)", "current evidence"]
        waits `shouldBe` []
  where
    reading answers names = do
        (answer, asked) <- scripted answers
        waits <- newIORef []
        walk <- ueOpen (documentEvidence (\seconds -> modifyIORef' waits (seconds :)) (const (answer "document")))
        facts <- replicateM names (uwRead walk leftPadName)
        (map describeFacts facts,,) . reverse <$> readIORef waits <*> (length <$> asked)

-- A registry that drops a yanked version from its document states the yank in a list of its own.
yankListSpec :: Spec
yankListSpec = describe "a registry's own list of yanks" $ do
    it "visits and reads only the packages the list names" $ do
        (walk, asked) <- opened [Right yanks] [served rake ["13.0.6"]]
        map (uwVisits walk) [rake, rack] `shouldBe` [True, False]
        facts <- traverse (uwRead walk) [rake, rack]
        map describeFacts facts `shouldBe` ["yanks of [\"13.0.5\"]", "silence"]
        asked `shouldReturn` ["list", "rake"]

    it "takes a listed version as yanked only once the current document drops it" $ do
        -- 13.0.4 lost one platform's file, and its document still offers another.
        (walk, _) <- opened [Right (Map.singleton rake (fromList ["13.0.4", "13.0.5"]))] [served rake ["13.0.4", "13.0.6"]]
        facts <- uwRead walk rake
        map (upstreamAvailability facts . mkVersion RubyGems) ["13.0.4", "13.0.5", "13.0.6"] `shouldBe` [Unread, Known Yanked, Unread]

    it "never takes a version missing from the document as yanked without the list" $ do
        (walk, _) <- opened [Right yanks] [served rake []]
        facts <- uwRead walk rake
        upstreamAvailability facts (mkVersion RubyGems "12.0.0") `shouldBe` Unread

    it "confirms no yank from a document holding an entry it could not read" $ do
        let unreadable = sampleManifest rake []
            damaged = unreadable{manifestInfo = (manifestInfo unreadable){infoInvalidEntries = [mkInvalidEntry InvalidVersionManifest "row" Null "unsupported platform"]}}
        (walk, _) <- opened [Right yanks] [Right damaged]
        facts <- uwRead walk rake
        upstreamAvailability facts (mkVersion RubyGems "13.0.5") `shouldBe` Unread

    it "confirms the yanks beside an unsupported artifact, but not of the version that artifact offers" $ do
        let supported = sampleManifest rake [mkVersion RubyGems "13.0.6"]
            partly = supported{manifestInfo = (manifestInfo supported){infoInvalidEntries = [mkInvalidEntry UnsupportedArtifact "13.0.4" Null "unsupported platform"]}}
        (walk, _) <- opened [Right (Map.singleton rake (fromList ["13.0.4", "13.0.5"]))] [Right partly]
        facts <- uwRead walk rake
        map (upstreamAvailability facts . mkVersion RubyGems) ["13.0.4", "13.0.5", "13.0.6"] `shouldBe` [Unread, Known Yanked, Unread]

    for_ [Left MetadataAbsent, Left (MetadataHttpFailure 503 Nothing)] $ \failure ->
        it ("confirms no yank when the document answers " <> show (void failure)) $ do
            (walk, _) <- opened [Right yanks] [failure]
            facts <- uwRead walk rake
            upstreamAvailability facts (mkVersion RubyGems "13.0.5") `shouldBe` Unread

    it "gives no evidence when the list cannot be read, and says why" $ do
        (walk, asked) <- opened [Left (MetadataHttpFailure 503 Nothing)] []
        uwUnread walk `shouldBe` Just "the public registry answered HTTP 503"
        uwVisits walk rake `shouldBe` False
        describeFacts <$> uwRead walk rake `shouldReturn` "silence"
        asked `shouldReturn` ["list"]
  where
    rake = mkPackageName RubyGems Nothing "rake"
    rack = mkPackageName RubyGems Nothing "rack"
    yanks = Map.singleton rake (fromList ["13.0.5"]) :: YankList
    opened lists documents = do
        (list, askedList) <- scripted lists
        (document, askedDocuments) <- scripted documents
        walk <- ueOpen (yankListEvidence (const pass) (list "list") (document . renderPackageName))
        pure (walk, (<>) <$> askedList <*> askedDocuments)

-- One document per stored package is too much to read every cycle, so a mount rereads them on an interval.
recheckSpec :: Spec
recheckSpec = describe "a recheck on an interval" $ do
    it "asks about every name once the interval has passed, and about none before it" $ do
        walkAt <- rechecking (const (pure UpstreamAbsent))
        visited <- forM [0, 3600, 86399, 86400] (walkAt >=> fullWalk)
        visited `shouldBe` [["left-pad", "lodash"], [], [], ["left-pad", "lodash"]]

    it "says nothing about a name another rule visits while no recheck is due" $ do
        walkAt <- rechecking (const (pure UpstreamAbsent))
        void (walkAt 0 >>= fullWalk)
        walk <- walkAt 3600
        describeFacts <$> uwRead walk leftPadName `shouldReturn` "silence"

    it "asks again next cycle about a name the registry left unanswered, until it answers" $ do
        answers <- newIORef [UpstreamUnread "connection reset", UpstreamUnasked, UpstreamAbsent]
        walkAt <- rechecking $ \name ->
            if name == leftPadName then atomicModifyIORef' answers (\case next : rest -> (rest, next); [] -> ([], UpstreamAbsent)) else pure UpstreamAbsent
        visited <- forM [0, 3600, 7200, 10800] (walkAt >=> fullWalk)
        visited `shouldBe` [["left-pad", "lodash"], ["left-pad"], ["left-pad"], []]

    it "asks again next cycle about a name whose read threw" $ do
        throwing <- newIORef True
        walkAt <- rechecking $ \_ -> do
            throws <- readIORef throwing
            if throws then throwIO (TestContractEscape "the reader threw") else pure UpstreamAbsent
        first' <- walkAt 0
        void (tryAny (uwRead first' leftPadName))
        writeIORef throwing False
        settling first' (unscopedNpm "lodash")
        uwCompleted first'
        (walkAt 3600 >>= fullWalk) `shouldReturn` ["left-pad"]

    it "visits a name again until a walk settles it" $ do
        walkAt <- rechecking (const (pure UpstreamAbsent))
        first' <- walkAt 0
        void (uwRead first' leftPadName)
        settling first' (unscopedNpm "lodash")
        uwCompleted first'
        visited <- forM [3600, 7200] (walkAt >=> fullWalk)
        visited `shouldBe` [["left-pad"], []]

    it "continues a recheck that halted, without asking again about the names it settled" $ do
        walkAt <- rechecking (const (pure UpstreamAbsent))
        halted <- walkAt 0
        settling halted leftPadName
        visited <- forM [3600, 7200] (walkAt >=> fullWalk)
        visited `shouldBe` [["lodash"], []]

    it "starts over once the interval has passed, though the last recheck never finished" $ do
        walkAt <- rechecking (const (pure UpstreamAbsent))
        halted <- walkAt 0
        settling halted leftPadName
        (walkAt 86400 >>= fullWalk) `shouldReturn` ["left-pad", "lodash"]

    it "treats a clock set back as a recheck due" $ do
        walkAt <- rechecking (const (pure UpstreamAbsent))
        void (walkAt 86400 >>= fullWalk)
        (walkAt 0 >>= fullWalk) `shouldReturn` ["left-pad", "lodash"]

    it "outpaces the last cycle's measure only where a small cycle came before a recheck" $ do
        walkAt <- rechecking (const (pure UpstreamAbsent))
        outpaced <- forM [0, 86400, 90000, 172800] $ \at -> do
            walk <- walkAt at
            uwOutpaces walk <$ fullWalk walk
        outpaced `shouldBe` [False, False, False, True]
  where
    names = [leftPadName, unscopedNpm "lodash"]
    -- Evidence rechecked daily, opened at a given number of seconds past a fixed start.
    rechecking :: (PackageName -> IO UpstreamFacts) -> IO (NominalDiffTime -> IO UpstreamWalk)
    rechecking answer = do
        clock <- newIORef start
        evidence <- recheckedEvery 86400 (readIORef clock) (UpstreamEvidence (pure (walkAnswering answer)))
        pure (\at -> writeIORef clock (addUTCTime at start) >> ueOpen evidence)
    start = UTCTime (fromGregorian 2026 12 1) 0
    -- What a cycle does with a name whose stored copies need no deletion.
    settling walk name = uwRead walk name >>= \facts -> unless (unanswered facts) (uwSettled walk name)
    -- What a candidate cycle does with a walk that nothing halts: the names it visited.
    fullWalk walk = do
        let visited = filter (uwVisits walk) names
        traverse_ (settling walk) visited
        map renderPackageName visited <$ uwCompleted walk

describeFacts :: UpstreamFacts -> String
describeFacts = \case
    UpstreamCurrent _ -> "current evidence"
    UpstreamAbsent -> "absence"
    UpstreamUnread why -> "an unread answer (" <> toString why <> ")"
    UpstreamYanked yanked -> "yanks of " <> show (toList yanked)
    UpstreamSilent -> "silence"
    UpstreamUnasked -> "no question"
