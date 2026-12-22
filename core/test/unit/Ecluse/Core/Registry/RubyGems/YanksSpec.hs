-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
-- SPDX-License-Identifier: MIT

-- | The yanks a Compact Index directory still records, whatever order its rows arrive in.
module Ecluse.Core.Registry.RubyGems.YanksSpec (spec) where

import Data.ByteString qualified as BS
import Data.Map.Strict qualified as Map
import Test.Hspec
import Test.Hspec.Hedgehog (hedgehog, modifyMaxShrinks)

import Ecluse.Core.Ecosystem (Ecosystem (RubyGems))
import Ecluse.Core.Package (mkPackageName)
import Ecluse.Core.Registry.JsonStream (StreamResult (streamValue), readStepsWithEnd)
import Ecluse.Core.Registry.Metadata.RecordStream (finishRecordSteps)
import Ecluse.Core.Registry.RubyGems.Yanks (yankMarkerCeiling, yankSteps)
import Ecluse.Core.Security (BodyLimit (MetadataBodyLimit), LimitError (TooManyVersions), Limits (maxMetadataBytes), defaultLimits)
import Ecluse.Test.Mutation (damageShrinks, survivesDamageWith)
import Ecluse.Test.Registry.JsonStream (heldChunks)

spec :: Spec
spec = describe "standing yanks" $ do
    it "keeps the markers a file leaves standing, at every byte split" $ do
        let body = "created_at: 2026-12-01T00:00:04Z\n---\nrake 13.0.5,13.0.6 0123456789abcdef0123456789abcdef\nrack 3.1.0 \nrake -13.0.5 0123456789abcdef0123456789abcdef\n"
        for_ [1 .. BS.length body] $ \cut ->
            yanksOf [BS.take cut body, BS.drop cut body] `shouldReturn` Right (Right [("rake", ["13.0.5"])])

    it "names a version once however many platforms it was yanked for" $
        yanksOf ["---\nffi 1.17.0,1.17.0-java \nffi -1.17.0 \nffi -1.17.0-java,-1.16.9-x86_64-linux-gnu \n"]
            `shouldReturn` Right (Right [("ffi", ["1.16.9", "1.17.0"])])

    it "drops a marker once the same file is pushed again" $
        yanksOf ["---\nrake 1.0 \nrake -1.0,-2.0 \nrake 1.0 \nrack -1.0 \nrack 1.0 \n"]
            `shouldReturn` Right (Right [("rake", ["2.0"])])

    it "names no yank from a malformed row" $
        yanksOf ["---\nrake -1.0 junk\n../rack -1.0 \nrack -1.0 \n"]
            `shouldReturn` Right (Right [("rack", ["1.0"])])

    it "reads a file with no marker as an empty list" $
        yanksOf ["---\nrake 1.0 \n"] `shouldReturn` Right (Right [])

    it "refuses a file without its header delimiter, which could be any document" $ do
        parsed <- yanksOf ["rake -1.0 \n"]
        parsed `shouldSatisfy` either (const False) isLeft

    it "refuses a file whose standing markers pass the ceiling, and counts only standing ones" $ do
        yanksWithin 1 ["---\nrake -1.0,-2.0 \n"] `shouldReturn` Left (TooManyVersions 2 1)
        yanksWithin 1 ["---\nrake -1.0 \nrake 1.0 \nrack -2.0 \n"] `shouldReturn` Right (Right [("rack", ["2.0"])])

    modifyMaxShrinks (const damageShrinks) . it "answers every damaged file with a list or a refusal" $
        hedgehog $
            survivesDamageWith (either (const True) null) ("---\nrake 1.0,2.0 \nrake -1.0 0123456789abcdef0123456789abcdef\n" :| ["created_at: x\n---\nffi -1.0-java \n"]) show $ \body ->
                either (Left . show @Text) (first (show @Text)) <$> yanksOf [body]
  where
    yanksOf = yanksWithin yankMarkerCeiling
    yanksWithin ceiling' chunks = do
        next <- heldChunks chunks
        parsed <- readStepsWithEnd id finishRecordSteps (MetadataBodyLimit (maxMetadataBytes defaultLimits)) (yankSteps ceiling') next
        pure (fmap (fmap (map (second toList) . sortOn fst . map (first nameOf) . Map.toList) . streamValue) parsed)
    nameOf name = fromMaybe "?" (find ((== name) . mkPackageName RubyGems Nothing) ["rake", "rack", "ffi"])
