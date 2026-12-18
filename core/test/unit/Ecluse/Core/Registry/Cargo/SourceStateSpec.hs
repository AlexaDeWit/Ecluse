-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Native row facts and record coordinates. Durable reopen and restoration are covered in
"Ecluse.Core.Server.MirrorViewSpec", and paired validation in "Ecluse.Core.Registry.MirrorUpload.InternalSpec".
-}
module Ecluse.Core.Registry.Cargo.SourceStateSpec (spec) where

import Data.Aeson (Value (Bool, Object, String))
import Data.Aeson.Key qualified as Key
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Set qualified as Set
import Test.Hspec

import Ecluse.Core.Mirror.Documents (MirrorDocuments (mdRekey))
import Ecluse.Core.Package (Availability (Available, Yanked))
import Ecluse.Core.Package.Entry (EntryKey (RecordEntry))
import Ecluse.Core.Registry.CachedDocument (cargoCached)
import Ecluse.Core.Registry.Cargo.Document (cargoDocument, cargoRecords)
import Ecluse.Core.Registry.Cargo.Mirror (cargoMirrorDocuments)
import Ecluse.Core.Registry.Cargo.SourceState
import Ecluse.Test.Registry.Cargo.Metadata (cargoTestRecord)
import Ecluse.Test.Support (expectRight)

spec :: Spec
spec = describe "Cargo durable source" $ do
    describe "cargoRecordFacts" $ do
        it "reads the row's publication time and yank flag in the published spelling" $ do
            facts <- expectRight (cargoRecordFacts row)
            crfName facts `shouldBe` "fixture"
            crfVersion facts `shouldBe` "1.0.0"
            crfPublishedAt facts `shouldSatisfy` isJust
            crfAvailability facts `shouldBe` Available
            yanked <- expectRight (cargoRecordFacts (withField "yanked" (Bool True)))
            crfAvailability yanked `shouldBe` Yanked
        it "keeps an absent or unparseable publication time unknown rather than refusing the row" $
            for_ [withoutField "pubtime", withField "pubtime" (String "not a time")] $ \changed -> do
                facts <- expectRight (cargoRecordFacts changed)
                crfPublishedAt facts `shouldBe` Nothing
        it "refuses a row outside the supported schema" $
            cargoRecordFacts (String "not a row") `shouldSatisfy` isLeft

    it "keeps admitted rows at their physical coordinates without renumbering" $ do
        let document = cargoDocument [(RecordEntry 3, row), (RecordEntry 7, row), (RecordEntry 9, row)]
        cargoRecords (restrictCargoDocument (Set.fromList [RecordEntry 7, RecordEntry 9]) document)
            `shouldBe` [(RecordEntry 7, row), (RecordEntry 9, row)]

    it "rekeys retained rows without changing their contents" $ do
        let raw = fst cargoCached (cargoDocument [(RecordEntry 7, row)])
        rekeyed <- maybe (fail "rekey refused a Cargo document") pure (mdRekey cargoMirrorDocuments shift raw)
        fmap cargoRecords (snd cargoCached rekeyed) `shouldBe` Just [(RecordEntry 8, row)]
  where
    shift = \case
        RecordEntry position -> RecordEntry (position + 1)
        key -> key

row :: Value
row = cargoTestRecord "1.0.0"

withField :: Text -> Value -> Value
withField key value = case row of
    Object fields -> Object (KeyMap.insert (Key.fromText key) value fields)
    other -> other

withoutField :: Text -> Value
withoutField key = case row of
    Object fields -> Object (KeyMap.delete (Key.fromText key) fields)
    other -> other
