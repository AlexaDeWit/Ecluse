-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The time of each leg beside a reference measured on the same processor. It catches a slowdown
that allocates nothing, which the allocation budgets cannot see. A warning is its only outcome.
-}
module Ecluse.Acceptance.Time (
    TimeReferences (..),
    ProcessorReference (..),
    loadTimeReferences,
    decodeTimeReferences,
    TimeReport (..),
    LegTime (..),
    assessTimes,
    renderTimeReport,
    timeAnnotations,
) where

-- relude's prelude exports a Bounded/Enum-based `universe`. The Generic-derived one is used here.
import Prelude hiding (universe)

import Data.Aeson (FromJSON (parseJSON), eitherDecode, withObject, (.:))
import Data.Aeson.Types (Parser)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Universe.Class (universe)

import Ecluse.Acceptance (Leg, Measurement (measuredMs), PackageOutcome (Measured), Sample (sampleLegs, sampleName), legKey, parseLeg)
import Ecluse.Core.Ecosystem (Ecosystem, ecosystemName, parseEcosystem)
import Ecluse.Report.Markdown (cells, signedPercent)

-- | The reference times by processor, and how much longer a leg may take before it is reported.
data TimeReferences = TimeReferences
    { trMarginPercent :: Int
    , trByProcessor :: Map Text ProcessorReference
    }
    deriving stock (Eq, Show)

-- | One processor's reference: the runs it is the median of, and each leg's time in milliseconds.
data ProcessorReference = ProcessorReference
    { prRuns :: NonEmpty Text
    , prMilliseconds :: Map (Ecosystem, Text, Leg) Double
    }
    deriving stock (Eq, Show)

instance FromJSON TimeReferences where
    parseJSON = withObject "TimeReferences" $ \o -> do
        margin <- o .: "marginPercent"
        when (margin <= 0) $ fail "the time margin must be positive"
        TimeReferences margin <$> o .: "processors"

instance FromJSON ProcessorReference where
    parseJSON = withObject "ProcessorReference" $ \o -> do
        ecosystems <- o .: "milliseconds"
        ProcessorReference <$> o .: "runs" <*> (Map.fromList . concat <$> traverse ecosystemTimes (Map.toList ecosystems))
      where
        ecosystemTimes :: (Text, Map Text (Map Text Double)) -> Parser [((Ecosystem, Text, Leg), Double)]
        ecosystemTimes (name, packages) = do
            ecosystem <- maybe (fail ("unknown ecosystem in the time references: " <> toString name)) pure (parseEcosystem name)
            traverse (legTime ecosystem) [(package, key, ms) | (package, legs) <- Map.toList packages, (key, ms) <- Map.toList legs]
        legTime ecosystem (package, key, ms) = do
            leg <- maybe (fail ("unknown leg in the time references: " <> toString key)) pure (parseLeg key)
            unless (ms > 0) $ fail ("a reference time must be positive: " <> toString (package <> " " <> key))
            pure ((ecosystem, package, leg), ms)

-- | Decode 'TimeReferences' from raw JSON bytes.
decodeTimeReferences :: LByteString -> Either String TimeReferences
decodeTimeReferences = eitherDecode

-- | Read and decode the committed references, relative to the package root the harness runs from.
loadTimeReferences :: IO TimeReferences
loadTimeReferences = readFileLBS path >>= either (\e -> fail (path <> " did not decode: " <> e)) pure . decodeTimeReferences
  where
    path = "acceptance/times.json"

-- | A run's times against its processor's reference.
data TimeReport
    = -- | No reference covers the processor, named where Linux names it.
      NoReference (Maybe Text)
    | -- | The processor, the margin in percent, each compared leg, and what the reference does not cover.
      Compared Text Int [LegTime] [Text]
    deriving stock (Eq, Show)

-- | One leg of an ecosystem: the median change over its packages, in percent.
data LegTime = LegTime
    { ltEcosystem :: Ecosystem
    , ltLeg :: Leg
    , ltPackages :: Int
    , ltChangePercent :: Double
    }
    deriving stock (Eq, Show)

{- | Compare each leg with the reference of the processor the run was on. A leg's figure is the
median over the ecosystem's packages, because one package's time can double on a shared runner while
the others hold.
-}
assessTimes :: TimeReferences -> Maybe Text -> [(Ecosystem, [PackageOutcome])] -> TimeReport
assessTimes references processor runs = case processor >>= \name -> (name,) <$> Map.lookup name (trByProcessor references) of
    Nothing -> NoReference processor
    Just (name, reference) ->
        Compared
            name
            (trMarginPercent references)
            [ LegTime ecosystem leg (length ratios) ((middle ratios - 1) * 100)
            | (ecosystem, outcomes) <- runs
            , leg <- universe
            , Just ratios <- [nonEmpty (mapMaybe (ratio reference ecosystem leg) outcomes)]
            ]
            [ ecosystemName ecosystem <> " " <> sampleName sample <> " " <> legKey leg
            | (ecosystem, outcomes) <- runs
            , Measured sample <- outcomes
            , (leg, _) <- sampleLegs sample
            , Map.notMember (ecosystem, sampleName sample, leg) (prMilliseconds reference)
            ]
  where
    ratio reference ecosystem leg = \case
        Measured sample -> (/) . measuredMs <$> lookupLeg leg sample <*> Map.lookup (ecosystem, sampleName sample, leg) (prMilliseconds reference)
        _ -> Nothing
    lookupLeg leg sample = snd <$> find ((== leg) . fst) (sampleLegs sample)

-- The middle of the ratios, the lower middle of an even number.
middle :: NonEmpty Double -> Double
middle ratios@(fallback :| _) = fromMaybe fallback (sort (toList ratios) !!? ((length ratios - 1) `div` 2))

-- A slower leg is a regression to explain. A faster one leaves its reference too loose to catch the next.
outsideMargin :: Int -> LegTime -> Maybe Text
outsideMargin margin leg
    | ltChangePercent leg > fromIntegral margin = Just "SLOWER"
    | ltChangePercent leg < negate (fromIntegral margin) = Just "faster, recalibrate"
    | otherwise = Nothing

-- | A Markdown section with a row per ecosystem and leg.
renderTimeReport :: TimeReport -> Text
renderTimeReport report = T.unlines (["### Time against this processor's reference", ""] <> body report <> [""])
  where
    body = \case
        NoReference processor -> ["acceptance/times.json holds no reference for " <> maybe "this unnamed processor" ("the " <>) processor <> ", so this run compares no time."]
        Compared processor margin legs uncovered ->
            [ "The median change over the ecosystem's packages, against acceptance/times.json on the " <> processor <> ". A leg more than " <> show margin <> "% slower raises a warning and does not change the result."
            , ""
            , "| Ecosystem | Leg | Packages | Time | |"
            , "|---|---|--:|--:|---|"
            ]
                <> [ cells [ecosystemName (ltEcosystem leg), legKey (ltLeg leg), show (ltPackages leg), signedPercent (ltChangePercent leg), fromMaybe "within" (outsideMargin margin leg)]
                   | leg <- legs
                   ]
                <> (if null uncovered then [] else ["", "Without a reference, so not compared: " <> T.intercalate ", " uncovered <> "."])

-- | A GitHub warning for each leg outside the margin, or a notice that no reference covers the processor.
timeAnnotations :: TimeReport -> [Text]
timeAnnotations = \case
    NoReference processor -> ["::notice title=No time reference for this processor::acceptance/times.json does not cover " <> fromMaybe "an unnamed processor" processor <> ", so this run compares no time."]
    Compared processor margin legs uncovered ->
        [ "::warning title=Time outside its reference::"
            <> ecosystemName (ltEcosystem leg)
            <> " "
            <> legKey (ltLeg leg)
            <> " took "
            <> signedPercent (ltChangePercent leg)
            <> " against its reference on the "
            <> processor
            <> " ("
            <> verdict
            <> ")."
        | leg <- legs
        , Just verdict <- [outsideMargin margin leg]
        ]
            <> ["::notice title=Legs without a time reference::acceptance/times.json does not cover " <> show (length uncovered) <> " leg(s) on the " <> processor <> ". The report names them." | not (null uncovered)]
