-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | Allocation budgets and reports for performance acceptance.
The captures run holds each leg over the committed captures to its calibrated allocation. The live
run reports the same legs over live registry documents, with no budget.
-}
module Ecluse.Acceptance (
    -- * Legs and criteria
    Leg (..),
    legKey,
    parseLeg,
    Calibration (..),
    CalibrationSource (..),
    calibrationSourceFor,
    Criteria (..),
    criteriaPath,
    loadCriteria,
    decodeCriteria,
    budgetBytes,
    hostArch,

    -- * Measurements
    Measurement (..),
    Sample (..),
    PackageOutcome (..),
    OperatingPoint (..),

    -- * The captures run
    Verdict (..),
    AssessedLeg (..),
    Row (..),
    CapturesSection (..),
    CapturesReport (..),
    assessCaptures,
    capturesProblems,
    capturesExitCode,
    capturesAnnotations,
    renderCapturesReport,

    -- * The live run
    Fetched (..),
    classifyFetch,
    liveExitCode,
    liveAnnotations,
    renderLiveReport,
) where

-- relude's prelude exports a Bounded/Enum-based `universe`. The Generic-derived one is used here.
import Prelude hiding (universe)

import Data.Aeson (FromJSON (parseJSON), Object, eitherDecode, withObject, (.:))
import Data.Aeson.KeyMap qualified as KeyMap
import Data.Aeson.Types (Parser)
import Data.Map.Strict qualified as Map
import Data.Text qualified as T
import Data.Universe.Class (Universe (universe))
import Data.Universe.Generic (universeGeneric)
import Ecluse.Report.Markdown (cells, fixed, signedPercent)
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.Info qualified as Info

import Ecluse.Core.Ecosystem (Ecosystem, ecosystemName, parseEcosystem)
import Ecluse.Core.Fault.Http (isRetryableStatusCode)
import Ecluse.Core.Registry (FetchFault (FetchTransport), RegistryResponse (..), isAuthorisationFailure, isSuccessStatus)

-- | One measured operation over a package's document.
data Leg
    = -- | Decode, projection, rules, assembly, and serialisation of the whole document.
      FullDocument
    | -- | Selective projection of one version, forcing its artifact digests.
      SingleVersion
    | -- | The full leg under the shipped policy, with the corpus advisories served.
      FullShippedAdvisories
    | -- | The full leg under the shipped policy and both advisory denies, with the corpus advisories served.
      FullAllAdvisoryRules
    deriving stock (Eq, Ord, Show, Generic)

instance Universe Leg where universe = universeGeneric

-- | The leg's key in the criteria file and its name in the reports.
legKey :: Leg -> Text
legKey = \case
    FullDocument -> "full"
    SingleVersion -> "singleVersion"
    FullShippedAdvisories -> "fullShippedAdvisories"
    FullAllAdvisoryRules -> "fullAllAdvisoryRules"

-- | The leg a key in a criteria file names.
parseLeg :: Text -> Maybe Leg
parseLeg key = find ((== key) . legKey) universe

-- | An identified run that supplies allocation figures, without a separate margin.
data CalibrationSource = CalibrationSource
    { sourceArch :: Text
    , sourceRunner :: Text
    , sourceCommit :: Text
    , sourceRuns :: NonEmpty Text
    }
    deriving stock (Eq, Show)

instance FromJSON CalibrationSource where
    parseJSON = withObject "CalibrationSource" $ \o -> do
        when (any (`notElem` ["arch", "runner", "commit", "runs"]) (KeyMap.keys o)) $
            fail "a calibration source accepts only arch, runner, commit, and runs"
        parseCalibrationSource o

parseCalibrationSource :: Object -> Parser CalibrationSource
parseCalibrationSource o = do
    source <- CalibrationSource <$> o .: "arch" <*> o .: "runner" <*> o .: "commit" <*> o .: "runs"
    when (any (T.null . T.strip) ([sourceArch source, sourceRunner source, sourceCommit source] <> toList (sourceRuns source))) $
        fail "a calibration source must name its architecture, runner, commit, and runs"
    pure source

-- | Where the calibrated figures were measured, and the margin a budget adds to them.
data Calibration = Calibration
    { calArch :: Text
    -- ^ The CPU architecture, as 'Info.arch' names it.
    , calRunner :: Text
    , calCommit :: Text
    , calRuns :: NonEmpty Text
    , calMarginPercent :: Int64
    -- ^ How far past its calibrated figure a leg may allocate, in percent.
    , calSourcesByEcosystem :: Map Ecosystem CalibrationSource
    }
    deriving stock (Eq, Show)

instance FromJSON Calibration where
    parseJSON = withObject "Calibration" $ \o -> do
        source <- parseCalibrationSource o
        margin <- o .: "marginPercent"
        sources <- maybe (pure Map.empty) parseJSON (KeyMap.lookup "sourcesByEcosystem" o)
        when (margin < 0) $
            fail "the calibration margin must not be negative"
        overrides <- Map.fromList <$> traverse parseSource (Map.toList sources)
        pure (Calibration (sourceArch source) (sourceRunner source) (sourceCommit source) (sourceRuns source) margin overrides)
      where
        parseSource :: (Text, CalibrationSource) -> Parser (Ecosystem, CalibrationSource)
        parseSource (name, source) = case parseEcosystem name of
            Nothing -> fail ("unknown ecosystem in calibration sources: " <> toString name)
            Just ecosystem -> pure (ecosystem, source)

-- | Select an ecosystem's recorded source, falling back to the original global source.
calibrationSourceFor :: Calibration -> Ecosystem -> CalibrationSource
calibrationSourceFor calibration ecosystem =
    Map.findWithDefault (defaultCalibrationSource calibration) ecosystem (calSourcesByEcosystem calibration)

defaultCalibrationSource :: Calibration -> CalibrationSource
defaultCalibrationSource calibration =
    CalibrationSource (calArch calibration) (calRunner calibration) (calCommit calibration) (calRuns calibration)

-- | The calibration, and each package's calibrated allocation in bytes per leg, by ecosystem.
data Criteria = Criteria
    { critCalibration :: Calibration
    , critAllocatedBytes :: Map Ecosystem (Map Text (Map Leg Int64))
    }
    deriving stock (Eq, Show)

instance FromJSON Criteria where
    parseJSON = withObject "Criteria" $ \o -> do
        calibration <- o .: "calibration"
        sections <- o .: "allocatedBytes"
        Criteria calibration . Map.fromList <$> traverse parseSection (Map.toList sections)
      where
        parseSection :: (Text, Map Text (Map Text Int64)) -> Parser (Ecosystem, Map Text (Map Leg Int64))
        parseSection (name, packages) = case parseEcosystem name of
            Nothing -> fail ("unknown ecosystem in the criteria: " <> toString name)
            Just eco -> (eco,) <$> traverse parseLegs packages
        parseLegs :: Map Text Int64 -> Parser (Map Leg Int64)
        parseLegs legs = Map.fromList <$> traverse parseFigure (Map.toList legs)
        parseFigure :: (Text, Int64) -> Parser (Leg, Int64)
        parseFigure (key, bytes) = case parseLeg key of
            Nothing -> fail ("unknown leg in the criteria: " <> toString key)
            Just leg
                | bytes > 0 -> pure (leg, bytes)
                | otherwise -> fail ("a calibrated allocation must be positive: " <> toString key)

-- | The committed criteria's path, relative to the package root the harness runs from.
criteriaPath :: FilePath
criteriaPath = "acceptance/criteria.json"

-- | Decode 'Criteria' from raw JSON bytes.
decodeCriteria :: LByteString -> Either String Criteria
decodeCriteria = eitherDecode

-- | Read and decode the committed criteria from 'criteriaPath'.
loadCriteria :: IO Criteria
loadCriteria = do
    raw <- readFileLBS criteriaPath
    either (\e -> fail (criteriaPath <> " did not decode: " <> e)) pure (decodeCriteria raw)

-- | The most a leg may allocate: its calibrated figure plus the margin, rounded up to a byte.
budgetBytes :: Calibration -> Int64 -> Int64
budgetBytes calibration calibrated = calibrated + (calibrated * calMarginPercent calibration + 99) `div` 100

-- | The CPU architecture this process runs on, named as 'calArch' names it.
hostArch :: Text
hostArch = toText Info.arch

-- | One leg's figures over its passes: the median allocation, with its spread, and the median time.
data Measurement = Measurement
    { measuredBytes :: Int64
    -- ^ Bytes the measuring thread allocated.
    , measuredMinBytes :: Int64
    , measuredMaxBytes :: Int64
    , measuredMs :: Double
    -- ^ Wall-clock time. "Ecluse.Acceptance.Time" compares it, and no budget applies to it.
    }
    deriving stock (Eq, Show)

-- | One package's measured legs.
data Sample = Sample
    { sampleName :: Text
    , sampleVersions :: Int
    , sampleUpstreamMs :: Maybe Double
    -- ^ The fetch time of a live document. A committed capture has none.
    , sampleLegs :: [(Leg, Measurement)]
    }
    deriving stock (Eq, Show)

-- | A package's result in a run.
data PackageOutcome
    = -- | Every leg ran.
      Measured Sample
    | -- | The proxy's code or limits refused the document: the package name and the reason.
      Failed Text Text
    | -- | The registry did not deliver the document: the package name and the reason.
      Unavailable Text Text
    deriving stock (Eq, Show)

-- | How a run measured: passes per leg, the RTS options it ran under, and the processor it ran on.
data OperatingPoint = OperatingPoint
    { opPasses :: Int
    , opCapabilities :: Int
    , opAllocationAreaBytes :: Int
    , opProcessor :: Maybe Text
    }
    deriving stock (Eq, Show)

-- | A leg's standing against its budget.
data Verdict
    = -- | At or under the budget.
      Within
    | -- | Over the budget by this many bytes.
      Breached Int64
    | -- | The criteria hold no calibrated figure for the leg.
      NoBudget
    deriving stock (Eq, Show)

-- | One measured leg of a captures run, with its calibrated figure and verdict.
data AssessedLeg = AssessedLeg
    { alPackage :: Text
    , alVersions :: Int
    , alLeg :: Leg
    , alMeasurement :: Measurement
    , alCalibrated :: Maybe Int64
    , alVerdict :: Verdict
    }
    deriving stock (Eq, Show)

-- | One row of a captures report: an assessed leg, or a package whose legs did not run.
data Row
    = Assessed AssessedLeg
    | FailedPackage Text Text
    deriving stock (Eq, Show)

-- | One ecosystem's rows, in catalogue order.
data CapturesSection = CapturesSection
    { sectionEcosystem :: Ecosystem
    , sectionRows :: [Row]
    }
    deriving stock (Eq, Show)

-- | A captures run held to the criteria.
data CapturesReport = CapturesReport
    { reportCalibration :: Calibration
    , reportSections :: [CapturesSection]
    , reportUnmeasured :: [(Ecosystem, Text)]
    -- ^ Packages the criteria calibrate that the run did not measure.
    }
    deriving stock (Eq, Show)

-- | Hold each measured leg to its budget. A captures run never fetches, so an unavailable package fails.
assessCaptures :: Criteria -> [(Ecosystem, [PackageOutcome])] -> CapturesReport
assessCaptures criteria runs =
    CapturesReport
        { reportCalibration = calibration
        , reportSections = [CapturesSection eco (concatMap (rows eco) outcomes) | (eco, outcomes) <- runs]
        , reportUnmeasured =
            [ (eco, name)
            | (eco, packages) <- Map.toList (critAllocatedBytes criteria)
            , name <- Map.keys packages
            , name `notElem` [outcomeName outcome | (measured, outcomes) <- runs, measured == eco, outcome <- outcomes]
            ]
        }
  where
    calibration = critCalibration criteria
    rows eco = \case
        Measured sample -> [Assessed (assessLeg eco sample leg measurement) | (leg, measurement) <- sampleLegs sample]
        Failed name reason -> [FailedPackage name reason]
        Unavailable name reason -> [FailedPackage name ("unavailable: " <> reason)]
    assessLeg eco sample leg measurement =
        let calibrated = Map.lookup eco (critAllocatedBytes criteria) >>= Map.lookup (sampleName sample) >>= Map.lookup leg
         in AssessedLeg (sampleName sample) (sampleVersions sample) leg measurement calibrated (verdict calibrated (measuredBytes measurement))
    verdict calibrated bytes = case calibrated of
        Nothing -> NoBudget
        Just figure
            | bytes > budgetBytes calibration figure -> Breached (bytes - budgetBytes calibration figure)
            | otherwise -> Within

outcomeName :: PackageOutcome -> Text
outcomeName = \case
    Measured sample -> sampleName sample
    Failed name _ -> name
    Unavailable name _ -> name

-- | Why a captures run fails. The run passes only when this is empty.
capturesProblems :: CapturesReport -> [Text]
capturesProblems report =
    ["no package was measured" | null rows]
        <> countOf "leg(s) over budget" [() | Assessed leg <- rows, Breached _ <- [alVerdict leg]]
        <> countOf "leg(s) without a budget" [() | Assessed leg <- rows, NoBudget <- [alVerdict leg]]
        <> countOf "package(s) failed" [() | FailedPackage _ _ <- rows]
        <> countOf "calibrated package(s) not measured" (reportUnmeasured report)
  where
    rows = concatMap sectionRows (reportSections report)
    countOf label items = [show (length items) <> " " <> label | not (null items)]

-- | Whether a leg allocates more than the margin below its calibrated figure, so its budget no longer holds the gain.
belowMargin :: Calibration -> Int64 -> Int64 -> Bool
belowMargin calibration calibrated bytes = bytes * 100 < calibrated * (100 - calMarginPercent calibration)

-- | Warn about source architecture differences and allocation below the calibrated margin.
capturesAnnotations :: CapturesReport -> [Text]
capturesAnnotations report =
    [ "::warning title=Allocation budgets calibrated elsewhere::The budgets were calibrated on "
        <> label
        <> sourceArch source
        <> " and this run is on "
        <> hostArch
        <> ", so a leg close to its budget can read differently."
    | (label, source) <- reportSources report
    , sourceArch source /= hostArch
    ]
        <> [ "::warning title=Allocation below its calibration::"
                <> ecosystemName (sectionEcosystem section)
                <> " "
                <> alPackage leg
                <> " "
                <> legKey (alLeg leg)
                <> " allocated "
                <> show (measuredBytes (alMeasurement leg))
                <> " bytes against a calibrated "
                <> show calibrated
                <> ", more than the margin below it. Recalibrate acceptance/criteria.json."
           | section <- reportSections report
           , Assessed leg <- sectionRows section
           , Just calibrated <- [alCalibrated leg]
           , belowMargin (reportCalibration report) calibrated (measuredBytes (alMeasurement leg))
           ]

-- | Exit 0 only when 'capturesProblems' finds nothing.
capturesExitCode :: CapturesReport -> ExitCode
capturesExitCode report
    | null (capturesProblems report) = ExitSuccess
    | otherwise = ExitFailure 1

-- | The live run fails when the proxy refused a document. An unavailable registry leaves it incomplete.
liveExitCode :: [(Ecosystem, [PackageOutcome])] -> ExitCode
liveExitCode runs
    | any (any isFailed . snd) runs = ExitFailure 1
    | otherwise = ExitSuccess

isFailed :: PackageOutcome -> Bool
isFailed = \case
    Failed _ _ -> True
    _ -> False

-- | A GitHub warning when a registry did not deliver a document, so the live run is incomplete.
liveAnnotations :: [(Ecosystem, [PackageOutcome])] -> [Text]
liveAnnotations runs =
    ["::warning title=Live performance acceptance incomplete::" <> show unavailable <> " package(s) unavailable. The report names each one." | unavailable > 0]
  where
    unavailable = length [() | (_, outcomes) <- runs, Unavailable _ _ <- outcomes]

-- | A live fetch: the document, a refusal by the proxy's own code or limits, or a registry that did not deliver it.
data Fetched
    = Fetched ByteString
    | Refused Text
    | Unreachable Text
    deriving stock (Eq, Show)

{- | A transport fault, over the harness's own HTTP manager, or a 408, 429, 5xx, 401, or 403, is unreachable.
A 2xx is the document, and every other fault or status counts against the proxy.
-}
classifyFetch :: Either FetchFault RegistryResponse -> Fetched
classifyFetch = \case
    Left fault@(FetchTransport _) -> Unreachable (show fault)
    Left fault -> Refused (show fault)
    Right response
        | isSuccessStatus code -> Fetched (responseBody response)
        | isRetryableStatusCode code || isAuthorisationFailure code -> Unreachable ("registry HTTP " <> show code)
        | otherwise -> Refused ("registry HTTP " <> show code)
      where
        code = responseStatusCode response

-- | Render the captures run: the result, how it measured, and one table per ecosystem.
renderCapturesReport :: OperatingPoint -> CapturesReport -> Text
renderCapturesReport op report =
    T.unlines $
        [ "## Performance acceptance: allocation over the committed captures"
        , ""
        , "Result: " <> result
        , ""
        ]
            <> operatingLines op
            <> [ "- Architecture: the budgets were calibrated on " <> label <> sourceArch source <> " and this run is on " <> hostArch <> ". Allocation can differ between architectures, so a leg close to its budget can read differently here."
               | (label, source) <- reportSources report
               , sourceArch source /= hostArch
               ]
            <> ["- Captures: bench/corpus, each evaluated at its capture time in bench/corpus/pins.json."]
            <> [ "- Budgets: acceptance/criteria.json. Each "
                    <> label
                    <> "budget is the figure measured on "
                    <> sourceRunner source
                    <> " ("
                    <> sourceArch source
                    <> ") at "
                    <> sourceCommit source
                    <> ", plus "
                    <> show (calMarginPercent calibration)
                    <> "%. Runs: "
                    <> T.intercalate ", " (toList (sourceRuns source))
                    <> "."
               | (label, source) <- reportSources report
               ]
            <> [""]
            <> concatMap (capturesSection calibration) (reportSections report)
            <> unmeasuredLines
  where
    calibration = reportCalibration report
    result = case capturesProblems report of
        [] -> "PASS: every leg is within its allocation budget"
        problems -> "FAIL: " <> T.intercalate ", " problems
    unmeasuredLines = case reportUnmeasured report of
        [] -> []
        unmeasured -> ["Calibrated packages this run did not measure: " <> T.intercalate ", " [ecosystemName eco <> " " <> name | (eco, name) <- unmeasured] <> ".", ""]

reportSources :: CapturesReport -> [(Text, CalibrationSource)]
reportSources report
    | Map.null (calSourcesByEcosystem calibration) = [("", defaultCalibrationSource calibration)]
    | otherwise =
        [ (ecosystemName ecosystem <> " ", calibrationSourceFor calibration ecosystem)
        | section <- reportSections report
        , let ecosystem = sectionEcosystem section
        ]
  where
    calibration = reportCalibration report

capturesSection :: Calibration -> CapturesSection -> [Text]
capturesSection calibration section =
    [ "### " <> ecosystemName (sectionEcosystem section)
    , ""
    , "| Package | Versions | Leg | Allocated (bytes) | Min / max (bytes) | Calibrated (bytes) | Change | Budget (bytes) | Time (ms) | Verdict |"
    , "|---|--:|---|--:|--:|--:|--:|--:|--:|---|"
    ]
        <> map row (sectionRows section)
        <> [""]
  where
    row = \case
        Assessed leg ->
            let bytes = measuredBytes (alMeasurement leg)
             in cells
                    [ alPackage leg
                    , show (alVersions leg)
                    , legKey (alLeg leg)
                    , show bytes
                    , spread (alMeasurement leg)
                    , maybe "--" show (alCalibrated leg)
                    , maybe "--" (change bytes) (alCalibrated leg)
                    , maybe "--" (show . budgetBytes calibration) (alCalibrated leg)
                    , fixed 3 (measuredMs (alMeasurement leg))
                    , renderVerdict (alVerdict leg) <> maybe "" (recalibrate bytes) (alCalibrated leg)
                    ]
        FailedPackage name reason -> cells [name, "--", "--", "--", "--", "--", "--", "--", "--", "FAILED: " <> reason]
    change bytes calibrated =
        let percent = (fromIntegral bytes / fromIntegral calibrated - 1) * 100 :: Double
         in signedPercent percent
    recalibrate bytes calibrated
        | belowMargin calibration calibrated bytes = ", recalibrate"
        | otherwise = ""

renderVerdict :: Verdict -> Text
renderVerdict = \case
    Within -> "within"
    Breached over -> "OVER by " <> show over <> " bytes"
    NoBudget -> "NO BUDGET"

spread :: Measurement -> Text
spread measurement = show (measuredMinBytes measurement) <> " / " <> show (measuredMaxBytes measurement)

-- | Render the live run: the result, how it measured, and one table per ecosystem.
renderLiveReport :: OperatingPoint -> [(Ecosystem, [PackageOutcome])] -> Text
renderLiveReport op runs =
    T.unlines $
        [ "## Performance acceptance: live registry documents"
        , ""
        , "Result: " <> result
        , ""
        ]
            <> operatingLines op
            <> [ "- Budgets: none. A refusal by the proxy's own code or limits fails the run, as does a status that says the proxy asked wrongly. A transport fault, or a registry that times out, throttles, fails, or refuses access, leaves the run incomplete."
               , ""
               ]
            <> concatMap liveSection runs
  where
    outcomes = concatMap snd runs
    failed = length (filter isFailed outcomes)
    unavailable = length [() | Unavailable _ _ <- outcomes]
    result
        | failed > 0 = "FAILED: the proxy refused or could not process " <> show failed <> " package(s)"
        | unavailable > 0 = "incomplete: " <> show unavailable <> " package(s) unavailable"
        | otherwise = "complete"

liveSection :: (Ecosystem, [PackageOutcome]) -> [Text]
liveSection (eco, outcomes) =
    [ "### " <> ecosystemName eco
    , ""
    , "| Package | Versions | Upstream (ms) | Leg | Allocated (bytes) | Min / max (bytes) | Time (ms) | Result |"
    , "|---|--:|--:|---|--:|--:|--:|---|"
    ]
        <> concatMap rows outcomes
        <> [""]
  where
    rows = \case
        Measured sample ->
            [ cells [sampleName sample, show (sampleVersions sample), maybe "--" (fixed 3) (sampleUpstreamMs sample), legKey leg, show (measuredBytes measurement), spread measurement, fixed 3 (measuredMs measurement), "measured"]
            | (leg, measurement) <- sampleLegs sample
            ]
        Failed name reason -> [cells [name, "--", "--", "--", "--", "--", "--", "FAILED: " <> reason]]
        Unavailable name reason -> [cells [name, "--", "--", "--", "--", "--", "--", "unavailable: " <> reason]]

operatingLines :: OperatingPoint -> [Text]
operatingLines op =
    [ "- Figures: the median of " <> show (opPasses op) <> " passes per leg, with the smallest and largest allocation beside it."
    , "- Allocation: the bytes the measuring thread allocated, read from GHC's per-thread allocation counter."
    , "- Time: wall-clock, for information only. It never changes the result."
    , "- Processor: " <> fromMaybe "unnamed" (opProcessor op) <> ". GitHub's arm64 runners come with more than one, so compare times on the same one alone."
    , "- RTS: -N" <> show (opCapabilities op) <> " -A" <> show (opAllocationAreaBytes op `div` (1024 * 1024)) <> "m: GHC capabilities and allocation area per capability, read from the running RTS."
    , "- Legs: `full` reads the whole document through the production read driver over 32 KiB chunks of its held bytes, applies the rules, assembles, and serialises it. `singleVersion` reads one version through the driver's selected read and forces its artifact digests."
    , "- Advisory legs: `fullShippedAdvisories` and `fullAllAdvisoryRules` repeat `full` with the corpus advisories in bench/corpus/advisories served, under the shipped policy and under the shipped policy with both advisory denies."
    ]
