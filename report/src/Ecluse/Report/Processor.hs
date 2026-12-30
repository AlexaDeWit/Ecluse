-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The processor a measurement ran on, as a report names it. One runner label can hand out more
than one processor, and two of them run the same code at different speeds.
-}
module Ecluse.Report.Processor (runningProcessor, processorName) where

import Data.List (lookup)
import Data.Text qualified as T
import System.Directory (doesFileExist)

-- | This machine's processor, 'Nothing' where Linux does not name it.
runningProcessor :: IO (Maybe Text)
runningProcessor = do
    readable <- doesFileExist cpuinfo
    if readable then processorName . decodeUtf8 <$> readFileBS cpuinfo else pure Nothing
  where
    cpuinfo = "/proc/cpuinfo"

{- | The first processor of a @/proc/cpuinfo@ body: its model name where the kernel gives one, as on
x86_64, or its Arm part. A part without a name here keeps its implementer and part numbers.
-}
processorName :: Text -> Maybe Text
processorName body = lookup "model name" fields <|> (arm <$> lookup "CPU implementer" fields <*> lookup "CPU part" fields)
  where
    fields = [(T.strip key, T.strip (T.drop 1 value)) | line <- lines body, let (key, value) = T.breakOn ":" line]
    arm implementer part = fromMaybe ("Arm part " <> implementer <> "/" <> part) (lookup (implementer, part) armParts)

-- The parts GitHub's arm64 runners use, from the MIDR_EL1 values in Linux's arch/arm64/include/asm/cputype.h.
armParts :: [((Text, Text), Text)]
armParts =
    [ (("0x41", "0xd0c"), "Neoverse-N1")
    , (("0x41", "0xd49"), "Neoverse-N2")
    , (("0x41", "0xd83"), "Neoverse-V3AE")
    , (("0x41", "0xd84"), "Neoverse-V3")
    ]
