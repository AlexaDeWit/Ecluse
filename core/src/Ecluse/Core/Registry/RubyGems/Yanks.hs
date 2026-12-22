-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
-- SPDX-License-Identifier: MIT

{- | The yanks a Compact Index directory still records, which only the Dredger reads.
rubygems.org appends a @-version@ marker to @/versions@ for each yank and rebuilds the file at the
start of each month without them, so the list covers the current calendar month alone.
-}
module Ecluse.Core.Registry.RubyGems.Yanks (
    readYankList,
    yankSteps,
    yankMarkerCeiling,
) where

import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as B8
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as T

import Ecluse.Core.Package (PackageName)
import Ecluse.Core.Registry.JsonStream (Steps (Failed, Finished))
import Ecluse.Core.Registry.Metadata (MetadataError)
import Ecluse.Core.Registry.Metadata.RecordStream (recordSteps)
import Ecluse.Core.Registry.Origin (OriginClient (ocBaseRequest, ocClient, ocLimits, ocToken), originReadControl)
import Ecluse.Core.Registry.RubyGems.Directory.Fetch (fetchDirectoryWith)
import Ecluse.Core.Registry.RubyGems.Directory.Internal (decodeRow)
import Ecluse.Core.Registry.RubyGems.Project (projectName)
import Ecluse.Core.Security (LimitError (TooManyVersions), withinCeiling)
import Ecluse.Core.Telemetry.Span (TracingPort)
import Ecluse.Core.Telemetry.Upstream (PublicReadKind (Listing))

-- | Read a registry's standing yanks by gem, each version once whatever platforms it was yanked for.
readYankList :: TracingPort -> OriginClient -> IO (Either MetadataError (Map PackageName (Set Text)))
readYankList tracing origin =
    fetchDirectoryWith tracing (originReadControl Listing origin) (ocClient origin) (ocLimits origin) (ocBaseRequest origin) (ocToken origin) (yankSteps yankMarkerCeiling)

{- | Yank markers one directory may leave standing. The whole of rubygems.org left 237 three weeks
into December 2026, so a file past this is not a list of yanks and the read refuses it.
-}
yankMarkerCeiling :: Int
yankMarkerCeiling = 100_000

-- The standing markers by gem name, in the file's own tokens, and how many there are.
data Scan = Scan
    { scanHeaderDone :: Bool
    , scanStanding :: Int
    , scanYanks :: Map ByteString (Set ByteString)
    }

{- | Keep only the markers that still stand at the end of the file, so the heap holds a month's
yanks and never the directory. A malformed row names no yank, so it is passed over.
-}
yankSteps :: (Monad m) => Int -> Steps m (Map PackageName (Set Text))
yankSteps ceiling' = recordSteps (\_ _ _ -> pure 0) consume complete (Scan False 0 Map.empty)
  where
    consume scan _ bytes
        | not (scanHeaderDone scan) = Right scan{scanHeaderDone = bytes == "---"}
        | otherwise = maybe (Right scan) (uncurry (applyRow scan)) (decodeRow bytes)
    applyRow scan name changes = do
        let held = Map.findWithDefault Set.empty name (scanYanks scan)
            standing = foldl' applyToken held (B8.split ',' changes)
            total = scanStanding scan + Set.size standing - Set.size held
        withinCeiling TooManyVersions ceiling' total
        Right $
            if Set.null held && Set.null standing
                then scan
                else scan{scanStanding = total, scanYanks = Map.insert (BS.copy name) standing (scanYanks scan)}
    -- A version pushed again after its marker is offered once more.
    applyToken standing token = case B8.stripPrefix "-" token of
        Just yanked -> Set.insert (BS.copy yanked) standing
        Nothing -> Set.delete token standing
    complete scan
        | not (scanHeaderDone scan) = Failed "RubyGems directory has no header delimiter"
        | otherwise = Finished (Map.filter (not . Set.null) (Map.fromList (mapMaybe named (Map.toList (scanYanks scan)))))
    named (raw, tokens) = (,Set.map tokenVersion tokens) <$> rightToMaybe (projectName (decodeUtf8 raw))

-- A token is a version, or a version and a platform joined by the first @-@, which no version holds.
tokenVersion :: ByteString -> Text
tokenVersion = T.takeWhile (/= '-') . decodeUtf8
