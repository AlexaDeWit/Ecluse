-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

{- | The public registry's current word on a stored package's yanks and deprecations. Only a mount
that opted an availability deny into revocation reads it. It decides nothing itself: it replaces
the stored availability flag, and an answer that is missing or unread leaves that flag unread, so
the availability denies cannot decide on it.
-}
module Ecluse.Core.Registry.Sweep.Upstream (
    -- * Opening one walk's evidence
    UpstreamEvidence (..),
    UpstreamWalk (..),
    documentEvidence,
    yankListEvidence,
    recheckedEvery,
    refusalWaitPerWalk,
    PublicRead,
    YankList,

    -- * What the registry said
    UpstreamFacts (..),
    upstreamFacts,
    upstreamAvailability,
    unanswered,

    -- * The rules that read it
    readsUpstreamAvailability,
    availabilityRuleNames,
) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Time (NominalDiffTime, UTCTime, diffUTCTime)

import Ecluse.Core.Fault (RetryAfter (RetryAfter), renderTransportFault)
import Ecluse.Core.Fault.RetryAfter (upstreamRetryCap)
import Ecluse.Core.Package (Availability (Yanked), PackageDetails (pkgAvailability), PackageInfo (infoInvalidEntries, infoVersions), PackageName)
import Ecluse.Core.Registry (FetchFault (FetchBoundExceeded, FetchCooldown, FetchCredential, FetchTransport, FetchUrlUnformable))
import Ecluse.Core.Registry.Metadata (Manifest (manifestInfo), MetadataError (..))
import Ecluse.Core.Rules.Types (Fact (Known, Unread), Rule (DenyIfDeprecated, DenyIfYanked), ruleName)
import Ecluse.Core.Server.Metadata (selectVersion)
import Ecluse.Core.Version (Version, renderVersion)

-- | How an opted-in mount learns what the public registry has withdrawn, opened afresh for each walk.
newtype UpstreamEvidence = UpstreamEvidence
    { ueOpen :: IO UpstreamWalk
    }

-- | One walk's view of the public registry.
data UpstreamWalk = UpstreamWalk
    { uwVisits :: PackageName -> Bool
    -- ^ Whether the walk must visit a stored name because the registry may have withdrawn it.
    , uwRead :: PackageName -> IO UpstreamFacts
    -- ^ What the registry says about one package. The walk asks at most once per name.
    , uwUnread :: Maybe Text
    -- ^ Why the registry gave this walk no evidence at all, as an operator reads it.
    , uwOutpaces :: Bool
    -- ^ Whether this walk visits far more names than the cycle whose measure paces it.
    , uwCompleted :: IO ()
    -- ^ Record that the walk ran from the first bucket to the last.
    , uwSettled :: PackageName -> IO ()
    {- ^ Record that the walk is done with a name: the registry owes it no answer, and no
    withdrawn copy of it is left that a later cycle could still act on.
    -}
    }

-- | One public read, whose failure keeps its cause.
type PublicRead a = IO (Either MetadataError a)

-- | The versions a registry's own list names as yanked, by package, each in its raw spelling.
type YankList = Map PackageName (Set Text)

-- | Evidence from each stored package's own public document, so the walk visits every name.
documentEvidence :: (NominalDiffTime -> IO ()) -> (PackageName -> PublicRead Manifest) -> UpstreamEvidence
documentEvidence wait readDocument = UpstreamEvidence $ do
    patience <- newPatience wait
    pure
        UpstreamWalk
            { uwVisits = const True
            , uwRead = fmap (answeredFacts upstreamFacts) . asking patience . readDocument
            , uwUnread = Nothing
            , uwOutpaces = False
            , uwCompleted = pass
            , uwSettled = const pass
            }

{- | Evidence that asks about every name once per interval. A recheck lasts until a walk reaches the
final bucket, so one that halts continues where names are still unsettled. Walks between two rechecks
visit only the names asked about and not settled. The record lives in the returned value, so a fresh
process always starts a recheck.
-}
recheckedEvery :: NominalDiffTime -> IO UTCTime -> UpstreamEvidence -> IO UpstreamEvidence
recheckedEvery interval readClock evidence =
    opening <$> newIORef Recheck{rcBegan = Nothing, rcOpen = True, rcSettled = mempty, rcOwed = mempty, rcFresh = True}
  where
    opening record = UpstreamEvidence $ do
        opened <- readClock
        previous <- readIORef record
        walk <- ueOpen evidence
        let fresh = maybe True (elapsedSince opened) (rcBegan previous)
            held
                | fresh = Recheck{rcBegan = Just opened, rcOpen = True, rcSettled = mempty, rcOwed = mempty, rcFresh = True}
                | otherwise = previous{rcFresh = False}
            wanted name
                | rcOpen held = Set.notMember name (rcSettled held)
                | otherwise = Set.member name (rcOwed held)
        writeIORef record held
        pure
            walk
                { uwVisits = \name -> wanted name && uwVisits walk name
                , uwRead = \name -> if wanted name then owe record name >> uwRead walk name else pure UpstreamSilent
                , uwOutpaces = fresh && not (rcFresh previous)
                , uwCompleted = modifyIORef' record (\now -> now{rcOpen = False, rcSettled = mempty}) >> uwCompleted walk
                , uwSettled = \name -> settle record name >> uwSettled walk name
                }
    -- A clock set back would otherwise hold the next recheck off for as long as the correction.
    elapsedSince opened earlier = let elapsed = diffUTCTime opened earlier in elapsed < 0 || elapsed >= interval
    -- Owed before the read, so a read that throws leaves the name owed.
    owe record name = modifyIORef' record (\now -> now{rcOwed = Set.insert name (rcOwed now)})
    settle record name = modifyIORef' record $ \now ->
        now
            { rcOwed = Set.delete name (rcOwed now)
            , rcSettled = if rcOpen now then Set.insert name (rcSettled now) else rcSettled now
            }

-- What one mount's walks leave for the next.
data Recheck = Recheck
    { rcBegan :: Maybe UTCTime
    -- ^ When the latest recheck's first walk opened.
    , rcOpen :: Bool
    -- ^ Whether that recheck has still to reach the final bucket.
    , rcSettled :: Set PackageName
    -- ^ The names an open recheck is done with.
    , rcOwed :: Set PackageName
    -- ^ The names asked about and not settled since.
    , rcFresh :: Bool
    -- ^ Whether the last walk began a recheck, whose measure then paces this one.
    }

-- | Whether the registry has still to say anything about the package.
unanswered :: UpstreamFacts -> Bool
unanswered = \case
    UpstreamUnread _ -> True
    UpstreamUnasked -> True
    UpstreamCurrent _ -> False
    UpstreamYanked _ -> False
    UpstreamSilent -> False
    UpstreamAbsent -> False

{- | Evidence from one public list of yanks, read when the walk opens. Only a listed name costs a
further read, of its own document, because the list names one platform's file and a version can
have several.
-}
yankListEvidence :: (NominalDiffTime -> IO ()) -> PublicRead YankList -> (PackageName -> PublicRead Manifest) -> UpstreamEvidence
yankListEvidence wait readList readDocument = UpstreamEvidence $ do
    patience <- newPatience wait
    asking patience readList <&> \case
        Answered (Right yanks) -> listed patience yanks
        Answered (Left failure) -> unlisted (describeFailure failure)
        Refused -> unlisted stoppedAsking
        Unasked -> unlisted stoppedAsking
  where
    unlisted why = UpstreamWalk{uwVisits = const False, uwRead = const (pure UpstreamSilent), uwUnread = Just why, uwOutpaces = False, uwCompleted = pass, uwSettled = const pass}
    listed patience yanks =
        UpstreamWalk
            { uwVisits = (`Map.member` yanks)
            , uwRead = \name -> case Map.lookup name yanks of
                Nothing -> pure UpstreamSilent
                Just versions -> answeredFacts (confirmYanks versions) <$> asking patience (readDocument name)
            , uwUnread = Nothing
            , uwOutpaces = False
            , uwCompleted = pass
            , uwSettled = const pass
            }

{- A listed version is withdrawn once the package's current document offers none of its files. A
document with an entry this build could not read may still offer one, so it confirms nothing. -}
confirmYanks :: Set Text -> Either MetadataError Manifest -> UpstreamFacts
confirmYanks listed = \case
    Right manifest
        | null (infoInvalidEntries info) -> UpstreamYanked (Set.difference listed (Map.keysSet (infoVersions info)))
        | otherwise -> UpstreamUnread "the public document holds an entry this build cannot read, so it confirms no yank"
      where
        info = manifestInfo manifest
    Left MetadataAbsent -> UpstreamAbsent
    Left failure -> UpstreamUnread (describeFailure failure)

-- How much longer one walk waits for a registry that refuses it, or 'Nothing' once it stopped asking.
data Patience = Patience
    { paWait :: NominalDiffTime -> IO ()
    , paLeft :: IORef (Maybe Int)
    }

newPatience :: (NominalDiffTime -> IO ()) -> IO Patience
newPatience wait = Patience wait <$> newIORef (Just refusalWaitPerWalk)

{- | The longest one walk waits in total for a public registry that refuses it, in seconds. It is
the longest single delay Écluse honours from a registry, so one full delay always fits.
-}
refusalWaitPerWalk :: Int
refusalWaitPerWalk = let RetryAfter seconds = upstreamRetryCap in seconds

-- One question's outcome: an answer, the refusal the walk gave up on, or no question at all.
data Asked a = Answered (Either MetadataError a) | Refused | Unasked

{- Ask, and wait out a refusal once before asking again, so one refusal costs a walk time rather
than the flags of every name it visits meanwhile. A second refusal running, or a delay past what is
left, ends the asking for this walk, and later names cost neither a request nor a wait. -}
asking :: Patience -> PublicRead a -> IO (Asked a)
asking patience question = readIORef (paLeft patience) >>= maybe (pure Unasked) (\left -> question >>= firstAnswer left)
  where
    firstAnswer left answer = case refusedFor answer of
        Nothing -> pure (Answered answer)
        Just seconds
            | seconds > left -> stop
            | otherwise -> do
                paWait patience (fromIntegral seconds)
                writeIORef (paLeft patience) (Just (left - seconds))
                again <- question
                maybe (pure (Answered again)) (const stop) (refusedFor again)
    stop = Refused <$ writeIORef (paLeft patience) Nothing
    refusedFor = \case
        Left (MetadataFetch (FetchCooldown (RetryAfter seconds))) -> Just seconds
        _ -> Nothing

answeredFacts :: (Either MetadataError a -> UpstreamFacts) -> Asked a -> UpstreamFacts
answeredFacts facts = \case
    Answered answer -> facts answer
    Refused -> UpstreamUnread stoppedAsking
    Unasked -> UpstreamUnasked

stoppedAsking :: Text
stoppedAsking = "the public registry kept refusing, so this cycle asks it nothing further"

-- | Whether a mount's revocation rules decide on availability, which only the public registry keeps current.
readsUpstreamAvailability :: [Rule] -> Bool
readsUpstreamAvailability = any ((`elem` availabilityRuleNames) . ruleName)

-- | The names the two availability denies prepare under, so a sweep can set them aside for one version.
availabilityRuleNames :: [Text]
availabilityRuleNames = map ruleName [DenyIfYanked, DenyIfDeprecated]

-- | What the public registry said about one package this cycle.
data UpstreamFacts
    = -- | The registry served its document. A version it no longer lists has no flag in it.
      UpstreamCurrent PackageInfo
    | -- | The versions the registry's list names as yanked and its document confirms, in raw spelling.
      UpstreamYanked (Set Text)
    | -- | The walk had no question for the registry here: its yank list omits the package, or a recheck is not due.
      UpstreamSilent
    | -- | The registry answered 404 for the package. Absence is not a yank, so it decides nothing.
      UpstreamAbsent
    | -- | The read failed, and why, as an operator reads it. A failure is not a yank either.
      UpstreamUnread Text
    | -- | The walk had already stopped asking a registry that kept refusing it.
      UpstreamUnasked

-- | Classify one public read. Only a served document carries evidence.
upstreamFacts :: Either MetadataError Manifest -> UpstreamFacts
upstreamFacts = \case
    Right manifest -> UpstreamCurrent (manifestInfo manifest)
    Left MetadataAbsent -> UpstreamAbsent
    Left failure -> UpstreamUnread (describeFailure failure)

describeFailure :: MetadataError -> Text
describeFailure = \case
    MetadataAbsent -> "the public registry has no such document (HTTP 404)"
    MetadataAuthorisationFailure code -> "the public registry refused the read with HTTP " <> show code
    MetadataHttpFailure code _ -> "the public registry answered HTTP " <> show code
    MetadataFetch fault -> fetchFault fault
    MetadataBoundExceeded _ -> "the public document crossed a structural bound"
    MetadataUndecodable -> "the public document did not decode"
    MetadataNameMismatch named -> "the public document named another package, " <> named
  where
    fetchFault = \case
        FetchUrlUnformable _ -> "the public request could not be formed"
        FetchBoundExceeded _ -> "the public document crossed the response-size bound"
        FetchTransport fault -> "the public read failed: " <> renderTransportFault fault
        FetchCooldown _ -> "the public registry is cooling down after a refusal"
        FetchCredential cause -> "the read's credential could not be obtained: " <> cause

{- | The version's flag as the public registry states it now. The version the registry no longer
lists, and every package it did not answer for, leave the flag unread.
-}
upstreamAvailability :: UpstreamFacts -> Version -> Fact Availability
upstreamAvailability facts version = case facts of
    UpstreamCurrent info -> maybe Unread (Known . pkgAvailability) (selectVersion version info)
    UpstreamYanked yanked
        | Set.member (renderVersion version) yanked -> Known Yanked
        | otherwise -> Unread
    UpstreamSilent -> Unread
    UpstreamAbsent -> Unread
    UpstreamUnread _ -> Unread
    UpstreamUnasked -> Unread
