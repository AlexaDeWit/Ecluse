-- SPDX-FileCopyrightText: 2026 Alexandra de Wit
--
-- SPDX-License-Identifier: MIT

-- | Reconcile durable source fields against this caller's current private inventory.
module Ecluse.Core.Server.MirrorView (
    MirrorView,
    MirrorRetention,
    newMirrorView,
    mirrorViewDocuments,
    newMirrorRetention,
    mirrorRetentionWeight,
    validateMirrorProject,
    mirrorProjectViews,
    mirrorVersionView,
    readMirrorCompanion,
) where

import Crypto.Hash (hashInit, hashUpdate)
import Data.ByteString qualified as BS
import Data.ByteString.Short qualified as SBS
import Data.Map.Strict qualified as Map
import Data.Text.Encoding qualified as TE
import Data.Time (NominalDiffTime)
import Data.Traversable (for)
import UnliftIO (evaluate, tryAny)

import Ecluse.Core.Mirror.Documents (MirrorDocuments (..))
import Ecluse.Core.Mirror.State
import Ecluse.Core.Mirror.State.Format (MirrorStateFormat)
import Ecluse.Core.Mirror.State.Internal (StateRevision (..), targetKey)
import Ecluse.Core.Package (Artifact (..), Hash, PackageDetails (..), PackageInfo (..), PackageName)
import Ecluse.Core.Registry.CachedDocument (weighCachedDoc)
import Ecluse.Core.Registry.Metadata (Manifest (..), VersionDoc (..))
import Ecluse.Core.Registry.Metadata.EntryFloor (noRetainedEntries)
import Ecluse.Core.Registry.MirrorUpload (expectedArtifact, expectedTargetMatchesWith)
import Ecluse.Core.Security (Limits)
import Ecluse.Core.Server.Admission.Meter (MemoryTicket, charge, newChargeRegion)
import Ecluse.Core.Server.Cache.Backend (Recency (RefreshRecency), RetentionOperations (..))
import Ecluse.Core.Server.Cache.Backend.Local (LocalPool, newPooledRetention)
import Ecluse.Core.Server.Cache.Types (CacheKey, Source (Source), StoreBudget, cacheKeyIdentity, fullKey)
import Ecluse.Core.Server.Cache.VersionWeight.Fields (nameWeight, textWeight)
import Ecluse.Core.Server.MemoryModel (saturatingCharge)
import Ecluse.Core.Snapshot (digestBytes, digestFromContext)
import Ecluse.Core.Version (Version)

-- | This store holds source-derived records only, never private metadata or access decisions.
type MirrorRetention = RetentionOperations CacheKey (StateRevision, ProjectMirrorRecord, Int)

-- | One configured target partitions a bounded store from every other target.
data MirrorView = MirrorView Limits StateTarget MirrorState MirrorRetention MirrorStateFormat MirrorDocuments

-- | Bind a store dedicated to this target and its adapter's state format and document operations. Its pool must share the metadata retention budget.
newMirrorView :: Limits -> StateTarget -> MirrorState -> MirrorRetention -> MirrorStateFormat -> MirrorDocuments -> MirrorView
newMirrorView = MirrorView

-- | The bound adapter's operations for restoring and assembling managed documents.
mirrorViewDocuments :: MirrorView -> MirrorDocuments
mirrorViewDocuments (MirrorView _ _ _ _ _ documents) = documents

-- | TTL controls retention only. Every request still validates the retained revision.
newMirrorRetention :: LocalPool -> NominalDiffTime -> StoreBudget -> IO MirrorRetention
newMirrorRetention pool ttl budget = newPooledRetention pool ttl budget (\(_, _, weight) -> weight)

-- | Call only after private authorisation. A cached absence or an unsolicited 304 cannot prove state.
validateMirrorProject :: MirrorView -> MemoryTicket -> PackageName -> IO (Either MirrorStateFault (Maybe (StateRevision, ProjectMirrorRecord)))
validateMirrorProject (MirrorView limits target store cache format _) ticket name = do
    let key = fullKey (Source (show target)) name
    attempted <- tryAny $ do
        held <- roLookup cache (const pass) RefreshRecency key
        for_ held (\(_, _, weight) -> charge ticket weight)
        stateCharge <- newChargeRegion (charge ticket)
        msReadProject store stateCharge name (fmap (\(revision, _, _) -> revision) held) >>= \case
            Left fault -> pure (Left fault)
            Right StateAbsent -> pure (Right Nothing)
            Right (StateUnchanged revision) -> case held of
                Just (previous, record, _) | revision == previous -> pure (Right (Just (revision, record)))
                _ -> pure (Left StateRevisionMismatch)
            Right (StateLoaded revision record)
                | recordTarget record /= target || recordPackage record /= name -> pure (Left StateIdentityMismatch)
                | otherwise -> case projectRecordWeight format limits record of
                    Left fault -> pure (Left fault)
                    Right weight -> do
                        let StateRevision revisionTarget revisionName bytes = revision
                            retained = mirrorRetentionWeight key revision weight
                        charge ticket retained
                        owned <- evaluate (StateRevision revisionTarget revisionName (BS.copy bytes))
                        roInsert cache (const pass) pass key (owned, record, retained)
                        pure (Right (Just (owned, record)))
    pure (fromRight (Left (StateInvalid "mirror state read failed")) attempted)

-- | The revision bytes must be owned. Saturated entries remain uncacheable.
mirrorRetentionWeight :: CacheKey -> StateRevision -> Int -> Int
mirrorRetentionWeight key (StateRevision target name bytes) recordWeight =
    saturatingCharge
        ( toInteger recordWeight
            + 256
            + toInteger (BS.length bytes)
            + toInteger (SBS.length (cacheKeyIdentity key))
            + textWeight (targetKey target)
            + nameWeight name
        )

{- | The private rows to serve beside a complete copy's restored ones. Any other copy, short of a file or a
companion, holding a file its record does not name, or contradicting it, keeps its private rows. A listing then
offers what the registry holds, and a public namesake never takes the place of a private release. Restored entries receive fresh project-wide coordinates.
-}
mirrorProjectViews :: MirrorDocuments -> StateRevision -> ProjectMirrorRecord -> Maybe Manifest -> Either MirrorStateFault (Maybe Manifest, Maybe Manifest)
mirrorProjectViews documents revision record private = do
    let current = maybe Map.empty (infoVersions . manifestInfo) private
        ready = Map.filterWithKey (\version mirror -> copyComplete mirror (maybe [] (toList . pkgArtifacts) (Map.lookup version current))) (recordVersions record)
        held = fmap (\manifest -> manifest{manifestInfo = (manifestInfo manifest){infoVersions = Map.withoutKeys current (Map.keysSet ready)}}) private
    restored <- for (Map.toAscList ready) $ \(version, mirror) -> do
        let files = maybe [] (toList . pkgArtifacts) (Map.lookup version current)
        doc <- maybeToRight (StateInvalid "cannot restore paired mirror source") (mdRestore documents mirror files)
        pure (version, doc)
    let (_, rebased) = mapAccumL (rekeyVersion documents) 0 (mdOrder documents restored)
        details = Map.fromList [(key, vdDetails doc) | (key, doc) <- rebased]
        managedRaw = mdAssemble documents record (map snd rebased)
        fingerprint = TE.encodeUtf8 (show revision) <> maybe mempty (digestBytes . manifestDigest) private
        managed = Manifest (PackageInfo (recordPackage record) details Map.empty []) managedRaw (fromIntegral (weighCachedDoc managedRaw)) noRetainedEntries (digestFromContext (hashUpdate hashInit fingerprint))
    pure (held, managed <$ guard (not (Map.null details)))

-- Whether the private registry's current files are the whole recorded copy, and nothing the record does not name.
copyComplete :: MirrorVersion -> [Artifact] -> Bool
copyComplete mirror files = checkMirrorCompletion mirror files == MirrorComplete && all ((`Map.member` versionFiles mirror) . artFilename) files

rekeyVersion :: MirrorDocuments -> Int -> (Text, VersionDoc) -> (Int, (Text, VersionDoc))
rekeyVersion documents start (version, doc) =
    let details = vdDetails doc
        artifacts = pkgArtifacts details
        indexed = zip (map (mdEntryKey documents) [start ..]) (toList artifacts)
        keys = Map.fromList [(artEntryKey artifact, key) | (key, artifact) <- indexed]
        rekey key = Map.findWithDefault key key keys
        changed = fmap (\artifact -> artifact{artEntryKey = rekey (artEntryKey artifact)}) artifacts
     in (start + length artifacts, (version, doc{vdDetails = details{pkgArtifacts = changed}, vdRaw = vdRaw doc >>= mdRekey documents rekey}))

-- | One version as 'mirrorProjectViews' serves it: restored when its copy is complete, and otherwise the private rows.
mirrorVersionView :: MirrorDocuments -> Version -> ProjectMirrorRecord -> Maybe VersionDoc -> Either MirrorStateFault (Maybe VersionDoc)
mirrorVersionView documents version record current = case recordVersion version record of
    Just mirror | copyComplete mirror files -> Just <$> maybeToRight (StateInvalid "cannot restore paired mirror source") (mdRestore documents mirror files)
    _ -> Right current
  where
    files = maybe [] (toList . pkgArtifacts . vdDetails) current

{- | Read a retained companion of the file the private registry now lists under these digests. 'Nothing' is a
companion the record never retained for that file: another file under its name can be another project's. A fault is
a companion it retained and the store did not return.
-}
readMirrorCompanion :: MirrorView -> MemoryTicket -> ProjectMirrorRecord -> Version -> Text -> [Hash] -> IO (Maybe (Either MirrorStateFault ByteString))
readMirrorCompanion (MirrorView _ _ store _ _ _) ticket record version filename digests =
    case recordVersion version record >>= retainedReference of
        Just reference -> do
            stateCharge <- newChargeRegion (charge ticket)
            attempted <- tryAny (msReadCompanion store stateCharge reference)
            pure (Just (either (const (Left StateMissingCompanion)) (>>= verifyRetainedCompanion reference) attempted))
        Nothing -> pure Nothing
  where
    retainedReference mirror = do
        CompanionRetained reference <- Map.lookup filename (versionCompanions mirror)
        recorded <- Map.lookup filename (versionFiles mirror)
        guard (expectedTargetMatchesWith recorded (Map.lookup filename (versionVerifiedIdentities mirror)) (expectedArtifact recorded){artHashes = digests})
        pure reference
