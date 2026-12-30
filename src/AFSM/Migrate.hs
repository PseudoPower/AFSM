{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Migrate
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Component-level structured state diffs ('SnapshotDiff') and composable,
-- atomic schema evolution ('MigrationPlan') for 'CircuitSnapshot' and
-- 'NamedSnapPSM'.
--
-- === Highlights
--
-- * __Invertible component diffs__: 'diffSnapshots' produces minimal per-key
--   deltas with strict precondition verification in 'applySnapshotDiff' and
--   exact rollback via 'invertSnapshotDiff'.
-- * __Zero-downtime hot upgrades__: 'MigrationPlan' forms a 'Monoid' of
--   declarative steps ('renameKey', 'transformKeyTyped', 'insertDefault',
--   'dropKey', 'splitKey', 'mergeKeys', 'assertSourceHash') that atomically
--   upgrade a persisted v1 'CircuitSnapshot' into a refactored v2
--   'NamedSnapPSM' or 'SnapCircuit'.
-----------------------------------------------------------------------------

module AFSM.Migrate
  ( -- * Component-Level Structured Diffs
    SnapshotDiff(..)
  , diffSnapshots
  , isEmptyDiff
  , changedKeys
  , applySnapshotDiff
  , invertSnapshotDiff

    -- * Declarative Schema Migrations
  , MigrationStep(..)
  , MigrationPlan(..)
  , emptyMigration
  , renameKey
  , transformKey
  , transformKeyTyped
  , insertDefault
  , dropKey
  , splitKey
  , mergeKeys
  , assertSourceHash
  , applyMigration

    -- * Atomic Hot-Upgrade Restoration
  , migrateAndRestoreNamed
  , migrateAndRestoreNamedJSON
  , migrateAndRestoreSnapCircuit
  ) where

import Control.Monad (foldM)
import Data.Aeson (FromJSON(..), ToJSON(..), Value, (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy as BL
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import AFSM.Circuit

--------------------------------------------------------------------------------
-- Component-Level Structured Snapshot Diffs
--------------------------------------------------------------------------------

-- | Component-keyed delta between two 'CircuitSnapshot's.
--
-- Each entry in 'sdChanged' stores @(beforeValue, afterValue)@.
data SnapshotDiff = SnapshotDiff
  { sdFromHash :: !String
  , sdToHash   :: !String
  , sdChanged  :: !(Map String (Value, Value))
  , sdAdded    :: !(Map String Value)
  , sdRemoved  :: !(Map String Value)
  } deriving (Eq, Show)

newtype ValueChange = ValueChange { unValueChange :: (Value, Value) }

instance ToJSON ValueChange where
  toJSON (ValueChange (beforeV, afterV)) = Aeson.object
    [ Key.fromString "before" .= beforeV
    , Key.fromString "after"  .= afterV
    ]

instance FromJSON ValueChange where
  parseJSON = Aeson.withObject "ValueChange" $ \obj -> do
    b <- obj .: Key.fromString "before"
    a <- obj .: Key.fromString "after"
    pure (ValueChange (b, a))

instance ToJSON SnapshotDiff where
  toJSON d = Aeson.object
    [ Key.fromString "fromHash" .= sdFromHash d
    , Key.fromString "toHash"   .= sdToHash d
    , Key.fromString "changed"  .= Map.map ValueChange (sdChanged d)
    , Key.fromString "added"    .= sdAdded d
    , Key.fromString "removed"  .= sdRemoved d
    ]

instance FromJSON SnapshotDiff where
  parseJSON = Aeson.withObject "SnapshotDiff" $ \obj -> do
    fh  <- obj .: Key.fromString "fromHash"
    th  <- obj .: Key.fromString "toHash"
    chg <- obj .: Key.fromString "changed"
    add <- obj .: Key.fromString "added"
    rem' <- obj .: Key.fromString "removed"
    pure SnapshotDiff
      { sdFromHash = fh
      , sdToHash   = th
      , sdChanged  = Map.map unValueChange chg
      , sdAdded    = add
      , sdRemoved  = rem'
      }

-- | Compute the exact minimal component-level diff from @oldSnap@ to @newSnap@.
diffSnapshots :: CircuitSnapshot -> CircuitSnapshot -> SnapshotDiff
diffSnapshots oldSnap newSnap =
  let oldM    = csEntries oldSnap
      newM    = csEntries newSnap
      changed = Map.mapMaybe id $
        Map.intersectionWith (\o n -> if o == n then Nothing else Just (o, n)) oldM newM
      added   = Map.difference newM oldM
      removed = Map.difference oldM newM
  in SnapshotDiff
       { sdFromHash = csSchemaHash oldSnap
       , sdToHash   = csSchemaHash newSnap
       , sdChanged  = changed
       , sdAdded    = added
       , sdRemoved  = removed
       }

-- | Return 'True' iff no component changed, was added, or was removed and the
-- schema hash stayed the same.
isEmptyDiff :: SnapshotDiff -> Bool
isEmptyDiff d =
  sdFromHash d == sdToHash d
    && Map.null (sdChanged d)
    && Map.null (sdAdded d)
    && Map.null (sdRemoved d)

-- | Sorted list of all component keys touched by a 'SnapshotDiff'
-- (changed, added, or removed).
changedKeys :: SnapshotDiff -> [String]
changedKeys d =
  Set.toAscList $
    Set.unions
      [ Map.keysSet (sdChanged d)
      , Map.keysSet (sdAdded d)
      , Map.keysSet (sdRemoved d)
      ]

-- | Strictly apply a 'SnapshotDiff' to a base 'CircuitSnapshot', checking both
-- schema hash and every expected @before@ value before mutating.
applySnapshotDiff :: SnapshotDiff -> CircuitSnapshot -> Either String CircuitSnapshot
applySnapshotDiff d snap
  | not (null (sdFromHash d)) && csSchemaHash snap /= sdFromHash d =
      Left $ "applySnapshotDiff: schema hash mismatch: expected "
        ++ sdFromHash d ++ ", got " ++ csSchemaHash snap
  | otherwise = do
      entries1 <- foldM applyChange (csEntries snap) (Map.toList (sdChanged d))
      entries2 <- foldM applyRemove entries1 (Map.toList (sdRemoved d))
      entries3 <- foldM applyAdd entries2 (Map.toList (sdAdded d))
      Right snap
        { csSchemaHash = if null (sdToHash d) then csSchemaHash snap else sdToHash d
        , csEntries    = entries3
        }
  where
    applyChange entries (k, (expectedOld, newV)) =
      case Map.lookup k entries of
        Nothing ->
          Left ("applySnapshotDiff: missing key '" ++ k ++ "' for change")
        Just actualOld
          | actualOld /= expectedOld ->
              Left ("applySnapshotDiff: precondition mismatch on key '" ++ k ++ "'")
          | otherwise ->
              Right (Map.insert k newV entries)

    applyRemove entries (k, expectedOld) =
      case Map.lookup k entries of
        Nothing ->
          Left ("applySnapshotDiff: missing key '" ++ k ++ "' for removal")
        Just actualOld
          | actualOld /= expectedOld ->
              Left ("applySnapshotDiff: removal value mismatch on key '" ++ k ++ "'")
          | otherwise ->
              Right (Map.delete k entries)

    applyAdd entries (k, newV) =
      if Map.member k entries
        then Left ("applySnapshotDiff: key '" ++ k ++ "' already exists")
        else Right (Map.insert k newV entries)

-- | Invert a 'SnapshotDiff' so applying it rolls a newer snapshot back to the
-- exact previous snapshot.
invertSnapshotDiff :: SnapshotDiff -> SnapshotDiff
invertSnapshotDiff d = SnapshotDiff
  { sdFromHash = sdToHash d
  , sdToHash   = sdFromHash d
  , sdChanged  = Map.map (\(oldV, newV) -> (newV, oldV)) (sdChanged d)
  , sdAdded    = sdRemoved d
  , sdRemoved  = sdAdded d
  }

--------------------------------------------------------------------------------
-- Declarative Schema Migration Plans
--------------------------------------------------------------------------------

-- | Single atomic transformation step over a 'CircuitSnapshot'.
data MigrationStep
  = RenameKey !String !String
  | TransformKey !String !(Value -> Either String Value)
  | InsertDefault !String !Value
  | DropKey !String
  | SplitKey !String ![(String, Value -> Either String Value)]
  | MergeKeys ![String] !String !([Value] -> Either String Value)
  | AssertSourceHash !String

-- | Composable sequence of 'MigrationStep's applied left-to-right.
newtype MigrationPlan = MigrationPlan
  { mpSteps :: [MigrationStep]
  }

instance Semigroup MigrationPlan where
  MigrationPlan xs <> MigrationPlan ys = MigrationPlan (xs ++ ys)

instance Monoid MigrationPlan where
  mempty = MigrationPlan []

-- | No-op migration plan.
emptyMigration :: MigrationPlan
emptyMigration = mempty

-- | Rename component key @oldKey@ to @newKey@.
renameKey :: String -> String -> MigrationPlan
renameKey oldK newK = MigrationPlan [RenameKey oldK newK]

-- | Transform a component's raw JSON 'Value' in place.
transformKey :: String -> (Value -> Either String Value) -> MigrationPlan
transformKey k f = MigrationPlan [TransformKey k f]

-- | Transform a component's state using typed 'FromJSON' / 'ToJSON' values.
transformKeyTyped
  :: (FromJSON a, ToJSON b)
  => String
  -> (a -> Either String b)
  -> MigrationPlan
transformKeyTyped k f = transformKey k $ \val ->
  case Aeson.fromJSON val of
    Aeson.Error err -> Left ("transformKeyTyped '" ++ k ++ "': " ++ err)
    Aeson.Success a -> Aeson.toJSON <$> f a

-- | Insert a newly added component initialized with @defaultVal@.
insertDefault :: ToJSON a => String -> a -> MigrationPlan
insertDefault k val = MigrationPlan [InsertDefault k (Aeson.toJSON val)]

-- | Remove a deprecated component key.
dropKey :: String -> MigrationPlan
dropKey k = MigrationPlan [DropKey k]

-- | Split one component key into multiple derived component keys, removing the
-- original key.
splitKey :: String -> [(String, Value -> Either String Value)] -> MigrationPlan
splitKey oldK targets = MigrationPlan [SplitKey oldK targets]

-- | Merge multiple component keys into a single new component key, removing
-- the source keys.
mergeKeys :: [String] -> String -> ([Value] -> Either String Value) -> MigrationPlan
mergeKeys oldKs newK fn = MigrationPlan [MergeKeys oldKs newK fn]

-- | Guard the migration so it only runs on snapshots whose 'csSchemaHash'
-- matches @expectedHash@.
assertSourceHash :: String -> MigrationPlan
assertSourceHash h = MigrationPlan [AssertSourceHash h]

applyStep :: CircuitSnapshot -> MigrationStep -> Either String CircuitSnapshot
applyStep snap step = case step of
  AssertSourceHash expectedHash
    | csSchemaHash snap == expectedHash -> Right snap
    | otherwise ->
        Left $ "Migration AssertSourceHash failed: expected "
          ++ expectedHash ++ ", got " ++ csSchemaHash snap

  RenameKey oldK newK -> do
    val <- lookupRequired "RenameKey" oldK (csEntries snap)
    if oldK == newK
      then Right snap
      else do
        let withoutOld = Map.delete oldK (csEntries snap)
        entries' <- insertFresh "RenameKey" newK val withoutOld
        Right snap { csEntries = entries' }

  TransformKey k fn -> do
    val <- lookupRequired "TransformKey" k (csEntries snap)
    val' <- fn val
    Right snap { csEntries = Map.insert k val' (csEntries snap) }

  InsertDefault k val -> do
    entries' <- insertFresh "InsertDefault" k val (csEntries snap)
    Right snap { csEntries = entries' }

  DropKey k -> do
    _ <- lookupRequired "DropKey" k (csEntries snap)
    Right snap { csEntries = Map.delete k (csEntries snap) }

  SplitKey oldK targets -> do
    oldVal <- lookupRequired "SplitKey" oldK (csEntries snap)
    let withoutOld = Map.delete oldK (csEntries snap)
    entries' <- foldM
      (\acc (newK, fn) -> do
          newV <- fn oldVal
          insertFresh "SplitKey" newK newV acc)
      withoutOld
      targets
    Right snap { csEntries = entries' }

  MergeKeys oldKs newK fn -> do
    if Set.size (Set.fromList oldKs) /= length oldKs
      then Left ("Migration MergeKeys: duplicate source keys in " ++ show oldKs)
      else do
        vals <- traverse (\k -> lookupRequired "MergeKeys" k (csEntries snap)) oldKs
        let withoutOld = foldr Map.delete (csEntries snap) oldKs
        mergedVal <- fn vals
        entries' <- insertFresh "MergeKeys" newK mergedVal withoutOld
        Right snap { csEntries = entries' }
  where
    lookupRequired ctx k entries =
      case Map.lookup k entries of
        Nothing -> Left ("Migration " ++ ctx ++ ": missing key '" ++ k ++ "'")
        Just v  -> Right v

    insertFresh ctx k v entries =
      if Map.member k entries
        then Left ("Migration " ++ ctx ++ ": key '" ++ k ++ "' already exists")
        else Right (Map.insert k v entries)

-- | Apply every step in a 'MigrationPlan' sequentially to a 'CircuitSnapshot'.
--
-- Note: 'applyMigration' transforms component entries while leaving
-- 'csSchemaHash' intact unless re-targeted by 'migrateAndRestoreNamed' or
-- 'migrateAndRestoreSnapCircuit'.
applyMigration :: MigrationPlan -> CircuitSnapshot -> Either String CircuitSnapshot
applyMigration (MigrationPlan steps) snap0 =
  if csVersion snap0 /= circuitSnapshotVersion
    then Left $ "applyMigration: unsupported snapshot version " ++ show (csVersion snap0)
    else foldM applyStep snap0 steps

--------------------------------------------------------------------------------
-- Atomic Hot-Upgrade Restoration
--------------------------------------------------------------------------------

-- | Migrate an older 'CircuitSnapshot' using @plan@, re-stamp it with the
-- target machine's 'namedSchemaHash', and atomically decode & restore it into
-- @target@.
--
-- If any migration step fails, any required component key is missing/extra, or
-- any target component's 'FromJSON' decoder fails, the entire upgrade fails
-- cleanly with 'Left'.
migrateAndRestoreNamed
  :: MigrationPlan
  -> CircuitSnapshot
  -> NamedSnapPSM m a b
  -> Either String (NamedSnapPSM m a b)
migrateAndRestoreNamed plan oldSnap target = do
  migrated <- applyMigration plan oldSnap
  let retargeted = migrated { csSchemaHash = namedSchemaHash target }
  restoreNamedSnapshot retargeted target

-- | JSON-bytes convenience wrapper around 'migrateAndRestoreNamed'.
migrateAndRestoreNamedJSON
  :: MigrationPlan
  -> BL.ByteString
  -> NamedSnapPSM m a b
  -> Either String (NamedSnapPSM m a b)
migrateAndRestoreNamedJSON plan bs target =
  Aeson.eitherDecode bs >>= (\snap -> migrateAndRestoreNamed plan snap target)

-- | Migrate an older 'CircuitSnapshot' and atomically restore it into a
-- refactored 'SnapCircuit' AST.
migrateAndRestoreSnapCircuit
  :: MigrationPlan
  -> CircuitSnapshot
  -> SnapCircuit m a b
  -> Either String (SnapCircuit m a b)
migrateAndRestoreSnapCircuit plan oldSnap targetCircuit = do
  migrated <- applyMigration plan oldSnap
  let retargeted = migrated { csSchemaHash = circuitSchemaHash targetCircuit }
  restoreSnapCircuitFrom retargeted targetCircuit
