{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Durable
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Crash-safe durable execution runner for 'NamedSnapPSM' circuits combining:
--
-- * __Atomic base checkpoints__: Written to a temporary file, flushed, and
--   atomically renamed into place so an in-flight crash never corrupts the
--   last committed checkpoint.
-- * __Delta WAL (Write-Ahead Log)__: Appends compact component-level
--   'SnapshotDiff' entries in JSONL format between compactions, supporting
--   configurable torn-tail recovery ('TruncateTornTail' vs 'StrictWal').
-- * __Crash-consistent compaction__: Writes the new base snapshot /before/
--   truncating the WAL; recovery idempotently skips WAL entries with
--   @weSeq <= drSeq@ if a crash occurs between the two steps.
-- * __Automatic schema evolution on startup__: If the recovered snapshot's
--   'csSchemaHash' differs from the target 'NamedSnapPSM', applies the
--   configured 'MigrationPlan' atomically and immediately compacts the
--   migrated snapshot so subsequent restarts are idempotent.
-----------------------------------------------------------------------------

module AFSM.Durable
  ( -- * Durable Storage Records & Store Interface
    DurableRecord(..)
  , WalEntry(..)
  , WalRecoveryPolicy(..)
  , CheckpointStore(..)
  , newMemoryStore
  , fileJournalStore
  , fileJournalStoreWith

    -- * Durable Runner Configuration & Lifecycle
  , DurableConfig(..)
  , defaultDurableConfig
  , RecoveryInfo(..)
  , DurableRunner
  , openDurable
  , durableSeq
  , durableSnapshot
  , durableMachine
  , durableRecoveryInfo
  , stepDurable
  , execDurable
  , flushDurable
  , compactDurable
  ) where

import Control.Exception (SomeException, try)
import Control.Monad (foldM)
import Data.Aeson (FromJSON(..), ToJSON(..), (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.Word (Word64)
import System.Directory (createDirectoryIfMissing, doesFileExist, renameFile)
import System.FilePath ((</>))
import System.IO (IOMode(..), hFlush, withBinaryFile)

import AFSM.Circuit
import AFSM.Migrate

--------------------------------------------------------------------------------
-- Durable Records & Pluggable CheckpointStore Interface
--------------------------------------------------------------------------------

-- | Full base checkpoint stored at monotonic sequence number 'drSeq'.
data DurableRecord = DurableRecord
  { drSeq      :: !Word64
  , drBaseSnap :: !CircuitSnapshot
  } deriving (Eq, Show)

instance ToJSON DurableRecord where
  toJSON r = Aeson.object
    [ Key.fromString "seq"      .= drSeq r
    , Key.fromString "snapshot" .= drBaseSnap r
    ]

instance FromJSON DurableRecord where
  parseJSON = Aeson.withObject "DurableRecord" $ \obj -> do
    sq   <- obj .: Key.fromString "seq"
    snap <- obj .: Key.fromString "snapshot"
    pure (DurableRecord sq snap)

-- | One incremental delta entry appended to the WAL at sequence number 'weSeq'.
data WalEntry = WalEntry
  { weSeq   :: !Word64
  , weDelta :: !SnapshotDiff
  } deriving (Eq, Show)

instance ToJSON WalEntry where
  toJSON e = Aeson.object
    [ Key.fromString "seq"   .= weSeq e
    , Key.fromString "delta" .= weDelta e
    ]

instance FromJSON WalEntry where
  parseJSON = Aeson.withObject "WalEntry" $ \obj -> do
    sq <- obj .: Key.fromString "seq"
    d  <- obj .: Key.fromString "delta"
    pure (WalEntry sq d)

-- | Policy controlling how 'fileJournalStoreWith' handles a malformed final
-- line in @wal.jsonl@ (such as a partial write interrupted by power loss).
data WalRecoveryPolicy
  = StrictWal        -- ^ Fail recovery on any malformed WAL line.
  | TruncateTornTail -- ^ Ignore a single corrupted trailing line (still rejects interior corruption).
  deriving (Eq, Show)

-- | Pluggable persistence backend for 'DurableRunner'.
data CheckpointStore m = CheckpointStore
  { csLoadBase    :: m (Either String (Maybe DurableRecord))
  , csSaveBase    :: DurableRecord -> m (Either String ())
  , csReadWal     :: m (Either String [WalEntry])
  , csAppendWal   :: WalEntry -> m (Either String ())
  , csTruncateWal :: m (Either String ())
  }

--------------------------------------------------------------------------------
-- In-Memory Store (for Testing & Simulation)
--------------------------------------------------------------------------------

data MemStoreState = MemStoreState
  { msBase :: !(Maybe DurableRecord)
  , msWal  :: ![WalEntry]
  }

-- | Create an in-memory 'CheckpointStore' backed by an 'IORef' (ideal for
-- deterministic tests and simulating restarts/migrations without disk I/O).
newMemoryStore :: IO (CheckpointStore IO)
newMemoryStore = do
  ref <- newIORef (MemStoreState Nothing [])
  pure (memoryStoreFromRef ref)

memoryStoreFromRef :: IORef MemStoreState -> CheckpointStore IO
memoryStoreFromRef ref = CheckpointStore
  { csLoadBase    = Right . msBase <$> readIORef ref
  , csSaveBase    = \rec -> do
      modifyIORef' ref (\st -> st { msBase = Just rec })
      pure (Right ())
  , csReadWal     = Right . reverse . msWal <$> readIORef ref
  , csAppendWal   = \entry -> do
      modifyIORef' ref (\st -> st { msWal = entry : msWal st })
      pure (Right ())
  , csTruncateWal = do
      modifyIORef' ref (\st -> st { msWal = [] })
      pure (Right ())
  }

--------------------------------------------------------------------------------
-- Crash-Safe File Journal Store (Atomic Rename + JSONL WAL)
--------------------------------------------------------------------------------

-- | File-backed durable store inside @dir@ storing:
--
-- * @snapshot.json@ (written via @snapshot.json.tmp@ + flush + atomic rename)
-- * @wal.jsonl@ (append-only newline-delimited JSON 'WalEntry' log)
--
-- Defaults to 'TruncateTornTail' recovery so an interrupted trailing write is
-- discarded safely while interior corruption still fails loudly.
fileJournalStore :: FilePath -> CheckpointStore IO
fileJournalStore = fileJournalStoreWith TruncateTornTail

-- | File-backed durable store with explicit 'WalRecoveryPolicy'.
fileJournalStoreWith :: WalRecoveryPolicy -> FilePath -> CheckpointStore IO
fileJournalStoreWith policy dir =
  let baseFile = dir </> "snapshot.json"
      tmpFile  = dir </> "snapshot.json.tmp"
      walFile  = dir </> "wal.jsonl"
  in CheckpointStore
       { csLoadBase = tryIO $ do
           exists <- doesFileExist baseFile
           if not exists
             then pure (Right Nothing)
             else do
               bs <- BL.readFile baseFile
               pure $ case Aeson.eitherDecode bs of
                 Left err  -> Left ("fileJournalStore: corrupt snapshot.json: " ++ err)
                 Right rec -> Right (Just rec)

       , csSaveBase = \rec -> tryIO $ do
           createDirectoryIfMissing True dir
           withBinaryFile tmpFile WriteMode $ \h -> do
             BL.hPut h (Aeson.encode rec)
             hFlush h
           renameFile tmpFile baseFile
           pure (Right ())

       , csReadWal = tryIO $ do
           exists <- doesFileExist walFile
           if not exists
             then pure (Right [])
             else do
               bs <- BL.readFile walFile
               pure (parseWalLines policy (filter (not . BL.null) (BL8.lines bs)))

       , csAppendWal = \entry -> tryIO $ do
           createDirectoryIfMissing True dir
           withBinaryFile walFile AppendMode $ \h -> do
             BL.hPut h (Aeson.encode entry <> BL8.pack "\n")
             hFlush h
           pure (Right ())

       , csTruncateWal = tryIO $ do
           createDirectoryIfMissing True dir
           withBinaryFile walFile WriteMode $ \h -> hFlush h
           pure (Right ())
       }
  where
    tryAny :: IO x -> IO (Either SomeException x)
    tryAny = try

    tryIO :: IO (Either String a) -> IO (Either String a)
    tryIO action = do
      res <- tryAny action
      pure $ case res of
        Left ex -> Left ("fileJournalStore I/O error: " ++ show ex)
        Right r -> r

parseWalLines :: WalRecoveryPolicy -> [BL.ByteString] -> Either String [WalEntry]
parseWalLines policy = go (1 :: Int) []
  where
    go _ acc [] = Right (reverse acc)
    go !lineNo acc [lastLine] =
      case Aeson.eitherDecode lastLine of
        Right entry -> Right (reverse (entry : acc))
        Left err -> case policy of
          TruncateTornTail -> Right (reverse acc)
          StrictWal ->
            Left ("WAL decode error on trailing line " ++ show lineNo ++ ": " ++ err)
    go !lineNo acc (line : rest) =
      case Aeson.eitherDecode line of
        Right entry -> go (lineNo + 1) (entry : acc) rest
        Left err ->
          Left ("WAL decode error on interior line " ++ show lineNo ++ ": " ++ err)

--------------------------------------------------------------------------------
-- Durable Runner Configuration & Recovery Metadata
--------------------------------------------------------------------------------

-- | Persistence, compaction, and automatic schema migration settings.
data DurableConfig = DurableConfig
  { dcPersistEvery :: !Int
    -- ^ Append a WAL entry every @k@ steps (@1@ = durable on every tick;
    -- @0@ = persist only on explicit 'flushDurable' or 'compactDurable').
  , dcCompactEvery :: !Int
    -- ^ Automatically compact into a fresh base snapshot and truncate the WAL
    -- after @N@ WAL entries (@0@ = manual compaction only).
  , dcMigration    :: !MigrationPlan
    -- ^ Declarative migration automatically applied on startup when the stored
    -- snapshot's 'csSchemaHash' differs from the target circuit's hash.
  }

-- | Default durable settings: persist every tick, compact every 64 WAL entries,
-- no schema migration.
defaultDurableConfig :: DurableConfig
defaultDurableConfig = DurableConfig
  { dcPersistEvery = 1
  , dcCompactEvery = 64
  , dcMigration    = emptyMigration
  }

-- | Telemetry describing how 'openDurable' initialized or recovered state.
data RecoveryInfo
  = FreshStart
    -- ^ No prior snapshot existed; initialized fresh base checkpoint at seq 0.
  | Recovered
      { riBaseSeq            :: !Word64
      , riReplayedWalEntries :: !Int
      , riFinalSeq           :: !Word64
      , riMigrated           :: !Bool
      }
    -- ^ Recovered from persisted base snapshot + WAL (with optional migration).
  deriving (Eq, Show)

-- | Stateful durable runner wrapping a compiled 'NamedSnapPSM' and its
-- 'CheckpointStore'.
data DurableRunner m a b = DurableRunner
  { drConfig        :: !DurableConfig
  , drStore         :: !(CheckpointStore m)
  , drMachine       :: !(NamedSnapPSM m a b)
  , drCurrentSeq    :: !Word64
  , drPersistedSnap :: !CircuitSnapshot
  , drPendingSteps  :: !Int
  , drWalCount      :: !Int
  , drRecovery      :: !RecoveryInfo
  }

-- | Current committed/executed sequence counter of a 'DurableRunner'.
durableSeq :: DurableRunner m a b -> Word64
durableSeq = drCurrentSeq

-- | Latest in-memory 'CircuitSnapshot' of a 'DurableRunner'.
durableSnapshot :: DurableRunner m a b -> CircuitSnapshot
durableSnapshot = checkpointNamedSnapshot . drMachine

-- | Underlying 'NamedSnapPSM' of a 'DurableRunner'.
durableMachine :: DurableRunner m a b -> NamedSnapPSM m a b
durableMachine = drMachine

-- | Startup recovery telemetry returned when 'openDurable' opened the runner.
durableRecoveryInfo :: DurableRunner m a b -> RecoveryInfo
durableRecoveryInfo = drRecovery

--------------------------------------------------------------------------------
-- Startup Recovery, Stepping, Flushing & Compaction
--------------------------------------------------------------------------------

-- | Open or recover a 'DurableRunner' from @store@ for @template@.
--
-- * On a fresh store, writes the initial base checkpoint at sequence @0@.
-- * On an existing store, replays all WAL entries with @weSeq > drSeq@ in
--   strictly contiguous sequence order.
-- * If the recovered snapshot's 'csSchemaHash' differs from @template@, runs
--   'dcMigration', restores atomically, and immediately compacts the upgraded
--   snapshot to the store so subsequent restarts are idempotent.
openDurable
  :: Monad m
  => DurableConfig
  -> CheckpointStore m
  -> NamedSnapPSM m a b
  -> m (Either String (DurableRunner m a b))
openDurable cfg store template = do
  eBase <- csLoadBase store
  case eBase of
    Left err -> pure (Left err)
    Right Nothing -> do
      let snap0 = checkpointNamedSnapshot template
          rec0  = DurableRecord 0 snap0
      eSave <- csSaveBase store rec0
      case eSave of
        Left err -> pure (Left err)
        Right () -> do
          eTrunc <- csTruncateWal store
          case eTrunc of
            Left err -> pure (Left err)
            Right () -> pure $ Right DurableRunner
              { drConfig        = cfg
              , drStore         = store
              , drMachine       = template
              , drCurrentSeq    = 0
              , drPersistedSnap = snap0
              , drPendingSteps  = 0
              , drWalCount      = 0
              , drRecovery      = FreshStart
              }
    Right (Just baseRec) -> do
      eWal <- csReadWal store
      case eWal of
        Left err -> pure (Left err)
        Right rawWal ->
          let relevantWal = filter (\e -> weSeq e > drSeq baseRec) rawWal
          in case replayWal (drSeq baseRec) (drBaseSnap baseRec) relevantWal of
               Left err -> pure (Left err)
               Right (finalSeq, recoveredSnap) ->
                 if csSchemaHash recoveredSnap == namedSchemaHash template
                   then case restoreNamedSnapshot recoveredSnap template of
                     Left err -> pure (Left err)
                     Right restoredMachine ->
                       pure $ Right DurableRunner
                         { drConfig        = cfg
                         , drStore         = store
                         , drMachine       = restoredMachine
                         , drCurrentSeq    = finalSeq
                         , drPersistedSnap = recoveredSnap
                         , drPendingSteps  = 0
                         , drWalCount      = length relevantWal
                         , drRecovery      = Recovered
                             { riBaseSeq            = drSeq baseRec
                             , riReplayedWalEntries = length relevantWal
                             , riFinalSeq           = finalSeq
                             , riMigrated           = False
                             }
                         }
                   else case migrateAndRestoreNamed (dcMigration cfg) recoveredSnap template of
                     Left err -> pure (Left ("openDurable auto-migration failed: " ++ err))
                     Right migratedMachine -> do
                       let migratedSnap = checkpointNamedSnapshot migratedMachine
                       eSave <- csSaveBase store (DurableRecord finalSeq migratedSnap)
                       case eSave of
                         Left err -> pure (Left err)
                         Right () -> do
                           eTrunc <- csTruncateWal store
                           case eTrunc of
                             Left err -> pure (Left err)
                             Right () -> pure $ Right DurableRunner
                               { drConfig        = cfg
                               , drStore         = store
                               , drMachine       = migratedMachine
                               , drCurrentSeq    = finalSeq
                               , drPersistedSnap = migratedSnap
                               , drPendingSteps  = 0
                               , drWalCount      = 0
                               , drRecovery      = Recovered
                                   { riBaseSeq            = drSeq baseRec
                                   , riReplayedWalEntries = length relevantWal
                                   , riFinalSeq           = finalSeq
                                   , riMigrated           = True
                                   }
                               }

replayWal
  :: Word64
  -> CircuitSnapshot
  -> [WalEntry]
  -> Either String (Word64, CircuitSnapshot)
replayWal seq0 snap0 = foldM stepOne (seq0, snap0)
  where
    stepOne (!curSeq, !curSnap) entry
      | weSeq entry /= curSeq + 1 =
          Left $ "WAL sequence gap: expected " ++ show (curSeq + 1)
            ++ ", got " ++ show (weSeq entry)
      | otherwise = do
          nextSnap <- applySnapshotDiff (weDelta entry) curSnap
          Right (weSeq entry, nextSnap)

-- | Step a 'DurableRunner' by one input, appending a delta WAL entry and/or
-- compacting according to 'DurableConfig'.
stepDurable
  :: Monad m
  => DurableRunner m a b
  -> a
  -> m (Either String (DurableRunner m a b, b))
stepDurable runner inp = do
  (m', out) <- stepNamedSnapPSM (drMachine runner) inp
  let !nextPending = drPendingSteps runner + 1
      !cfg         = drConfig runner
      !rMid        = runner
        { drMachine      = m'
        , drPendingSteps = nextPending
        }
  if dcPersistEvery cfg > 0 && nextPending >= dcPersistEvery cfg
    then do
      eFlushed <- flushDurable rMid
      case eFlushed of
        Left err -> pure (Left err)
        Right rFlushed ->
          if dcCompactEvery cfg > 0 && drWalCount rFlushed >= dcCompactEvery cfg
            then do
              eCompacted <- compactDurable rFlushed
              pure (fmap (\rc -> (rc, out)) eCompacted)
            else pure (Right (rFlushed, out))
    else pure (Right (rMid, out))

-- | Execute a sequence of inputs on a 'DurableRunner', short-circuiting on the
-- first persistence error.
execDurable
  :: Monad m
  => DurableRunner m a b
  -> [a]
  -> m (Either String (DurableRunner m a b, [b]))
execDurable runner0 = go runner0 []
  where
    go !r acc [] = pure (Right (r, reverse acc))
    go !r acc (x : xs) = do
      eRes <- stepDurable r x
      case eRes of
        Left err     -> pure (Left err)
        Right (r',y) -> go r' (y : acc) xs

-- | Flush any unpersisted in-memory state transitions to the WAL as a single
-- 'WalEntry'. No-op if no steps have executed since the last flush/compaction.
flushDurable
  :: Monad m
  => DurableRunner m a b
  -> m (Either String (DurableRunner m a b))
flushDurable runner
  | drPendingSteps runner == 0 = pure (Right runner)
  | otherwise = do
      let !nextSeq = drCurrentSeq runner + 1
          !curSnap = checkpointNamedSnapshot (drMachine runner)
          !delta   = diffSnapshots (drPersistedSnap runner) curSnap
      eAppend <- csAppendWal (drStore runner) (WalEntry nextSeq delta)
      case eAppend of
        Left err -> pure (Left err)
        Right () -> pure $ Right runner
          { drCurrentSeq    = nextSeq
          , drPersistedSnap = curSnap
          , drPendingSteps  = 0
          , drWalCount      = drWalCount runner + 1
          }

-- | Atomically compact the current state into a new base checkpoint and then
-- truncate the WAL (crash-safe write-base-before-truncate ordering).
compactDurable
  :: Monad m
  => DurableRunner m a b
  -> m (Either String (DurableRunner m a b))
compactDurable runner = do
  let !curSnap = checkpointNamedSnapshot (drMachine runner)
      !nextSeq = if drPendingSteps runner > 0 then drCurrentSeq runner + 1 else drCurrentSeq runner
  eSave <- csSaveBase (drStore runner) (DurableRecord nextSeq curSnap)
  case eSave of
    Left err -> pure (Left err)
    Right () -> do
      eTrunc <- csTruncateWal (drStore runner)
      case eTrunc of
        Left err -> pure (Left err)
        Right () -> pure $ Right runner
          { drCurrentSeq    = nextSeq
          , drPersistedSnap = curSnap
          , drPendingSteps  = 0
          , drWalCount      = 0
          }
