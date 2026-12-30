{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Effect
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Pure Outbox effect protocol and crash-safe idempotent effect journal
-- bridging deterministic state machine kernels with real-world external APIs
-- (exchange order routing, payment gateways, hardware actuators, LLM tools).
--
-- === Architecture: Pure Kernel + Journaled Shell
--
-- Instead of burying arbitrary 'IO' calls inside state transitions (which
-- breaks formal verification, GGPO rollback, DST simulation, and crash
-- idempotency), kernels accept @'KernelEvent' a res@ and emit pure
-- @['EffectIntent' cmd]@ values alongside outputs.
--
-- The outer 'DurableEffectRunner' assigns each intent a deterministic
-- 'EffectKey' (@seq:component:idx@) and executes a crash-safe 2-phase
-- protocol over 'EffectJournal':
--
-- 1. Log @'EffectPending'@ /before/ calling the external handler.
-- 2. Pass 'EffectKey' as the external idempotency token (e.g. @clientOrderId@).
-- 3. Log @'EffectCompleted'@ with the JSON result before feeding
--    @'EffectReply' key res@ back into the durable state machine.
-- 4. On restart after a crash:
--
--    * Already @'EffectCompleted'@ -> returns cached result immediately (zero
--      duplicate external calls).
--    * Left @'EffectPending'@ (crash mid-call) -> invokes 'ehReconcile' using
--      the exact 'EffectKey' to determine whether the external side effect
--      succeeded or never ran.
-----------------------------------------------------------------------------

module AFSM.Effect
  ( -- * Pure Outbox Protocol
    EffectTag(..)
  , EffectKey(..)
  , mkEffectKey
  , EffectIntent(..)
  , speculativeIntent
  , irreversibleIntent
  , KernelEvent(..)

    -- * Idempotent Effect Journal
  , EffectStatus(..)
  , EffectRecord(..)
  , EffectJournal(..)
  , newMemoryEffectJournal
  , fileEffectJournal
  , fileEffectJournalWith

    -- * External Handler & Reconciliation
  , ReconcileOutcome(..)
  , EffectHandler(..)
  , EffectStepReport(..)

    -- * Durable Effect Runner
  , DurableEffectConfig(..)
  , defaultDurableEffectConfig
  , DurableEffectRunner
  , openDurableEffect
  , durableEffectRunnerState
  , durableEffectJournalCache
  , stepDurableEffect
  , recoverPendingEffects
  ) where

import Control.Exception (SomeException, try)
import Data.Aeson (FromJSON(..), ToJSON(..), Value, (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GHC.Generics (Generic)
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>))
import System.IO (IOMode(..), hFlush, withBinaryFile)

import AFSM.Circuit
import AFSM.Durable

--------------------------------------------------------------------------------
-- Pure Outbox Protocol Types
--------------------------------------------------------------------------------

-- | Classifies whether an emitted command is safe to drop during speculative
-- rollback ('SpeculativeEffect') or represents an external commitment
-- ('IrreversibleEffect') requiring an idempotency key and commit fence.
data EffectTag
  = SpeculativeEffect
  | IrreversibleEffect
  deriving (Eq, Ord, Show, Generic)

instance ToJSON EffectTag
instance FromJSON EffectTag

-- | Deterministic idempotency key uniquely identifying a single emitted effect
-- intent across crashes and restarts.
newtype EffectKey = EffectKey { unEffectKey :: String }
  deriving (Eq, Ord, Show, Generic)

instance ToJSON EffectKey
instance FromJSON EffectKey

-- | Deterministically derive an 'EffectKey' from durable sequence number,
-- component name, and per-tick intent index.
mkEffectKey :: Word64 -> String -> Int -> EffectKey
mkEffectKey seqNo compName idx =
  EffectKey (show seqNo ++ ":" ++ compName ++ ":" ++ show idx)

-- | Pure command emitted by a state machine kernel.
data EffectIntent cmd = EffectIntent
  { eiComponent :: !String
  , eiTag       :: !EffectTag
  , eiCommand   :: !cmd
  } deriving (Eq, Show, Generic)

instance ToJSON cmd => ToJSON (EffectIntent cmd)
instance FromJSON cmd => FromJSON (EffectIntent cmd)

-- | Construct a reversible / speculative intent (e.g. client rendering/SFX).
speculativeIntent :: String -> cmd -> EffectIntent cmd
speculativeIntent comp cmd = EffectIntent comp SpeculativeEffect cmd

-- | Construct an irreversible external commitment intent (e.g. order/payment).
irreversibleIntent :: String -> cmd -> EffectIntent cmd
irreversibleIntent comp cmd = EffectIntent comp IrreversibleEffect cmd

-- | Unified input event fed into an effect-emitting pure kernel.
data KernelEvent a res
  = UserInput !a
  | EffectReply !EffectKey !res
  deriving (Eq, Show, Generic)

instance (ToJSON a, ToJSON res) => ToJSON (KernelEvent a res)
instance (FromJSON a, FromJSON res) => FromJSON (KernelEvent a res)

--------------------------------------------------------------------------------
-- Crash-Safe Effect Journal
--------------------------------------------------------------------------------

-- | Persisted lifecycle state of an external effect keyed by 'EffectKey'.
data EffectStatus
  = EffectPending !Value
    -- ^ Intent logged write-ahead before invoking external system.
  | EffectCompleted !Value !Value
    -- ^ External call succeeded with @(commandJSON, resultJSON)@.
  | EffectFailed !Value !String
    -- ^ External call terminated with a permanent failure.
  deriving (Eq, Show)

instance ToJSON EffectStatus where
  toJSON (EffectPending cmdV) = Aeson.object
    [ Key.fromString "status" .= ("pending" :: String)
    , Key.fromString "cmd"    .= cmdV
    ]
  toJSON (EffectCompleted cmdV resV) = Aeson.object
    [ Key.fromString "status" .= ("completed" :: String)
    , Key.fromString "cmd"    .= cmdV
    , Key.fromString "result" .= resV
    ]
  toJSON (EffectFailed cmdV err) = Aeson.object
    [ Key.fromString "status" .= ("failed" :: String)
    , Key.fromString "cmd"    .= cmdV
    , Key.fromString "error"  .= err
    ]

instance FromJSON EffectStatus where
  parseJSON = Aeson.withObject "EffectStatus" $ \obj -> do
    st <- obj .: Key.fromString "status"
    cmdV <- obj .: Key.fromString "cmd"
    case (st :: String) of
      "pending"   -> pure (EffectPending cmdV)
      "completed" -> EffectCompleted cmdV <$> obj .: Key.fromString "result"
      "failed"    -> EffectFailed cmdV <$> obj .: Key.fromString "error"
      other       -> fail ("Unknown EffectStatus: " ++ other)

-- | One append-only log record in an 'EffectJournal'.
data EffectRecord = EffectRecord
  { erKey    :: !EffectKey
  , erStatus :: !EffectStatus
  } deriving (Eq, Show)

instance ToJSON EffectRecord where
  toJSON r = Aeson.object
    [ Key.fromString "key"    .= erKey r
    , Key.fromString "status" .= erStatus r
    ]

instance FromJSON EffectRecord where
  parseJSON = Aeson.withObject "EffectRecord" $ \obj -> do
    k <- obj .: Key.fromString "key"
    s <- obj .: Key.fromString "status"
    pure (EffectRecord k s)

-- | Pluggable append-only journal persisting effect intents and results.
data EffectJournal m = EffectJournal
  { ejLoadAll :: m (Either String (Map EffectKey EffectStatus))
  , ejAppend  :: EffectRecord -> m (Either String ())
  }

-- | Create an in-memory 'EffectJournal' backed by an 'IORef' (for deterministic
-- testing and simulated crashes).
newMemoryEffectJournal :: IO (EffectJournal IO)
newMemoryEffectJournal = do
  ref <- newIORef ([] :: [EffectRecord])
  pure (memJournalFromRef ref)

memJournalFromRef :: IORef [EffectRecord] -> EffectJournal IO
memJournalFromRef ref = EffectJournal
  { ejLoadAll = do
      recs <- reverse <$> readIORef ref
      pure (Right (List.foldl' (\m r -> Map.insert (erKey r) (erStatus r) m) Map.empty recs))
  , ejAppend = \rec -> do
      modifyIORef' ref (rec :)
      pure (Right ())
  }

-- | File-backed JSONL effect journal stored at @dir </> "effects.jsonl"@ with
-- 'TruncateTornTail' crash resilience.
fileEffectJournal :: FilePath -> EffectJournal IO
fileEffectJournal = fileEffectJournalWith TruncateTornTail

-- | File-backed JSONL effect journal with explicit 'WalRecoveryPolicy'.
fileEffectJournalWith :: WalRecoveryPolicy -> FilePath -> EffectJournal IO
fileEffectJournalWith policy dir =
  let journalPath = dir </> "effects.jsonl"
  in EffectJournal
       { ejLoadAll = tryIO $ do
           exists <- doesFileExist journalPath
           if not exists
             then pure (Right Map.empty)
             else do
               bs <- BL.readFile journalPath
               pure $ case parseRecords policy (filter (not . BL.null) (BL8.lines bs)) of
                 Left err   -> Left err
                 Right recs -> Right (List.foldl' (\m r -> Map.insert (erKey r) (erStatus r) m) Map.empty recs)
       , ejAppend = \rec -> tryIO $ do
           createDirectoryIfMissing True dir
           withBinaryFile journalPath AppendMode $ \h -> do
             BL.hPut h (Aeson.encode rec <> BL8.pack "\n")
             hFlush h
           pure (Right ())
       }
  where
    tryAny :: IO x -> IO (Either SomeException x)
    tryAny = try

    tryIO :: IO (Either String a) -> IO (Either String a)
    tryIO act = do
      res <- tryAny act
      pure $ case res of
        Left ex -> Left ("fileEffectJournal I/O error: " ++ show ex)
        Right r -> r

parseRecords :: WalRecoveryPolicy -> [BL.ByteString] -> Either String [EffectRecord]
parseRecords policy = go (1 :: Int) []
  where
    go _ acc [] = Right (reverse acc)
    go !lineNo acc [lastLine] =
      case Aeson.eitherDecode lastLine of
        Right r -> Right (reverse (r : acc))
        Left err -> case policy of
          TruncateTornTail -> Right (reverse acc)
          StrictWal -> Left ("EffectJournal decode error on trailing line " ++ show lineNo ++ ": " ++ err)
    go !lineNo acc (line : rest) =
      case Aeson.eitherDecode line of
        Right r  -> go (lineNo + 1) (r : acc) rest
        Left err -> Left ("EffectJournal decode error on interior line " ++ show lineNo ++ ": " ++ err)

--------------------------------------------------------------------------------
-- External Effect Handler & Reconciliation
--------------------------------------------------------------------------------

-- | Outcome returned by 'ehReconcile' when recovering an in-flight
-- 'EffectPending' record after a crash.
data ReconcileOutcome res
  = ReconciledResult !res
    -- ^ External system confirmed the command already completed with @res@.
  | ReconciledNotExecuted
    -- ^ External system confirmed the command never ran; safe to call 'ehExecute'.
  | ReconciledFailed !String
    -- ^ External system confirmed permanent failure.
  deriving (Eq, Show)

-- | External side-effect executor paired with a crash reconciliation query.
data EffectHandler cmd res = EffectHandler
  { ehExecute   :: EffectKey -> cmd -> IO (Either String res)
  , ehReconcile :: EffectKey -> cmd -> IO (ReconcileOutcome res)
  }

-- | Telemetry summarizing one 'stepDurableEffect' execution.
data EffectStepReport b = EffectStepReport
  { esrPrimaryOutput  :: !b
  , esrReplyOutputs   :: ![b]
  , esrExecutedKeys   :: ![EffectKey]
  , esrReplayedKeys   :: ![EffectKey]
  , esrReconciledKeys :: ![EffectKey]
  } deriving (Eq, Show)

--------------------------------------------------------------------------------
-- Durable Effect Runner
--------------------------------------------------------------------------------

-- | Configuration for 'DurableEffectRunner'.
data DurableEffectConfig = DurableEffectConfig
  { decDurableCfg   :: !DurableConfig
  , decMaxReplyHops :: !Int
    -- ^ Maximum cascading @EffectReply -> new EffectIntent@ depth per user step.
  }

-- | Sensible default durable effect configuration (persist every tick, up to 8
-- cascading effect reply hops).
defaultDurableEffectConfig :: DurableEffectConfig
defaultDurableEffectConfig = DurableEffectConfig
  { decDurableCfg   = defaultDurableConfig
  , decMaxReplyHops = 8
  }

-- | Crash-safe durable runner combining 'DurableRunner' (state WAL +
-- compaction + auto-migration) with 'EffectJournal' (2-phase idempotency &
-- reconciliation).
data DurableEffectRunner a b cmd res = DurableEffectRunner
  { derConfig  :: !DurableEffectConfig
  , derRunner  :: !(DurableRunner IO (KernelEvent a res) (b, [EffectIntent cmd]))
  , derJournal :: !(EffectJournal IO)
  , derCache   :: !(Map EffectKey EffectStatus)
  , derHandler :: !(EffectHandler cmd res)
  }

-- | Access the underlying 'DurableRunner' state (sequence, snapshot, recovery info).
durableEffectRunnerState
  :: DurableEffectRunner a b cmd res
  -> DurableRunner IO (KernelEvent a res) (b, [EffectIntent cmd])
durableEffectRunnerState = derRunner

-- | Inspect the loaded in-memory map of persisted 'EffectStatus' entries.
durableEffectJournalCache :: DurableEffectRunner a b cmd res -> Map EffectKey EffectStatus
durableEffectJournalCache = derCache

-- | Open or recover a 'DurableEffectRunner' from durable state and effect
-- journals.
openDurableEffect
  :: DurableEffectConfig
  -> CheckpointStore IO
  -> EffectJournal IO
  -> EffectHandler cmd res
  -> NamedSnapPSM IO (KernelEvent a res) (b, [EffectIntent cmd])
  -> IO (Either String (DurableEffectRunner a b cmd res))
openDurableEffect cfg store journal handler template = do
  eRunner <- openDurable (decDurableCfg cfg) store template
  case eRunner of
    Left err -> pure (Left err)
    Right runner -> do
      eCache <- ejLoadAll journal
      case eCache of
        Left err -> pure (Left err)
        Right cache -> pure $ Right DurableEffectRunner
          { derConfig  = cfg
          , derRunner  = runner
          , derJournal = journal
          , derCache   = cache
          , derHandler = handler
          }

data DispatchOutcome res
  = DispatchedFresh !res
  | DispatchedReplayed !res
  | DispatchedReconciled !res

dispatchIntent
  :: (ToJSON cmd, FromJSON res, ToJSON res)
  => DurableEffectRunner a b cmd res
  -> EffectKey
  -> cmd
  -> IO (Either String (DurableEffectRunner a b cmd res, DispatchOutcome res))
dispatchIntent der key cmd =
  case Map.lookup key (derCache der) of
    Just (EffectCompleted _ resV) ->
      case Aeson.fromJSON resV of
        Aeson.Error err -> pure (Left ("Cached EffectCompleted decode error for " ++ unEffectKey key ++ ": " ++ err))
        Aeson.Success r -> pure (Right (der, DispatchedReplayed r))
    Just (EffectFailed _ err) ->
      pure (Left ("Effect " ++ unEffectKey key ++ " previously failed permanently: " ++ err))
    Just (EffectPending cmdV) -> do
      recOutcome <- ehReconcile (derHandler der) key cmd
      case recOutcome of
        ReconciledResult res -> do
          let st = EffectCompleted cmdV (Aeson.toJSON res)
          eApp <- ejAppend (derJournal der) (EffectRecord key st)
          case eApp of
            Left err -> pure (Left err)
            Right () -> pure (Right (der { derCache = Map.insert key st (derCache der) }, DispatchedReconciled res))
        ReconciledFailed err -> do
          let st = EffectFailed cmdV err
          _ <- ejAppend (derJournal der) (EffectRecord key st)
          pure (Left ("Effect reconciliation failed for " ++ unEffectKey key ++ ": " ++ err))
        ReconciledNotExecuted ->
          executeFresh der key cmdV cmd
    Nothing -> do
      let cmdV = Aeson.toJSON cmd
          pend = EffectPending cmdV
      ePend <- ejAppend (derJournal der) (EffectRecord key pend)
      case ePend of
        Left err -> pure (Left err)
        Right () ->
          executeFresh (der { derCache = Map.insert key pend (derCache der) }) key cmdV cmd
  where
    executeFresh der1 k cmdV c = do
      eRes <- ehExecute (derHandler der1) k c
      case eRes of
        Left err -> do
          let st = EffectFailed cmdV err
          _ <- ejAppend (derJournal der1) (EffectRecord k st)
          pure (Left ("Effect execution failed for " ++ unEffectKey k ++ ": " ++ err))
        Right res -> do
          let st = EffectCompleted cmdV (Aeson.toJSON res)
          eApp <- ejAppend (derJournal der1) (EffectRecord k st)
          case eApp of
            Left err -> pure (Left err)
            Right () ->
              pure (Right (der1 { derCache = Map.insert k st (derCache der1) }, DispatchedFresh res))

-- | Step the kernel on @UserInput a@, execute all emitted 'EffectIntent's
-- idempotently via the 2-phase journal, and feed their 'EffectReply' results
-- back into the durable state machine.
stepDurableEffect
  :: (ToJSON cmd, FromJSON res, ToJSON res)
  => DurableEffectRunner a b cmd res
  -> a
  -> IO (Either String (DurableEffectRunner a b cmd res, EffectStepReport b))
stepDurableEffect der0 inp = do
  let !baseSeq = durableSeq (derRunner der0)
  eStep <- stepDurable (derRunner der0) (UserInput inp)
  case eStep of
    Left err -> pure (Left err)
    Right (runner1, (primaryOut, intents0)) ->
      let der1 = der0 { derRunner = runner1 }
          keyed0 =
            [ (mkEffectKey baseSeq (eiComponent it) idx, eiCommand it)
            | (idx, it) <- zip [0 ..] intents0
            ]
      in processQueue (decMaxReplyHops (derConfig der1)) der1 keyed0 [] [] [] [] primaryOut
  where
    processQueue _ der [] revOuts revExec revRep revRec primaryOut =
      pure $ Right
        ( der
        , EffectStepReport
            { esrPrimaryOutput  = primaryOut
            , esrReplyOutputs   = reverse revOuts
            , esrExecutedKeys   = reverse revExec
            , esrReplayedKeys   = reverse revRep
            , esrReconciledKeys = reverse revRec
            }
        )
    processQueue !hopsLeft der ((key, cmd) : rest) revOuts revExec revRep revRec primaryOut = do
      eDisp <- dispatchIntent der key cmd
      case eDisp of
        Left err -> pure (Left err)
        Right (der1, outcome) -> do
          let (res, revExec', revRep', revRec') = case outcome of
                DispatchedFresh r      -> (r, key : revExec, revRep, revRec)
                DispatchedReplayed r   -> (r, revExec, key : revRep, revRec)
                DispatchedReconciled r -> (r, revExec, revRep, key : revRec)
              !replyBaseSeq = durableSeq (derRunner der1)
          eReply <- stepDurable (derRunner der1) (EffectReply key res)
          case eReply of
            Left err -> pure (Left err)
            Right (runner2, (replyOut, followUps)) ->
              if not (null followUps) && hopsLeft <= 0
                then pure (Left "stepDurableEffect: exceeded decMaxReplyHops cascading effect limit")
                else
                  let der2 = der1 { derRunner = runner2 }
                      nextKeyed =
                        [ (mkEffectKey replyBaseSeq (eiComponent it) idx, eiCommand it)
                        | (idx, it) <- zip [0 ..] followUps
                        ]
                  in processQueue (hopsLeft - 1) der2 (rest ++ nextKeyed) (replyOut : revOuts) revExec' revRep' revRec' primaryOut

-- | Reconcile all orphaned 'EffectPending' intents remaining in the journal
-- after a mid-flight crash, feeding their reconciled 'EffectReply' results
-- back into the durable state machine.
recoverPendingEffects
  :: (FromJSON cmd, ToJSON cmd, FromJSON res, ToJSON res)
  => DurableEffectRunner a b cmd res
  -> IO (Either String (DurableEffectRunner a b cmd res, [(EffectKey, b)]))
recoverPendingEffects der0 =
  let pendingList =
        [ (k, cmdV)
        | (k, EffectPending cmdV) <- Map.toAscList (derCache der0)
        ]
  in go der0 pendingList []
  where
    go der [] acc = pure (Right (der, reverse acc))
    go der ((k, cmdV) : rest) acc =
      case Aeson.fromJSON cmdV of
        Aeson.Error err ->
          pure (Left ("recoverPendingEffects: failed to decode pending cmd for " ++ unEffectKey k ++ ": " ++ err))
        Aeson.Success cmd -> do
          eDisp <- dispatchIntent der k cmd
          case eDisp of
            Left err -> pure (Left err)
            Right (der1, outcome) -> do
              let res = case outcome of
                    DispatchedFresh r      -> r
                    DispatchedReplayed r   -> r
                    DispatchedReconciled r -> r
              eStep <- stepDurable (derRunner der1) (EffectReply k res)
              case eStep of
                Left err -> pure (Left err)
                Right (runner2, (out, _)) ->
                  go (der1 { derRunner = runner2 }) rest ((k, out) : acc)
