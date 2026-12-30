{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Circuit.Concurrent
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (GADTs, RankNTypes, GHC Concurrency)
--
-- Unified single-source circuit partitioning and consistent global snapshots
-- bridging "AFSM.Circuit" and "AFSM.Concurrent".
--
-- === Write Once, Verify Purely, Run Concurrently
--
-- A single 'StagedCircuit' definition can be:
--
-- 1. __Flattened & verified deterministically__ via 'flattenStagedCircuit',
--    'compileVerifiedPureStaged', "AFSM.Verify", "AFSM.Trace", and
--    "AFSM.Debug.HTML".
-- 2. __Spawned as a multi-threaded backpressured STM pipeline__ via
--    'startConcurrentStaged' or hot-started from a persisted checkpoint via
--    'startConcurrentStagedFromSnapshot'.
-- 3. __Snapshotted without stopping the world__ via 'triggerBarrierCheckpoint':
--    injects a Chandy-Lamport / Flink-style 'BarrierMsg' epoch marker that
--    travels strictly FIFO through sequential pipes and aligns atomically
--    across parallel/fanout diamond branches, assembling a globally consistent
--    'CircuitSnapshot' whose 'csSchemaHash' and 'componentKeys' match
--    'compilePureStaged' bit-for-bit!
-----------------------------------------------------------------------------

module AFSM.Circuit.Concurrent
  ( -- * Staged Circuit Topology
    BoundaryPolicy(..)
  , StagedCircuit(..)
  , stage
  , pipeBounded
  , parStages
  , fanoutStages
  , hoistSnapCircuit
  , hoistStagedCircuit

    -- * Single-Source Pure Flattening & Deterministic Compilation
  , flattenStagedCircuit
  , stagedSchemaHash
  , stagedComponentKeys
  , stagedStageNames
  , compilePureStaged
  , compileVerifiedPureStaged
  , restoreStagedCircuitFrom

    -- * Multi-Threaded Pipeline & Epoch Barrier Global Snapshots
  , PipelineStats(..)
  , ConcurrentPipeline
  , startConcurrentStaged
  , startConcurrentStagedFromSnapshot
  , withConcurrentStaged
  , pipelineStats
  , feedPipeline
  , closePipelineInput
  , readPipelineOutput
  , drainPipelineOutputs
  , triggerBarrierCheckpoint
  , triggerBarrierCheckpointTimeout
  , inspectPipelineLiveStates
  , waitConcurrentPipeline
  , stopConcurrentPipeline
  , cancelConcurrentPipeline
  ) where

import Control.Concurrent (ThreadId, forkIO, killThread, newEmptyMVar, putMVar, readMVar, rtsSupportsBoundThreads)
import Control.Concurrent.STM
  ( STM
  , TVar
  , atomically
  , modifyTVar'
  , newTVarIO
  , readTVar
  , readTVarIO
  , registerDelay
  , retry
  , writeTVar
  )
import Control.Exception (SomeException, bracket, mask, try)
import Control.Monad (forM_, void)
import Control.Monad.Fix (MonadFix)
import Control.Monad.Trans.State.Strict (StateT(..), evalStateT, get, put)
import Data.Aeson (Value)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (isJust)
import qualified Data.Set as Set
import Data.Word (Word64)
import Numeric.Natural (Natural)

import AFSM.Circuit
import AFSM.Circuit.Causality (CausalityIssue, analyzeCausality, crIssues)
import AFSM.Circuit.Optimize (compileOptimizedNamedSnapCircuit)
import AFSM.Concurrent
  ( BoundedChan
  , closeBoundedChan
  , closeBoundedChanIO
  , drainBoundedChan
  , isClosedBoundedChan
  , newBoundedChan
  , readBoundedChan
  , readBoundedChanIO
  , writeBoundedChan
  , writeBoundedChanUntil
  )
import AFSM.Snapshot (hoistSnapPSM)

--------------------------------------------------------------------------------
-- StagedCircuit Topology GADT
--------------------------------------------------------------------------------

-- | Channel boundary policy inserted between concurrent stages.
data BoundaryPolicy
  = BoundedBoundary !Natural -- ^ Backpressured FIFO 'BoundedChan' of capacity @max 1 cap@.
  deriving (Eq, Show)

-- | A circuit explicitly partitioned into concurrent worker stages while
-- retaining a single-source-of-truth 'SnapCircuit' semantics.
data StagedCircuit m a b where
  SStage
    :: !String
    -> !(SnapCircuit m a b)
    -> StagedCircuit m a b
  SPipe
    :: !BoundaryPolicy
    -> !(StagedCircuit m a b)
    -> !(StagedCircuit m b c)
    -> StagedCircuit m a c
  SParStages
    :: !(StagedCircuit m a b)
    -> !(StagedCircuit m c d)
    -> StagedCircuit m (a, c) (b, d)
  SFanoutStages
    :: !(StagedCircuit m a b)
    -> !(StagedCircuit m a c)
    -> StagedCircuit m a (b, c)

-- | Lift a named 'SnapCircuit' into a single concurrent execution stage.
stage :: String -> SnapCircuit m a b -> StagedCircuit m a b
stage = SStage

-- | Connect two concurrent stages with a backpressured 'BoundedChan' boundary
-- of capacity @cap@.
pipeBounded :: Natural -> StagedCircuit m a b -> StagedCircuit m b c -> StagedCircuit m a c
pipeBounded cap = SPipe (BoundedBoundary (max 1 cap))

-- | Run two stages concurrently on independent pair wires @(a, c) -> (b, d)@
-- with atomic lockstep barrier alignment at the join boundary.
parStages :: StagedCircuit m a b -> StagedCircuit m c d -> StagedCircuit m (a, c) (b, d)
parStages = SParStages

-- | Broadcast each input (and Epoch Barrier) concurrently to two independent
-- stages and join their paired outputs @(b, c)@ with atomic barrier alignment.
fanoutStages :: StagedCircuit m a b -> StagedCircuit m a c -> StagedCircuit m a (b, c)
fanoutStages = SFanoutStages

-- | Change the underlying monad of every primitive inside a 'SnapCircuit'.
hoistSnapCircuit :: (forall x. m x -> n x) -> SnapCircuit m a b -> SnapCircuit n a b
hoistSnapCircuit _ CId                = CId
hoistSnapCircuit _ (CArr lbl fn)      = CArr lbl fn
hoistSnapCircuit _ (CWire op)         = CWire op
hoistSnapCircuit nat (CPrim nm p)     = CPrim nm (hoistSnapPSM nat p)
hoistSnapCircuit nat (CMoore nm p)    = CMoore nm (hoistSnapPSM nat p)
hoistSnapCircuit nat (CSeq c1 c2)     = CSeq (hoistSnapCircuit nat c1) (hoistSnapCircuit nat c2)
hoistSnapCircuit nat (CFirst c)       = CFirst (hoistSnapCircuit nat c)
hoistSnapCircuit nat (CSecond c)      = CSecond (hoistSnapCircuit nat c)
hoistSnapCircuit nat (CPar c1 c2)     = CPar (hoistSnapCircuit nat c1) (hoistSnapCircuit nat c2)
hoistSnapCircuit nat (CFanout c1 c2)  = CFanout (hoistSnapCircuit nat c1) (hoistSnapCircuit nat c2)
hoistSnapCircuit nat (CLeft c)        = CLeft (hoistSnapCircuit nat c)
hoistSnapCircuit nat (CRight c)       = CRight (hoistSnapCircuit nat c)
hoistSnapCircuit nat (CChoice c1 c2)  = CChoice (hoistSnapCircuit nat c1) (hoistSnapCircuit nat c2)
hoistSnapCircuit nat (CFanin c1 c2)   = CFanin (hoistSnapCircuit nat c1) (hoistSnapCircuit nat c2)
hoistSnapCircuit nat (CLoop nm body)  = CLoop nm (hoistSnapCircuit nat body)

-- | Change the underlying monad of every stage inside a 'StagedCircuit' (for
-- example lifting a purely verified @StagedCircuit Identity a b@ to @IO@ via
-- @pure . runIdentity@).
hoistStagedCircuit :: (forall x. m x -> n x) -> StagedCircuit m a b -> StagedCircuit n a b
hoistStagedCircuit nat (SStage nm c)         = SStage nm (hoistSnapCircuit nat c)
hoistStagedCircuit nat (SPipe pol s1 s2)     = SPipe pol (hoistStagedCircuit nat s1) (hoistStagedCircuit nat s2)
hoistStagedCircuit nat (SParStages s1 s2)    = SParStages (hoistStagedCircuit nat s1) (hoistStagedCircuit nat s2)
hoistStagedCircuit nat (SFanoutStages s1 s2) = SFanoutStages (hoistStagedCircuit nat s1) (hoistStagedCircuit nat s2)

--------------------------------------------------------------------------------
-- Single-Source Flattening, Deterministic Compilation & Snapshot Restore
--------------------------------------------------------------------------------

-- | Flatten a 'StagedCircuit' into its exact semantically equivalent
-- single-threaded 'SnapCircuit'.
flattenStagedCircuit :: StagedCircuit m a b -> SnapCircuit m a b
flattenStagedCircuit (SStage _ c)         = c
flattenStagedCircuit (SPipe _ s1 s2)      = CSeq (flattenStagedCircuit s1) (flattenStagedCircuit s2)
flattenStagedCircuit (SParStages s1 s2)   = CPar (flattenStagedCircuit s1) (flattenStagedCircuit s2)
flattenStagedCircuit (SFanoutStages s1 s2) = CFanout (flattenStagedCircuit s1) (flattenStagedCircuit s2)

-- | Canonical stateful schema hash shared identically by pure execution and
-- concurrent Epoch Barrier global snapshots.
stagedSchemaHash :: StagedCircuit m a b -> String
stagedSchemaHash = circuitSchemaHash . flattenStagedCircuit

-- | Globally disambiguated component keys matching 'flattenStagedCircuit'.
stagedComponentKeys :: StagedCircuit m a b -> [String]
stagedComponentKeys = componentKeys . flattenStagedCircuit

-- | Raw stage names in left-to-right structural order.
stagedStageNames :: StagedCircuit m a b -> [String]
stagedStageNames = flip go []
  where
    go :: StagedCircuit m x y -> [String] -> [String]
    go (SStage nm _) acc         = nm : acc
    go (SPipe _ s1 s2) acc       = go s1 (go s2 acc)
    go (SParStages s1 s2) acc    = go s1 (go s2 acc)
    go (SFanoutStages s1 s2) acc = go s1 (go s2 acc)

-- | Disambiguate duplicate stage names using @#1@, @#2@, ... for live stage
-- inspection maps.
disambiguateStageNames :: [String] -> [String]
disambiguateStageNames names =
  let counts = List.foldl' (\m n -> Map.insertWith (+) n (1 :: Int) m) Map.empty names
      used0  = Set.fromList names
      go [] _ _ acc = reverse acc
      go (nm : rest) used nextMap acc
        | Map.findWithDefault 0 nm counts <= 1 = go rest used nextMap (nm : acc)
        | otherwise =
            let start = Map.findWithDefault (1 :: Int) nm nextMap
                (chosen, nextK) = pickFree nm used start
            in go rest (Set.insert chosen used) (Map.insert nm nextK nextMap) (chosen : acc)
      pickFree nm used !k =
        let cand = nm ++ "#" ++ show k
        in if Set.member cand used then pickFree nm used (k + 1) else (cand, k + 1)
  in go names used0 Map.empty []

-- | Compile a 'StagedCircuit' into a single-threaded deterministic
-- 'NamedSnapPSM' for unit testing, model checking, and time-travel debugging.
compilePureStaged :: MonadFix m => StagedCircuit m a b -> NamedSnapPSM m a b
compilePureStaged = compileOptimizedNamedSnapCircuit . flattenStagedCircuit

-- | Run static causality verification before compiling a 'StagedCircuit' into
-- a single-threaded 'NamedSnapPSM'.
compileVerifiedPureStaged
  :: MonadFix m
  => StagedCircuit m a b
  -> Either [CausalityIssue] (NamedSnapPSM m a b)
compileVerifiedPureStaged staged =
  let flat = flattenStagedCircuit staged
  in case crIssues (analyzeCausality flat) of
       []     -> Right (compileOptimizedNamedSnapCircuit flat)
       issues -> Left issues

-- | Strictly validate a global 'CircuitSnapshot' (whose hash and keys match
-- 'flattenStagedCircuit') and restore every leaf stage's component states.
restoreStagedCircuitFrom
  :: CircuitSnapshot
  -> StagedCircuit m a b
  -> Either String (StagedCircuit m a b)
restoreStagedCircuitFrom snap staged = do
  let flat         = flattenStagedCircuit staged
      expectedHash = circuitSchemaHash flat
      globalKeys   = componentKeys flat
      expectedSet  = Set.fromList globalKeys
      actualSet    = Map.keysSet (csEntries snap)
      missing      = Set.difference expectedSet actualSet
      extra        = Set.difference actualSet expectedSet
  if csVersion snap /= circuitSnapshotVersion
    then Left ("restoreStagedCircuitFrom: version mismatch: expected "
                 ++ show circuitSnapshotVersion ++ ", got " ++ show (csVersion snap))
    else if csSchemaHash snap /= expectedHash
      then Left ("restoreStagedCircuitFrom: schema hash mismatch: expected "
                   ++ expectedHash ++ ", got " ++ csSchemaHash snap)
      else if not (Set.null missing) || not (Set.null extra)
        then Left ("restoreStagedCircuitFrom: component key mismatch: missing="
                     ++ show (Set.toAscList missing) ++ ", extra=" ++ show (Set.toAscList extra))
        else evalStateT (go staged) globalKeys
  where
    go :: StagedCircuit n x y -> StateT [String] (Either String) (StagedCircuit n x y)
    go (SStage nm c) = do
      remKeys <- get
      let localKeys = componentKeys c
          kCount    = length localKeys
          (myGlobalKeys, restKeys) = splitAt kCount remKeys
      put restKeys
      if length myGlobalKeys /= kCount
        then StateT $ \_ -> Left ("restoreStagedCircuitFrom: key slice mismatch in stage '" ++ nm ++ "'")
        else do
          localEntries <- StateT $ \st ->
            case traverse (\gk -> case Map.lookup gk (csEntries snap) of
                                    Nothing -> Left ("Missing snapshot entry '" ++ gk ++ "'")
                                    Just v  -> Right v) myGlobalKeys of
              Left err   -> Left err
              Right vals -> Right (Map.fromList (zip localKeys vals), st)
          let localSnap = CircuitSnapshot
                { csVersion    = circuitSnapshotVersion
                , csSchemaHash = circuitSchemaHash c
                , csEntries    = localEntries
                }
          c' <- StateT $ \st -> fmap (\x -> (x, st)) (restoreSnapCircuitFrom localSnap c)
          pure (SStage nm c')
    go (SPipe pol s1 s2) = SPipe pol <$> go s1 <*> go s2
    go (SParStages s1 s2) = SParStages <$> go s1 <*> go s2
    go (SFanoutStages s1 s2) = SFanoutStages <$> go s1 <*> go s2

--------------------------------------------------------------------------------
-- Internal Epoch Barrier Protocol & Multi-Threaded Pipeline Runtime
--------------------------------------------------------------------------------

data StageEnvelope a
  = DataMsg !a
  | BarrierMsg !Word64

-- | Static metadata summary of a running 'ConcurrentPipeline'.
data PipelineStats = PipelineStats
  { psStageNames    :: ![String]
  , psStageCount    :: !Int
  , psSchemaHash    :: !String
  , psComponentKeys :: ![String]
  } deriving (Eq, Show)

data WorkerHandle = WorkerHandle
  { whThreadId :: !ThreadId
  , whWait     :: !(IO (Either SomeException ()))
  }

data PipelineCoord = PipelineCoord
  { pcSchemaHash     :: !String
  , pcTotalStages    :: !Int
  , pcStopVar        :: !(TVar Bool)
  , pcAbortVar       :: !(TVar (Maybe String))
  , pcActiveStages   :: !(TVar Int)
  , pcNextEpoch      :: !(TVar Word64)
  , pcEpochPartials  :: !(TVar (Map Word64 (Map Int (Map String Value))))
  , pcCompletedSnaps :: !(TVar (Map Word64 CircuitSnapshot))
  , pcLiveStageSnaps :: !(TVar (Map String (Map String Value)))
  }

-- | Running multi-threaded concurrent pipeline compiled from a 'StagedCircuit'.
data ConcurrentPipeline a b = ConcurrentPipeline
  { cpStats    :: !PipelineStats
  , cpCoord    :: !PipelineCoord
  , cpInChan   :: !(BoundedChan (StageEnvelope a))
  , cpOutChan  :: !(BoundedChan b)
  , cpWorkers  :: ![WorkerHandle]
  }

shouldAbortSTM :: PipelineCoord -> STM Bool
shouldAbortSTM coord = do
  stopped <- readTVar (pcStopVar coord)
  aborted <- readTVar (pcAbortVar coord)
  pure (stopped || isJust aborted)

recordAbortSTM :: PipelineCoord -> String -> STM ()
recordAbortSTM coord msg = do
  cur <- readTVar (pcAbortVar coord)
  case cur of
    Nothing -> writeTVar (pcAbortVar coord) (Just msg)
    Just _  -> pure ()

spawnWorker :: PipelineCoord -> IO () -> IO () -> IO WorkerHandle
spawnWorker coord body cleanup = do
  doneVar <- newEmptyMVar
  let tryAny :: IO x -> IO (Either SomeException x)
      tryAny = try
  tid <- mask $ \restore -> forkIO $ do
    res <- tryAny (restore body)
    case res of
      Left ex -> atomically (recordAbortSTM coord ("Worker exception: " ++ show ex))
      Right () -> pure ()
    cleanRes <- tryAny cleanup
    let finalRes = case (res, cleanRes) of
          (Left e,   _)        -> Left e
          (Right (), Left ce)  -> Left ce
          (Right (), Right ()) -> Right ()
    putMVar doneVar finalRes
  pure (WorkerHandle tid (readMVar doneVar))

remapSnapshotEntries :: [(String, String)] -> CircuitSnapshot -> Map String Value
remapSnapshotEntries keyMap snap =
  Map.fromList
    [ (globK, val)
    | (locK, globK) <- keyMap
    , Just val <- [Map.lookup locK (csEntries snap)]
    ]

recordBarrierPartialSTM
  :: PipelineCoord
  -> Int
  -> Map String Value
  -> Word64
  -> STM ()
recordBarrierPartialSTM coord stageIdx entries epoch = do
  partials <- readTVar (pcEpochPartials coord)
  let perStage = Map.insert stageIdx entries (Map.findWithDefault Map.empty epoch partials)
  if Map.size perStage == pcTotalStages coord
    then do
      let merged   = Map.unions (Map.elems perStage)
          fullSnap = CircuitSnapshot
            { csVersion    = circuitSnapshotVersion
            , csSchemaHash = pcSchemaHash coord
            , csEntries    = merged
            }
      writeTVar (pcEpochPartials coord) (Map.delete epoch partials)
      modifyTVar' (pcCompletedSnaps coord) (Map.insert epoch fullSnap)
    else
      writeTVar (pcEpochPartials coord) (Map.insert epoch perStage partials)

data SpawnCursor = SpawnCursor
  { scStageIdx   :: !Int
  , scStageNames :: ![String]
  , scGlobalKeys :: ![String]
  , scWorkers    :: ![WorkerHandle]
  }

addWorker :: WorkerHandle -> StateT SpawnCursor IO ()
addWorker wh = do
  sc <- get
  put sc { scWorkers = wh : scWorkers sc }

spawnTopology
  :: PipelineCoord
  -> Natural
  -> StagedCircuit IO a b
  -> BoundedChan (StageEnvelope a)
  -> BoundedChan (StageEnvelope b)
  -> StateT SpawnCursor IO ()
spawnTopology coord defaultCap staged inChan outChan = case staged of
  SStage _ circuit -> do
    sc <- get
    let !idx       = scStageIdx sc
        (dispName, restNames) = case scStageNames sc of
          (nm : nms) -> (nm, nms)
          []         -> ("stage#" ++ show idx, [])
        compiled   = compileOptimizedNamedSnapCircuit circuit
        localKeys  = namedComponentKeys compiled
        kCount     = length localKeys
        (myGlobalKeys, restKeys) = splitAt kCount (scGlobalKeys sc)
        keyMap     = zip localKeys myGlobalKeys
        initMap    = remapSnapshotEntries keyMap (checkpointNamedSnapshot compiled)
    put sc
      { scStageIdx   = idx + 1
      , scStageNames = restNames
      , scGlobalKeys = restKeys
      }
    StateT $ \st -> do
      atomically (modifyTVar' (pcLiveStageSnaps coord) (Map.insert dispName initMap))
      wh <- spawnWorker coord
        (let loop !m = do
               mEnv <- atomically $ do
                 aborted   <- shouldAbortSTM coord
                 outClosed <- isClosedBoundedChan outChan
                 if aborted || outClosed
                   then pure Nothing
                   else readBoundedChan inChan
               case mEnv of
                 Nothing -> pure ()
                 Just (DataMsg a) -> do
                   (m', b) <- stepNamedSnapPSM m a
                   let !remapped = remapSnapshotEntries keyMap (checkpointNamedSnapshot m')
                   atomically (modifyTVar' (pcLiveStageSnaps coord) (Map.insert dispName remapped))
                   wrote <- atomically (writeBoundedChanUntil (shouldAbortSTM coord) outChan (DataMsg b))
                   if wrote then loop m' else pure ()
                 Just (BarrierMsg epoch) -> do
                   let !remapped = remapSnapshotEntries keyMap (checkpointNamedSnapshot m)
                   atomically (recordBarrierPartialSTM coord idx remapped epoch)
                   wrote <- atomically (writeBoundedChanUntil (shouldAbortSTM coord) outChan (BarrierMsg epoch))
                   if wrote then loop m else pure ()
         in loop compiled)
        (atomically $ do
           modifyTVar' (pcActiveStages coord) (\n -> n - 1)
           closeBoundedChan outChan)
      pure ((), st { scWorkers = wh : scWorkers st })

  SPipe (BoundedBoundary cap) s1 s2 -> do
    midChan <- StateT $ \st -> do
      c <- newBoundedChan (max 1 cap)
      pure (c, st)
    spawnTopology coord defaultCap s1 inChan midChan
    spawnTopology coord defaultCap s2 midChan outChan

  SParStages s1 s2 -> do
    (in1, in2, out1, out2) <- StateT $ \st -> do
      c1 <- newBoundedChan defaultCap
      c2 <- newBoundedChan defaultCap
      o1 <- newBoundedChan defaultCap
      o2 <- newBoundedChan defaultCap
      pure ((c1, c2, o1, o2), st)
    -- Atomic splitter: writes both pair lanes together so parallel queues stay deadlock-free
    wSplit <- StateT $ \st -> do
      wh <- spawnWorker coord
        (let loop = do
               mEnv <- atomically $ do
                 aborted <- shouldAbortSTM coord
                 c1 <- isClosedBoundedChan in1
                 c2 <- isClosedBoundedChan in2
                 if aborted || c1 || c2
                   then pure Nothing
                   else readBoundedChan inChan
               case mEnv of
                 Nothing -> pure ()
                 Just (DataMsg (a, c)) -> do
                   ok <- writePairAtomic coord in1 (DataMsg a) in2 (DataMsg c)
                   if ok then loop else pure ()
                 Just (BarrierMsg epoch) -> do
                   ok <- writePairAtomic coord in1 (BarrierMsg epoch) in2 (BarrierMsg epoch)
                   if ok then loop else pure ()
         in loop)
        (atomically (closeBoundedChan in1 >> closeBoundedChan in2))
      pure (wh, st)
    addWorker wSplit
    spawnTopology coord defaultCap s1 in1 out1
    spawnTopology coord defaultCap s2 in2 out2
    -- Atomic lockstep barrier-aligning joiner
    wJoin <- StateT $ \st -> do
      wh <- spawnJoinWorker coord out1 out2 outChan
      pure (wh, st)
    addWorker wJoin

  SFanoutStages s1 s2 -> do
    (in1, in2, out1, out2) <- StateT $ \st -> do
      c1 <- newBoundedChan defaultCap
      c2 <- newBoundedChan defaultCap
      o1 <- newBoundedChan defaultCap
      o2 <- newBoundedChan defaultCap
      pure ((c1, c2, o1, o2), st)
    -- Atomic broadcaster: sends identical DataMsg/BarrierMsg sequence to both branches
    wBcast <- StateT $ \st -> do
      wh <- spawnWorker coord
        (let loop = do
               mEnv <- atomically $ do
                 aborted <- shouldAbortSTM coord
                 c1 <- isClosedBoundedChan in1
                 c2 <- isClosedBoundedChan in2
                 if aborted || c1 || c2
                   then pure Nothing
                   else readBoundedChan inChan
               case mEnv of
                 Nothing -> pure ()
                 Just env -> do
                   ok <- writePairAtomic coord in1 env in2 env
                   if ok then loop else pure ()
         in loop)
        (atomically (closeBoundedChan in1 >> closeBoundedChan in2))
      pure (wh, st)
    addWorker wBcast
    spawnTopology coord defaultCap s1 in1 out1
    spawnTopology coord defaultCap s2 in2 out2
    wJoin <- StateT $ \st -> do
      wh <- spawnJoinWorker coord out1 out2 outChan
      pure (wh, st)
    addWorker wJoin

writePairAtomic
  :: PipelineCoord
  -> BoundedChan a
  -> a
  -> BoundedChan b
  -> b
  -> IO Bool
writePairAtomic coord ch1 v1 ch2 v2 = atomically $ do
  aborted <- shouldAbortSTM coord
  c1 <- isClosedBoundedChan ch1
  c2 <- isClosedBoundedChan ch2
  if aborted || c1 || c2
    then pure False
    else do
      writeBoundedChan ch1 v1
      writeBoundedChan ch2 v2
      pure True

spawnJoinWorker
  :: PipelineCoord
  -> BoundedChan (StageEnvelope b)
  -> BoundedChan (StageEnvelope c)
  -> BoundedChan (StageEnvelope (b, c))
  -> IO WorkerHandle
spawnJoinWorker coord out1 out2 outChan =
  spawnWorker coord
    (let loop = do
           mPair <- atomically $ do
             aborted   <- shouldAbortSTM coord
             outClosed <- isClosedBoundedChan outChan
             if aborted || outClosed
               then pure Nothing
               else do
                 r1 <- readBoundedChan out1
                 case r1 of
                   Nothing -> pure Nothing
                   Just e1 -> do
                     r2 <- readBoundedChan out2
                     case r2 of
                       Nothing -> pure Nothing
                       Just e2 -> pure (Just (e1, e2))
           case mPair of
             Nothing -> pure ()
             Just (DataMsg b, DataMsg c) -> do
               wrote <- atomically (writeBoundedChanUntil (shouldAbortSTM coord) outChan (DataMsg (b, c)))
               if wrote then loop else pure ()
             Just (BarrierMsg ep1, BarrierMsg ep2)
               | ep1 == ep2 -> do
                   wrote <- atomically (writeBoundedChanUntil (shouldAbortSTM coord) outChan (BarrierMsg ep1))
                   if wrote then loop else pure ()
               | otherwise ->
                   atomically (recordAbortSTM coord ("Barrier alignment epoch mismatch: " ++ show ep1 ++ " vs " ++ show ep2))
             Just _ ->
               atomically (recordAbortSTM coord "Barrier alignment stream desync between parallel branches")
     in loop)
    (atomically (closeBoundedChan out1 >> closeBoundedChan out2 >> closeBoundedChan outChan))

spawnDemuxWorker
  :: PipelineCoord
  -> BoundedChan (StageEnvelope b)
  -> BoundedChan b
  -> IO WorkerHandle
spawnDemuxWorker coord rawOutChan userOutChan =
  spawnWorker coord
    (let loop = do
           mEnv <- atomically $ do
             aborted    <- shouldAbortSTM coord
             userClosed <- isClosedBoundedChan userOutChan
             if aborted || userClosed
               then pure Nothing
               else readBoundedChan rawOutChan
           case mEnv of
             Nothing -> pure ()
             Just (BarrierMsg _) -> loop
             Just (DataMsg b) -> do
               wrote <- atomically (writeBoundedChanUntil (shouldAbortSTM coord) userOutChan b)
               if wrote then loop else pure ()
     in loop)
    (atomically (closeBoundedChan rawOutChan >> closeBoundedChan userOutChan))

--------------------------------------------------------------------------------
-- Public Concurrent Pipeline API
--------------------------------------------------------------------------------

spawnVerifiedStaged :: Natural -> StagedCircuit IO a b -> IO (ConcurrentPipeline a b)
spawnVerifiedStaged rawCap staged = do
  let !cap        = max 1 rawCap
      flat        = flattenStagedCircuit staged
      schemaHash  = circuitSchemaHash flat
      globalKeys  = componentKeys flat
      stageNames  = disambiguateStageNames (stagedStageNames staged)
      totalStages = length stageNames
  stopVar     <- newTVarIO False
  abortVar    <- newTVarIO Nothing
  activeVar   <- newTVarIO totalStages
  nextEpochV  <- newTVarIO 1
  partialsV   <- newTVarIO Map.empty
  completedV  <- newTVarIO Map.empty
  liveSnapsV  <- newTVarIO Map.empty
  inChan      <- newBoundedChan cap
  rawOutChan  <- newBoundedChan cap
  userOutChan <- newBoundedChan cap
  let coord = PipelineCoord
        { pcSchemaHash     = schemaHash
        , pcTotalStages    = totalStages
        , pcStopVar        = stopVar
        , pcAbortVar       = abortVar
        , pcActiveStages   = activeVar
        , pcNextEpoch      = nextEpochV
        , pcEpochPartials  = partialsV
        , pcCompletedSnaps = completedV
        , pcLiveStageSnaps = liveSnapsV
        }
      initCursor = SpawnCursor 0 stageNames globalKeys []
  (_, finalCursor) <- runStateT (spawnTopology coord cap staged inChan rawOutChan) initCursor
  demuxWorker <- spawnDemuxWorker coord rawOutChan userOutChan
  let stats = PipelineStats
        { psStageNames    = stageNames
        , psStageCount    = totalStages
        , psSchemaHash    = schemaHash
        , psComponentKeys = globalKeys
        }
  pure ConcurrentPipeline
    { cpStats   = stats
    , cpCoord   = coord
    , cpInChan  = inChan
    , cpOutChan = userOutChan
    , cpWorkers = demuxWorker : reverse (scWorkers finalCursor)
    }

-- | Statically verify causality of @staged@ and spawn its multi-threaded
-- concurrent pipeline with boundary channel capacity @cap@.
startConcurrentStaged
  :: Natural
  -> StagedCircuit IO a b
  -> IO (Either [CausalityIssue] (ConcurrentPipeline a b))
startConcurrentStaged cap staged =
  case crIssues (analyzeCausality (flattenStagedCircuit staged)) of
    []     -> Right <$> spawnVerifiedStaged cap staged
    issues -> pure (Left issues)

-- | Statically verify causality, restore a persisted global 'CircuitSnapshot'
-- into all leaf stages, and hot-start the multi-threaded concurrent pipeline.
startConcurrentStagedFromSnapshot
  :: Natural
  -> CircuitSnapshot
  -> StagedCircuit IO a b
  -> IO (Either String (ConcurrentPipeline a b))
startConcurrentStagedFromSnapshot cap snap staged =
  case crIssues (analyzeCausality (flattenStagedCircuit staged)) of
    issues@(_ : _) ->
      pure (Left ("Causality verification failed: " ++ show issues))
    [] ->
      case restoreStagedCircuitFrom snap staged of
        Left err      -> pure (Left err)
        Right staged' -> Right <$> spawnVerifiedStaged cap staged'

-- | Exception-safe scoped execution of 'startConcurrentStaged', guaranteeing
-- all worker threads are stopped and joined on exit.
withConcurrentStaged
  :: Natural
  -> StagedCircuit IO a b
  -> (ConcurrentPipeline a b -> IO r)
  -> IO (Either [CausalityIssue] r)
withConcurrentStaged cap staged action = do
  ePipe <- startConcurrentStaged cap staged
  case ePipe of
    Left issues -> pure (Left issues)
    Right pipe  ->
      Right <$> bracket (pure pipe) cancelConcurrentPipeline action

-- | Static topology metadata of a running 'ConcurrentPipeline'.
pipelineStats :: ConcurrentPipeline a b -> PipelineStats
pipelineStats = cpStats

-- | Push one input item into the pipeline's ingress channel (backpressured).
feedPipeline :: ConcurrentPipeline a b -> a -> IO ()
feedPipeline pipe a = atomically (writeBoundedChan (cpInChan pipe) (DataMsg a))

-- | Signal EOF on the pipeline's ingress channel so all stages drain cleanly
-- in FIFO order and terminate.
closePipelineInput :: ConcurrentPipeline a b -> IO ()
closePipelineInput = closeBoundedChanIO . cpInChan

-- | Read the next processed output item from the pipeline ('Nothing' on EOF).
readPipelineOutput :: ConcurrentPipeline a b -> IO (Maybe b)
readPipelineOutput = readBoundedChanIO . cpOutChan

-- | Drain all processed outputs until the pipeline closes its output channel.
drainPipelineOutputs :: ConcurrentPipeline a b -> IO [b]
drainPipelineOutputs = drainBoundedChan . cpOutChan

-- | Inject a Chandy-Lamport / Flink-style Epoch Barrier into the running
-- pipeline and wait until every concurrent stage has captured its causal cut
-- at that epoch, returning a globally consistent 'CircuitSnapshot'.
--
-- Does /not/ pause upstream stages from processing subsequent inputs after
-- the barrier.
triggerBarrierCheckpoint :: ConcurrentPipeline a b -> IO (Either String CircuitSnapshot)
triggerBarrierCheckpoint pipe = do
  let coord = cpCoord pipe
  eEpoch <- atomically $ do
    aborted  <- shouldAbortSTM coord
    inClosed <- isClosedBoundedChan (cpInChan pipe)
    if aborted || inClosed
      then pure (Left "triggerBarrierCheckpoint: pipeline is closed or stopped")
      else do
        ep <- readTVar (pcNextEpoch coord)
        writeTVar (pcNextEpoch coord) (ep + 1)
        writeBoundedChan (cpInChan pipe) (BarrierMsg ep)
        pure (Right ep)
  case eEpoch of
    Left err -> pure (Left err)
    Right ep -> atomically (awaitBarrierSTM coord ep)

-- | Microsecond-bounded variant of 'triggerBarrierCheckpoint'. Returns
-- @Left "triggerBarrierCheckpointTimeout: timed out"@ if the barrier does not
-- complete within @timeoutMicros@ (requires threaded RTS for STM timer wakeup).
triggerBarrierCheckpointTimeout
  :: Int
  -> ConcurrentPipeline a b
  -> IO (Either String CircuitSnapshot)
triggerBarrierCheckpointTimeout timeoutMicros pipe = do
  let coord = cpCoord pipe
  eEpoch <- atomically $ do
    aborted  <- shouldAbortSTM coord
    inClosed <- isClosedBoundedChan (cpInChan pipe)
    if aborted || inClosed
      then pure (Left "triggerBarrierCheckpointTimeout: pipeline is closed or stopped")
      else do
        ep <- readTVar (pcNextEpoch coord)
        writeTVar (pcNextEpoch coord) (ep + 1)
        writeBoundedChan (cpInChan pipe) (BarrierMsg ep)
        pure (Right ep)
  case eEpoch of
    Left err -> pure (Left err)
    Right ep
      | rtsSupportsBoundThreads -> do
          expiredVar <- registerDelay (max 1 timeoutMicros)
          atomically $ do
            mSnap <- Map.lookup ep <$> readTVar (pcCompletedSnaps coord)
            case mSnap of
              Just snap -> do
                modifyTVar' (pcCompletedSnaps coord) (Map.delete ep)
                pure (Right snap)
              Nothing -> do
                timedOut <- readTVar expiredVar
                if timedOut
                  then pure (Left "triggerBarrierCheckpointTimeout: timed out")
                  else awaitBarrierFailureOrRetry coord
      | otherwise ->
          atomically (awaitBarrierSTM coord ep)

awaitBarrierSTM :: PipelineCoord -> Word64 -> STM (Either String CircuitSnapshot)
awaitBarrierSTM coord ep = do
  mSnap <- Map.lookup ep <$> readTVar (pcCompletedSnaps coord)
  case mSnap of
    Just snap -> do
      modifyTVar' (pcCompletedSnaps coord) (Map.delete ep)
      pure (Right snap)
    Nothing -> awaitBarrierFailureOrRetry coord

awaitBarrierFailureOrRetry :: PipelineCoord -> STM (Either String CircuitSnapshot)
awaitBarrierFailureOrRetry coord = do
  mAbort <- readTVar (pcAbortVar coord)
  case mAbort of
    Just err -> pure (Left ("Barrier aborted: " ++ err))
    Nothing -> do
      stopped <- readTVar (pcStopVar coord)
      active  <- readTVar (pcActiveStages coord)
      if stopped || active == 0
        then pure (Left "Barrier interrupted: pipeline stopped or exited before all stages completed barrier")
        else retry

-- | Lock-free live observation of every concurrent stage's latest committed
-- component states (non-blocking point-in-time read; for a causally aligned
-- global cut, use 'triggerBarrierCheckpoint').
inspectPipelineLiveStates :: ConcurrentPipeline a b -> IO (Map String (Map String Value))
inspectPipelineLiveStates = readTVarIO . pcLiveStageSnaps . cpCoord

-- | Wait for all workers in the pipeline to finish (typically called after
-- 'closePipelineInput'). Returns @Left err@ if any worker raised an exception.
waitConcurrentPipeline :: ConcurrentPipeline a b -> IO (Either String ())
waitConcurrentPipeline pipe = do
  results <- traverse whWait (cpWorkers pipe)
  mAbort  <- readTVarIO (pcAbortVar (cpCoord pipe))
  pure $ case mAbort of
    Just err -> Left err
    Nothing ->
      case [ ex | Left ex <- results ] of
        (ex : _) -> Left ("Worker failed: " ++ show ex)
        []       -> Right ()

-- | Cooperatively stop all pipeline workers (closing ingress and waking any
-- backpressured writers or pending barriers) and wait for clean exit.
stopConcurrentPipeline :: ConcurrentPipeline a b -> IO ()
stopConcurrentPipeline pipe = do
  atomically $ do
    writeTVar (pcStopVar (cpCoord pipe)) True
    closeBoundedChan (cpInChan pipe)
    closeBoundedChan (cpOutChan pipe)
  forM_ (cpWorkers pipe) (void . whWait)

-- | Forcefully abort all pipeline workers via 'killThread' and wait for cleanup.
cancelConcurrentPipeline :: ConcurrentPipeline a b -> IO ()
cancelConcurrentPipeline pipe = do
  atomically $ do
    writeTVar (pcStopVar (cpCoord pipe)) True
    recordAbortSTM (cpCoord pipe) "pipeline cancelled"
    closeBoundedChan (cpInChan pipe)
    closeBoundedChan (cpOutChan pipe)
  forM_ (cpWorkers pipe) (killThread . whThreadId)
  forM_ (cpWorkers pipe) (void . whWait)
