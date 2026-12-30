{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Concurrent
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (BangPatterns, GHC Concurrency)
--
-- Backpressured and multi-rate concurrent signal networks built on STM,
-- replacing 2016's unbounded @TChan@-based @ThreadSF@ with explicit rate and
-- lifecycle control:
--
-- * 'BoundedChan': bounded 'TBQueue' channel with producer backpressure and
--   graceful EOF draining on close.
-- * 'LatestVar': lock-free versioned 'TVar' sampler decoupling high-frequency
--   producers from slower periodic or demand-driven consumers.
-- * 'AccumChan': O(1)-space lossless folding channel that collapses bursts
--   from fast producers into an accumulator for slower consumers.
-- * 'StageHandle': structured worker lifecycle with live lock-free state
--   inspection ('inspectStageState'), cooperative draining or immediate stop,
--   and exception-safe completion reporting ('waitStage').
-----------------------------------------------------------------------------

module AFSM.Concurrent
  ( -- * Backpressured Bounded Channel ('BoundedChan')
    BoundedChanClosed(..)
  , BoundedChan
  , newBoundedChan
  , newBoundedChanSTM
  , boundedChanCapacity
  , isClosedBoundedChan
  , closeBoundedChan
  , closeBoundedChanIO
  , writeBoundedChan
  , tryWriteBoundedChan
  , writeBoundedChanUntil
  , writeBoundedChanIO
  , readBoundedChan
  , readBoundedChanIO
  , drainBoundedChan

    -- * Multi-Rate Latest-Value Sampler ('LatestVar')
  , LatestVar
  , newLatestVar
  , newLatestVarSTM
  , writeLatestVar
  , writeLatestVarIO
  , readLatestVar
  , readLatestVarIO
  , readLatestVersioned
  , waitNextLatestVar

    -- * Lossless Burst-Folding Buffer ('AccumChan')
  , AccumChan
  , newAccumChan
  , newAccumChanSTM
  , foldIntoAccum
  , foldIntoAccumIO
  , drainAccum
  , tryDrainAccum
  , closeAccumChan
  , closeAccumChanIO

    -- * Structured Concurrent Stage Execution ('StageHandle')
  , StageHandle
  , stageThreadId
  , inspectStageState
  , inspectStageStateSTM
  , requestStopStage
  , waitStage
  , stopStage
  , cancelStage
  , spawnBoundedStage
  , withBoundedStage
  , spawnAccumStage
  , connectBoundedStages
  , spawnPeriodicSampler
  ) where

import Control.Concurrent
  ( MVar
  , ThreadId
  , forkIO
  , killThread
  , newEmptyMVar
  , putMVar
  , readMVar
  , rtsSupportsBoundThreads
  , threadDelay
  )
import Control.Concurrent.STM
  ( STM
  , TBQueue
  , TVar
  , atomically
  , isFullTBQueue
  , newTBQueue
  , newTVar
  , newTVarIO
  , readTVar
  , readTVarIO
  , registerDelay
  , retry
  , throwSTM
  , tryReadTBQueue
  , writeTBQueue
  , writeTVar
  )
import Control.Exception (Exception, SomeException, bracket, mask, try)
import Data.Word (Word64)
import GHC.Clock (getMonotonicTimeNSec)
import Numeric.Natural (Natural)

import AFSM.Para

--------------------------------------------------------------------------------
-- BoundedChan: Backpressured Queue with Graceful Close
--------------------------------------------------------------------------------

-- | Exception thrown when attempting to write to a closed 'BoundedChan' or
-- 'AccumChan'.
data BoundedChanClosed = BoundedChanClosed
  deriving (Eq, Show)

instance Exception BoundedChanClosed

-- | Bounded STM queue supporting producer backpressure and graceful close.
--
-- Once closed via 'closeBoundedChan', pending buffered elements continue to be
-- drained in FIFO order by 'readBoundedChan' before 'Nothing' (EOF) is returned.
data BoundedChan a = BoundedChan
  { bcQueue    :: !(TBQueue a)
  , bcClosed   :: !(TVar Bool)
  , bcCapacity :: !Natural
  }

-- | Create a 'BoundedChan' in 'STM' (capacity @0@ is clamped to @1@).
newBoundedChanSTM :: Natural -> STM (BoundedChan a)
newBoundedChanSTM rawCap = do
  let !cap = max 1 rawCap
  q <- newTBQueue cap
  closed <- newTVar False
  pure (BoundedChan q closed cap)

-- | Create a 'BoundedChan' in 'IO' (capacity @0@ is clamped to @1@).
newBoundedChan :: Natural -> IO (BoundedChan a)
newBoundedChan = atomically . newBoundedChanSTM

-- | Query the maximum buffer capacity of a 'BoundedChan'.
boundedChanCapacity :: BoundedChan a -> Natural
boundedChanCapacity = bcCapacity

-- | Check whether a 'BoundedChan' has been closed.
isClosedBoundedChan :: BoundedChan a -> STM Bool
isClosedBoundedChan = readTVar . bcClosed

-- | Mark a 'BoundedChan' closed. Buffered items remain readable until drained,
-- and any writers currently blocked on capacity wake up with
-- 'BoundedChanClosed'.
closeBoundedChan :: BoundedChan a -> STM ()
closeBoundedChan ch = writeTVar (bcClosed ch) True

-- | 'IO' convenience wrapper around 'closeBoundedChan'.
closeBoundedChanIO :: BoundedChan a -> IO ()
closeBoundedChanIO = atomically . closeBoundedChan

-- | Write an item to a 'BoundedChan', blocking via STM 'retry' when full and
-- throwing 'BoundedChanClosed' if the channel is closed.
writeBoundedChan :: BoundedChan a -> a -> STM ()
writeBoundedChan ch a = do
  closed <- readTVar (bcClosed ch)
  if closed
    then throwSTM BoundedChanClosed
    else writeTBQueue (bcQueue ch) a

-- | Non-blocking write attempt: returns 'False' without blocking or throwing
-- when the channel is either closed or at full capacity.
tryWriteBoundedChan :: BoundedChan a -> a -> STM Bool
tryWriteBoundedChan ch a = do
  closed <- readTVar (bcClosed ch)
  if closed
    then pure False
    else do
      full <- isFullTBQueue (bcQueue ch)
      if full
        then pure False
        else do
          writeTBQueue (bcQueue ch) a
          pure True

-- | Write an item to a 'BoundedChan', blocking via STM 'retry' while full
-- unless @abort@ becomes 'True' or the channel is closed.
--
-- Both @abort@ and 'isClosedBoundedChan' are checked in the same 'STM'
-- transaction before calling 'writeTBQueue', so either aborting or closing
-- wakes a blocked writer immediately and returns 'False' without throwing
-- 'BoundedChanClosed'. Returns 'True' if the item was enqueued.
writeBoundedChanUntil :: STM Bool -> BoundedChan a -> a -> STM Bool
writeBoundedChanUntil abort ch a = do
  shouldStop <- abort
  closed <- isClosedBoundedChan ch
  if shouldStop || closed
    then pure False
    else do
      writeTBQueue (bcQueue ch) a
      pure True

-- | 'IO' convenience wrapper around 'writeBoundedChan'.
writeBoundedChanIO :: BoundedChan a -> a -> IO ()
writeBoundedChanIO ch a = atomically (writeBoundedChan ch a)

-- | Read the next item from a 'BoundedChan', returning @Just a@ while items are
-- available and @Nothing@ once the channel is both closed and empty.
readBoundedChan :: BoundedChan a -> STM (Maybe a)
readBoundedChan ch = do
  mVal <- tryReadTBQueue (bcQueue ch)
  case mVal of
    Just a  -> pure (Just a)
    Nothing -> do
      closed <- readTVar (bcClosed ch)
      if closed
        then pure Nothing
        else retry

-- | 'IO' convenience wrapper around 'readBoundedChan'.
readBoundedChanIO :: BoundedChan a -> IO (Maybe a)
readBoundedChanIO = atomically . readBoundedChan

-- | Drain all items from a 'BoundedChan' until it is closed and empty.
drainBoundedChan :: BoundedChan a -> IO [a]
drainBoundedChan ch = go []
  where
    go acc = do
      mVal <- readBoundedChanIO ch
      case mVal of
        Nothing -> pure (reverse acc)
        Just x  -> go (x : acc)

--------------------------------------------------------------------------------
-- LatestVar: Versioned Latest-Value Sampler
--------------------------------------------------------------------------------

-- | Lock-free versioned 'TVar' holding the most recent sample of a signal,
-- decoupling high-rate producers from slower periodic consumers without queue
-- buildup.
newtype LatestVar a = LatestVar (TVar (Word64, a))

-- | Create a 'LatestVar' initialized with @a0@ at version @0@ in 'STM'.
newLatestVarSTM :: a -> STM (LatestVar a)
newLatestVarSTM !a0 = LatestVar <$> newTVar (0, a0)

-- | Create a 'LatestVar' initialized with @a0@ at version @0@ in 'IO'.
newLatestVar :: a -> IO (LatestVar a)
newLatestVar !a0 = LatestVar <$> newTVarIO (0, a0)

-- | Publish a new value into a 'LatestVar', strictly incrementing its version.
writeLatestVar :: LatestVar a -> a -> STM ()
writeLatestVar (LatestVar tv) !a = do
  (!ver, _) <- readTVar tv
  let !ver' = ver + 1
  writeTVar tv (ver', a)

-- | 'IO' convenience wrapper around 'writeLatestVar'.
writeLatestVarIO :: LatestVar a -> a -> IO ()
writeLatestVarIO lv a = atomically (writeLatestVar lv a)

-- | Read the latest value stored in a 'LatestVar' without blocking.
readLatestVar :: LatestVar a -> STM a
readLatestVar (LatestVar tv) = snd <$> readTVar tv

-- | 'IO' convenience wrapper around 'readLatestVar'.
readLatestVarIO :: LatestVar a -> IO a
readLatestVarIO = atomically . readLatestVar

-- | Read both the monotonic version counter and latest value.
readLatestVersioned :: LatestVar a -> STM (Word64, a)
readLatestVersioned (LatestVar tv) = readTVar tv

-- | Block until the 'LatestVar' version differs from @lastSeenVersion@, then
-- return the updated @(version, value)@ pair.
waitNextLatestVar :: LatestVar a -> Word64 -> STM (Word64, a)
waitNextLatestVar (LatestVar tv) lastVer = do
  pair@(!curVer, _) <- readTVar tv
  if curVer == lastVer
    then retry
    else pure pair

--------------------------------------------------------------------------------
-- AccumChan: O(1)-Space Lossless Burst-Folding Channel
--------------------------------------------------------------------------------

-- | O(1)-space lossless folding channel between a fast producer and a slower
-- consumer. Incoming items are strictly folded into @acc@ while the consumer is
-- busy, and reset to the initial accumulator each time the consumer drains.
data AccumChan acc a = AccumChan
  { acFold    :: acc -> a -> acc
  , acInitial :: !acc
  , acState   :: !(TVar (Bool, acc))
  , acClosed  :: !(TVar Bool)
  }

-- | Create an 'AccumChan' in 'STM' from a strict step fold and neutral reset
-- value.
newAccumChanSTM :: (acc -> a -> acc) -> acc -> STM (AccumChan acc a)
newAccumChanSTM stepFold !initAcc = do
  st <- newTVar (False, initAcc)
  closed <- newTVar False
  pure (AccumChan stepFold initAcc st closed)

-- | Create an 'AccumChan' in 'IO'.
newAccumChan :: (acc -> a -> acc) -> acc -> IO (AccumChan acc a)
newAccumChan stepFold initAcc = atomically (newAccumChanSTM stepFold initAcc)

-- | Strictly fold an item into an 'AccumChan' without blocking. Throws
-- 'BoundedChanClosed' if the channel has been closed.
foldIntoAccum :: AccumChan acc a -> a -> STM ()
foldIntoAccum ac a = do
  closed <- readTVar (acClosed ac)
  if closed
    then throwSTM BoundedChanClosed
    else do
      (_, cur) <- readTVar (acState ac)
      let !next = acFold ac cur a
      writeTVar (acState ac) (True, next)

-- | 'IO' convenience wrapper around 'foldIntoAccum'.
foldIntoAccumIO :: AccumChan acc a -> a -> IO ()
foldIntoAccumIO ac a = atomically (foldIntoAccum ac a)

-- | Atomically drain the accumulated burst since the previous drain and reset
-- the internal accumulator. Blocks when no items have arrived since the last
-- drain, returning 'Nothing' once closed and empty.
drainAccum :: AccumChan acc a -> STM (Maybe acc)
drainAccum ac = do
  (hasPending, cur) <- readTVar (acState ac)
  if hasPending
    then do
      writeTVar (acState ac) (False, acInitial ac)
      pure (Just cur)
    else do
      closed <- readTVar (acClosed ac)
      if closed
        then pure Nothing
        else retry

-- | Non-blocking drain of any pending folded value.
tryDrainAccum :: AccumChan acc a -> STM (Maybe acc)
tryDrainAccum ac = do
  (hasPending, cur) <- readTVar (acState ac)
  if hasPending
    then do
      writeTVar (acState ac) (False, acInitial ac)
      pure (Just cur)
    else pure Nothing

-- | Mark an 'AccumChan' closed. Any pending folded burst remains drainable once
-- before 'drainAccum' returns 'Nothing'.
closeAccumChan :: AccumChan acc a -> STM ()
closeAccumChan ac = writeTVar (acClosed ac) True

-- | 'IO' convenience wrapper around 'closeAccumChan'.
closeAccumChanIO :: AccumChan acc a -> IO ()
closeAccumChanIO = atomically . closeAccumChan

--------------------------------------------------------------------------------
-- Structured Concurrent Stage Workers
--------------------------------------------------------------------------------

-- | Handle to a running concurrent 'PSM' worker thread with lock-free live
-- state observation and structured shutdown.
data StageHandle s = StageHandle
  { shThreadId :: !ThreadId
  , shStateVar :: !(TVar s)
  , shStopVar  :: !(TVar Bool)
  , shDoneVar  :: !(MVar (Either SomeException s))
  }

-- | Retrieve the underlying GHC 'ThreadId' of a stage worker.
stageThreadId :: StageHandle s -> ThreadId
stageThreadId = shThreadId

-- | Observe the worker's latest committed 'PSM' state lock-free in 'STM'.
inspectStageStateSTM :: StageHandle s -> STM s
inspectStageStateSTM = readTVar . shStateVar

-- | Observe the worker's latest committed 'PSM' state lock-free in 'IO'.
inspectStageState :: StageHandle s -> IO s
inspectStageState = readTVarIO . shStateVar

-- | Signal a stage worker to stop cooperatively without blocking for exit.
requestStopStage :: StageHandle s -> IO ()
requestStopStage h = atomically (writeTVar (shStopVar h) True)

-- | Block until a stage worker terminates and return either its unhandled
-- exception or its final 'PSM' state. Safe to call multiple times concurrently.
waitStage :: StageHandle s -> IO (Either SomeException s)
waitStage = readMVar . shDoneVar

-- | Request cooperative shutdown of a stage worker and wait for its final
-- 'PSM' state.
stopStage :: StageHandle s -> IO (Either SomeException s)
stopStage h = do
  requestStopStage h
  waitStage h

-- | Forcefully abort a stage worker via 'killThread' if still running and wait
-- for completion cleanup.
cancelStage :: StageHandle s -> IO (Either SomeException s)
cancelStage h = do
  requestStopStage h
  killThread (shThreadId h)
  waitStage h

spawnStageInternal
  :: s
  -> (TVar Bool -> (s -> IO ()) -> IO s)
  -> IO ()
  -> IO (StageHandle s)
spawnStageInternal !s0 runBody cleanup = do
  stateVar <- newTVarIO s0
  stopVar  <- newTVarIO False
  doneVar  <- newEmptyMVar
  let publish !s' = atomically (writeTVar stateVar s')
      tryAny :: IO a -> IO (Either SomeException a)
      tryAny = try
  tid <- mask $ \restore -> forkIO $ do
    outcome <- tryAny (restore (runBody stopVar publish))
    cleanupRes <- tryAny cleanup
    let finalOutcome = case (outcome, cleanupRes) of
          (Left e,  _)       -> Left e
          (Right _, Left ce) -> Left ce
          (Right s, Right _) -> Right s
    putMVar doneVar finalOutcome
  pure (StageHandle tid stateVar stopVar doneVar)

-- | Spawn a concurrent worker driving a @'PSM' 'IO' s a b@ from a
-- 'BoundedChan'.
--
-- * When @inChan@ is closed via 'closeBoundedChan', the worker drains all
--   remaining buffered inputs in FIFO order and exits cleanly with @Right s@.
-- * When 'stopStage' is called, the worker halts before pulling further items
--   and exits cleanly with its latest state @Right s@. An arbitrary blocking
--   user @sink@ is not interrupted by 'stopStage'; use 'cancelStage' for
--   arbitrary blocking sinks, or 'connectBoundedStages' /
--   'writeBoundedChanUntil' for cooperative backpressured shutdown.
spawnBoundedStage
  :: PSM IO s a b
  -> BoundedChan a
  -> (b -> IO ())
  -> IO (StageHandle s)
spawnBoundedStage (PSM s0 step) inChan sink =
  spawnStageInternal s0 (\stopVar publish ->
    let loop !s = do
          mInput <- atomically $ do
            stopped <- readTVar stopVar
            if stopped
              then pure Nothing
              else readBoundedChan inChan
          case mInput of
            Nothing -> pure s
            Just a  -> do
              (s', b) <- step s a
              publish s'
              sink b
              loop s'
    in loop s0) (pure ())

-- | Exception-safe scoped execution of 'spawnBoundedStage', guaranteeing worker
-- cleanup when leaving @body@.
withBoundedStage
  :: PSM IO s a b
  -> BoundedChan a
  -> (b -> IO ())
  -> (StageHandle s -> IO r)
  -> IO r
withBoundedStage psm inChan sink =
  bracket
    (spawnBoundedStage psm inChan sink)
    cancelStage

-- | Spawn a concurrent worker driving a @'PSM' 'IO' s acc b@ from an
-- 'AccumChan' burst-folding buffer.
--
-- 'stopStage' halts cooperatively between pulls and does not interrupt an
-- arbitrary blocking user @sink@; use 'cancelStage' for arbitrary blocking
-- sinks, or 'writeBoundedChanUntil' for cooperative backpressured shutdown.
spawnAccumStage
  :: PSM IO s acc b
  -> AccumChan acc a
  -> (b -> IO ())
  -> IO (StageHandle s)
spawnAccumStage (PSM s0 step) inAccum sink =
  spawnStageInternal s0 (\stopVar publish ->
    let loop !s = do
          mAcc <- atomically $ do
            stopped <- readTVar stopVar
            if stopped
              then pure Nothing
              else drainAccum inAccum
          case mAcc of
            Nothing  -> pure s
            Just acc -> do
              (s', b) <- step s acc
              publish s'
              sink b
              loop s'
    in loop s0) (pure ())

-- | Connect two concurrent 'PSM' stages with a bounded intermediate channel of
-- capacity @midCapacity@.
--
-- Closing @inChan@ cascades EOF deterministically: Stage 1 drains @inChan@ and
-- closes the intermediate channel, after which Stage 2 drains the intermediate
-- channel into @outChan@ and closes both channels.
--
-- Shutdown also propagates cooperatively in reverse without deadlocking on full
-- queues: if Stage 2 stops, crashes, is cancelled, or observes @outChan@
-- closed, it atomically closes both the intermediate channel and @outChan@ so
-- Stage 1 wakes from either reading @inChan@ or writing to the intermediate
-- channel. Writes in both stages use 'writeBoundedChanUntil' so 'stopStage'
-- interrupts backpressured writers cleanly.
connectBoundedStages
  :: Natural
  -> PSM IO s0 a b
  -> PSM IO s1 b c
  -> BoundedChan a
  -> BoundedChan c
  -> IO (StageHandle s0, StageHandle s1)
connectBoundedStages midCap (PSM s0Init step0) (PSM s1Init step1) inChan outChan = do
  midChan <- newBoundedChan midCap
  h0 <- spawnStageInternal s0Init (\stopVar publish0 ->
    let loop0 !s0 = do
          mIn <- atomically $ do
            stopped <- readTVar stopVar
            midClosed <- isClosedBoundedChan midChan
            if stopped || midClosed
              then pure Nothing
              else readBoundedChan inChan
          case mIn of
            Nothing -> pure s0
            Just a  -> do
              (s0', b) <- step0 s0 a
              publish0 s0'
              wrote <- atomically (writeBoundedChanUntil (readTVar stopVar) midChan b)
              if wrote
                then loop0 s0'
                else pure s0'
    in loop0 s0Init) (closeBoundedChanIO midChan)
  h1 <- spawnStageInternal s1Init (\stopVar publish1 ->
    let loop1 !s1 = do
          mMid <- atomically $ do
            stopped <- readTVar stopVar
            outClosed <- isClosedBoundedChan outChan
            if stopped || outClosed
              then pure Nothing
              else readBoundedChan midChan
          case mMid of
            Nothing -> pure s1
            Just b  -> do
              (s1', c) <- step1 s1 b
              publish1 s1'
              wrote <- atomically (writeBoundedChanUntil (readTVar stopVar) outChan c)
              if wrote
                then loop1 s1'
                else pure s1'
    in loop1 s1Init) (atomically (closeBoundedChan midChan >> closeBoundedChan outChan))
  pure (h0, h1)

waitIntervalOrStop :: TVar Bool -> Int -> IO Bool
waitIntervalOrStop stopVar micros
  | rtsSupportsBoundThreads = do
      delayVar <- registerDelay (max 1 micros)
      atomically $ do
        stopped <- readTVar stopVar
        if stopped
          then pure True
          else do
            expired <- readTVar delayVar
            if expired
              then pure False
              else retry
  | otherwise = do
      threadDelay (max 1 micros)
      readTVarIO stopVar

-- | Run a consumer @'PSM' 'IO' s a b@ at a fixed microsecond sampling period,
-- reading the latest value from a 'LatestVar' on each tick.
--
-- * @intervalMicros@ is silently clamped to at least @100@ microseconds (and at
--   most @maxBound \`div\` 1000@ microseconds to prevent nanosecond overflow).
-- * Uses monotonic fixed-rate scheduling via 'getMonotonicTimeNSec'; if a step
--   and @sink@ fall behind schedule, the next deadline resets to @now@ rather
--   than firing a burst of catch-up ticks.
-- * Immediate wakeup on 'stopStage' requires GHC's threaded RTS (@-threaded@,
--   i.e. 'rtsSupportsBoundThreads' is 'True'); on the non-threaded RTS it falls
--   back to 'threadDelay' and checks stop status after the current sleep.
spawnPeriodicSampler
  :: Int
  -> PSM IO s a b
  -> LatestVar a
  -> (b -> IO ())
  -> IO (StageHandle s)
spawnPeriodicSampler intervalMicros (PSM s0 step) latestVar sink =
  let !periodMicros = min (maxBound `div` 1000) (max 100 intervalMicros)
      !periodNs     = fromIntegral periodMicros * (1000 :: Word64)
  in spawnStageInternal s0 (\stopVar publish ->
       let loop !s !nextDeadlineNs = do
             stopped0 <- readTVarIO stopVar
             if stopped0
               then pure s
               else do
                 a <- readLatestVarIO latestVar
                 (s', b) <- step s a
                 publish s'
                 sink b
                 nowNs <- getMonotonicTimeNSec
                 let !targetNs = nextDeadlineNs + periodNs
                 if nowNs >= targetNs
                   then do
                     stopped1 <- readTVarIO stopVar
                     if stopped1
                       then pure s'
                       else loop s' nowNs
                   else do
                     let !rawWaitMicros = (targetNs - nowNs + 999) `div` 1000
                         !waitMicros    = max 1 (fromIntegral (min (fromIntegral (maxBound :: Int)) rawWaitMicros))
                     stopped1 <- waitIntervalOrStop stopVar waitMicros
                     if stopped1
                       then pure s'
                       else loop s' targetNs
       in do
         startNs <- getMonotonicTimeNSec
         loop s0 startNs) (pure ())
