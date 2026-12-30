{-# LANGUAGE BangPatterns #-}

module V4Spec
  ( v4UnitTests
  , v4QuickCheckProps
  ) where

import Control.Arrow ((>>>), (&&&), second)
import Control.Concurrent (forkIO, threadDelay)
import Control.Exception (bracket, catch)
import Data.Functor.Identity (Identity(..))
import qualified Data.Map.Strict as Map
import System.Directory (createDirectoryIfMissing, getTemporaryDirectory, removeDirectoryRecursive)
import System.FilePath ((</>))
import System.IO (IOMode(..), hPutStr, withBinaryFile)
import System.Timeout (timeout)

import Test.HUnit
import Test.QuickCheck

import AFSM

--------------------------------------------------------------------------------
-- Temporary Directory Bracket Helper
--------------------------------------------------------------------------------

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir tag action = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> ("afsm-v4-test-" ++ tag)
  createDirectoryIfMissing True dir
  bracket (pure dir) removeDirectoryRecursive action

--------------------------------------------------------------------------------
-- AFSM.Durable Unit Tests (Atomic Checkpoints, WAL, Torn Tail, Auto-Migration)
--------------------------------------------------------------------------------

durableTests :: Test
durableTests = TestLabel "AFSM.Durable" $ TestList
  [ TestCase $ do
      -- Memory store: WAL replay + auto-compaction + restart continuity
      let c :: SnapCircuit IO Int (Int, Int)
          c = snapComponent "sum" (foldlPSM (+) (0 :: Int))
                &&& snapDelayCircuit "prev" (0 :: Int)
          template = compileOptimizedNamedSnapCircuit c
          cfg = defaultDurableConfig { dcPersistEvery = 1, dcCompactEvery = 3 }

      store <- newMemoryStore
      r0 <- either fail pure =<< openDurable cfg store template
      assertEqual "fresh start recovery info" FreshStart (durableRecoveryInfo r0)

      -- Step 5 times: triggers auto-compaction at 3, then 2 more WAL entries
      (r1, outs1) <- either fail pure =<< execDurable r0 [10, 20, 5, 15, 7]
      assertEqual "pre-restart seq" 5 (durableSeq r1)
      assertEqual "pre-restart outputs" [(10, 0), (30, 10), (35, 20), (50, 5), (57, 15)] outs1

      -- Simulate process restart on same store
      r2 <- either fail pure =<< openDurable cfg store template
      assertEqual "recovery info reflects compaction base=3 + 2 WAL entries"
        (Recovered { riBaseSeq = 3, riReplayedWalEntries = 2, riFinalSeq = 5, riMigrated = False })
        (durableRecoveryInfo r2)
      assertEqual "recovered snapshot matches pre-crash snapshot" (durableSnapshot r1) (durableSnapshot r2)

      (_, outs2) <- either fail pure =<< execDurable r2 [3, 4]
      assertEqual "post-restart outputs continue seamlessly" [(60, 7), (64, 3)] outs2

  , TestCase $ withTempDir "file-journal" $ \dir -> do
      -- Real filesystem store: atomic rename + JSONL WAL + torn-tail recovery + interior corruption rejection
      let c :: SnapCircuit IO Int (Int, Int)
          c = snapComponent "sum" (foldlPSM (+) (0 :: Int))
                &&& snapComponent "peak" (foldlPSM max (0 :: Int))
          template = compileOptimizedNamedSnapCircuit c
          store    = fileJournalStore dir
          cfg      = defaultDurableConfig { dcPersistEvery = 1, dcCompactEvery = 100 }

      r0 <- either fail pure =<< openDurable cfg store template
      (r1, _) <- either fail pure =<< execDurable r0 [10, 25, -5]
      assertEqual "seq after 3 steps" 3 (durableSeq r1)

      -- Simulate power loss leaving a torn half-written trailing line in wal.jsonl
      let walPath = dir </> "wal.jsonl"
      withBinaryFile walPath AppendMode $ \h ->
        hPutStr h "{\"seq\":4,\"delta\":{\"fromHash\":\"partial-torn-write"

      -- TruncateTornTail (default) recovers cleanly up to seq 3
      rRec <- either fail pure =<< openDurable cfg store template
      assertEqual "torn tail recovered to seq 3" 3 (durableSeq rRec)
      assertEqual "torn tail snapshot intact" (durableSnapshot r1) (durableSnapshot rRec)

      -- StrictWal rejects the torn trailing line loudly
      eStrict <- openDurable cfg (fileJournalStoreWith StrictWal dir) template
      case eStrict of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected StrictWal to reject torn trailing WAL line"

      -- Interior corruption must be rejected even by TruncateTornTail
      withBinaryFile walPath WriteMode $ \h ->
        hPutStr h "NOT-JSON-INTERIOR\n{\"seq\":1,\"delta\":{\"fromHash\":\"\",\"toHash\":\"\",\"changed\":{},\"added\":{},\"removed\":{}}}\n"
      eInterior <- openDurable cfg store template
      case eInterior of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected TruncateTornTail to reject interior WAL corruption"

  , TestCase $ withTempDir "crash-compact" $ \dir -> do
      -- Simulate crash between writing new base snapshot (seq=2) and truncating old WAL (seq=1..2)
      let c :: SnapCircuit IO Int Int
          c = snapComponent "acc" (foldlPSM (+) (0 :: Int))
          template = compileOptimizedNamedSnapCircuit c
          store    = fileJournalStore dir
          cfg      = defaultDurableConfig { dcPersistEvery = 1, dcCompactEvery = 0 }

      r0 <- either fail pure =<< openDurable cfg store template
      (r1, _) <- either fail pure =<< execDurable r0 [4, 6]
      -- Manually save base at seq 2 WITHOUT truncating WAL (simulating crash mid-compaction)
      _ <- either fail pure =<< csSaveBase store (DurableRecord 2 (durableSnapshot r1))
      -- Append seq 3 after the un-truncated seq 1..2 WAL entries
      (r2, _) <- either fail pure =<< stepDurable r1 5
      assertEqual "seq after step 3" 3 (durableSeq r2)

      -- Restart must idempotently skip WAL entries <= 2 and replay only seq 3!
      rRec <- either fail pure =<< openDurable cfg store template
      assertEqual "idempotent recovery info"
        (Recovered { riBaseSeq = 2, riReplayedWalEntries = 1, riFinalSeq = 3, riMigrated = False })
        (durableRecoveryInfo rRec)
      assertEqual "idempotent snapshot matches seq 3" (durableSnapshot r2) (durableSnapshot rRec)

  , TestCase $ withTempDir "auto-migrate" $ \dir -> do
      -- Startup automatic v1 -> v2 schema migration + immediate re-compaction idempotence
      let cV1 :: SnapCircuit IO Int (Int, Int)
          cV1 = snapComponent "exposure" (foldlPSM (+) (0 :: Int))
                  &&& snapComponent "peak" (foldlPSM max (0 :: Int))
          cV2 :: SnapCircuit IO Int ((Int, Int), Int)
          cV2 = (snapComponent "net_exposure" (foldlPSM (+) (0 :: Int))
                  &&& snapComponent "peak_bp" (foldlPSM max (0 :: Int)))
                  &&& snapComponent "ticks" (foldlPSM (\k _ -> k + 1) (0 :: Int))
          plan =
            assertSourceHash (circuitSchemaHash cV1)
              <> renameKey "exposure" "net_exposure"
              <> renameKey "peak" "peak_bp"
              <> transformKeyTyped "peak_bp" (\p -> Right ((p :: Int) * 100))
              <> insertDefault "ticks" (0 :: Int)
          store = fileJournalStore dir

      rV1 <- either fail pure =<< openDurable defaultDurableConfig store (compileOptimizedNamedSnapCircuit cV1)
      (_, _) <- either fail pure =<< execDurable rV1 [10, 25, -5]

      -- Reopen store with v2 circuit + MigrationPlan
      let cfgV2 = defaultDurableConfig { dcMigration = plan }
      rV2 <- either fail pure =<< openDurable cfgV2 store (compileOptimizedNamedSnapCircuit cV2)
      assertEqual "auto-migration triggered"
        (Recovered { riBaseSeq = 0, riReplayedWalEntries = 3, riFinalSeq = 3, riMigrated = True })
        (durableRecoveryInfo rV2)
      (_, out1) <- either fail pure =<< stepDurable rV2 15
      assertEqual "migrated v2 output" ((45, 2500), 1) out1

      -- Third restart with emptyMigration succeeds because openDurable compacted migrated v2 base!
      rV2Again <- either fail pure =<< openDurable defaultDurableConfig store (compileOptimizedNamedSnapCircuit cV2)
      assertEqual "subsequent restart requires no migration"
        (Recovered { riBaseSeq = 3, riReplayedWalEntries = 1, riFinalSeq = 4, riMigrated = False })
        (durableRecoveryInfo rV2Again)
      (_, out2) <- either fail pure =<< stepDurable rV2Again 5
      assertEqual "post-second-restart v2 output" ((50, 2500), 2) out2
  ]

--------------------------------------------------------------------------------
-- AFSM.Circuit.Concurrent Unit Tests (Partitioning, Epoch Barrier, Diamond Alignment)
--------------------------------------------------------------------------------

concurrentCircuitTests :: Test
concurrentCircuitTests = TestLabel "AFSM.Circuit.Concurrent" $ TestList
  [ TestCase $ do
      -- 3-stage sequential pipeline with duplicate component names across stages
      -- + slow middle stage verifying exact Epoch Barrier causal cut!
      let slowStage :: SnapCircuit IO Int Int
          slowStage = snapComponent "mid" (mkPSM (\s x -> threadDelay 1000 >> let !s' = s + x in pure (s', s')) (0 :: Int))

          staged :: StagedCircuit IO Int Int
          staged =
            pipeBounded 4
              (pipeBounded 4
                (stage "ingest" (snapComponent "acc" (foldlPSM (+) (0 :: Int))))
                (stage "middle" slowStage))
              (stage "egress" (snapComponent "acc" (foldlPSM max (0 :: Int))))

          inputsA = [1, 2, 3, 4, 5 :: Int]
          inputsB = [6, 7, 8, 9, 10 :: Int]

      -- Pure reference via flattenStagedCircuit + compilePureStaged
      let pureRef = compilePureStaged staged
      (pureAt5, pureOutA) <- execNamedSnapPSM pureRef inputsA
      let snapPureAt5 = checkpointNamedSnapshot pureAt5
      (_, pureOutB) <- execNamedSnapPSM pureAt5 inputsB

      -- Run multi-threaded pipeline with mid-flight Epoch Barrier between inputsA and inputsB
      mRes <- timeout 5000000 $ withConcurrentStaged 16 staged $ \pipe -> do
        assertEqual "pipeline stage count" 3 (psStageCount (pipelineStats pipe))
        assertEqual "disambiguated keys match flattened circuit"
          ["acc#1", "mid", "acc#2"]
          (psComponentKeys (pipelineStats pipe))
        mapM_ (feedPipeline pipe) inputsA
        -- Inject barrier while Stage 2 is still lagging, and feed inputsB right behind it!
        snapVar <- do
          -- Spawn feeder for inputsB after injecting barrier via concurrent barrier call
          eSnap <- triggerBarrierCheckpoint pipe
          mapM_ (feedPipeline pipe) inputsB
          closePipelineInput pipe
          pure eSnap
        outs <- drainPipelineOutputs pipe
        waitRes <- waitConcurrentPipeline pipe
        pure (snapVar, outs, waitRes)

      case mRes of
        Nothing -> assertFailure "3-stage Epoch Barrier test timed out"
        Just (Left issues) -> assertFailure ("Unexpected causality failure: " ++ show issues)
        Just (Right (eSnap, concOuts, waitRes)) -> do
          assertEqual "workers exited cleanly" (Right ()) waitRes
          assertEqual "concurrent outputs match pure flattened circuit bit-for-bit"
            (pureOutA ++ pureOutB)
            concOuts
          assertEqual "Epoch Barrier global snapshot matches pure tick-5 snapshot bit-for-bit"
            (Right snapPureAt5)
            eSnap

  , TestCase $ do
      -- Diamond fanoutStages + parStages with asymmetric branch latency,
      -- cross-world persistence via AFSM.Durable, and hot-restart via startConcurrentStagedFromSnapshot!
      let leftBranch :: SnapCircuit IO Int Int
          leftBranch = snapComponent "slow_sum" (mkPSM (\s x -> threadDelay 1500 >> let !s' = s + x in pure (s', s')) (0 :: Int))
          rightBranch :: SnapCircuit IO Int Int
          rightBranch = snapDelayCircuit "fast_delay" (0 :: Int)

          diamond :: StagedCircuit IO Int (Int, Int)
          diamond =
            pipeBounded 4
              (stage "scale" (namedArr "x2" (* 2) >>> snapComponent "seen" (foldlPSM (\k _ -> k + 1) (0 :: Int)) >>> namedArr "pass" id))
              (pipeBounded 4
                (fanoutStages (stage "left" leftBranch) (stage "right" rightBranch))
                (stage "post" (parStages_id_circuit)))
          parStages_id_circuit :: SnapCircuit IO (Int, Int) (Int, Int)
          parStages_id_circuit = snapComponent "pair_count" (foldlPSM (\c _ -> c + 1) (0 :: Int))
            `seqCount` ()
          seqCount :: SnapCircuit IO (Int, Int) Int -> () -> SnapCircuit IO (Int, Int) (Int, Int)
          seqCount cnt () = (namedArr "keep" id &&& cnt) >>> namedArr "drop_cnt" fst

          -- Also directly test SParStages inside the same topology!
          diamondWithPar :: StagedCircuit IO Int (Int, Int)
          diamondWithPar =
            pipeBounded 4
              (fanoutStages
                (stage "left" leftBranch)
                (stage "right" rightBranch))
              (parStages
                (stage "post_l" (snapComponent "l_acc" (foldlPSM (+) (0 :: Int))))
                (stage "post_r" (snapComponent "r_max" (foldlPSM max (0 :: Int)))))

          xs1 = [3, 1, 4, 2 :: Int]
          xs2 = [5, 9, 2, 6 :: Int]

      -- Silence unused helper warning by exercising diamond schema check too
      assertEqual "diamond stage count" 4 (length (stagedStageNames diamond))

      -- Compute pure reference on full stream xs1 ++ xs2
      let pureMachine = compilePureStaged diamondWithPar
      (pureAfter1, pureOuts1) <- execNamedSnapPSM pureMachine xs1
      (_, pureOuts2) <- execNamedSnapPSM pureAfter1 xs2
      let expectedSnap1 = checkpointNamedSnapshot pureAfter1

      mRun <- timeout 5000000 $ do
        -- Phase 1: run xs1 concurrently, take aligned diamond Epoch Barrier snapshot, stop!
        Right pipe1 <- startConcurrentStaged 8 diamondWithPar
        mapM_ (feedPipeline pipe1) xs1
        eSnap1 <- triggerBarrierCheckpoint pipe1
        closePipelineInput pipe1
        outs1 <- drainPipelineOutputs pipe1
        wait1 <- waitConcurrentPipeline pipe1
        case eSnap1 of
          Left err -> pure (Left err)
          Right snap1 -> do
            -- Persist the concurrent barrier snapshot through AFSM.Durable
            store <- newMemoryStore
            _ <- either fail pure =<< csSaveBase store (DurableRecord 4 snap1)
            Just (DurableRecord _ loadedSnap) <- either fail pure =<< csLoadBase store

            -- Phase 2: hot-start a fresh multi-threaded diamond pipeline from loadedSnap and feed xs2!
            ePipe2 <- startConcurrentStagedFromSnapshot 8 loadedSnap diamondWithPar
            case ePipe2 of
              Left err -> pure (Left err)
              Right pipe2 -> do
                mapM_ (feedPipeline pipe2) xs2
                closePipelineInput pipe2
                outs2 <- drainPipelineOutputs pipe2
                wait2 <- waitConcurrentPipeline pipe2
                pure (Right (snap1, outs1, outs2, wait1, wait2))

      case mRun of
        Nothing -> assertFailure "Diamond barrier + hot-restart test timed out"
        Just (Left err) -> assertFailure ("Diamond test failed: " ++ err)
        Just (Right (snap1, outs1, outs2, wait1, wait2)) -> do
          assertEqual "phase 1 clean exit" (Right ()) wait1
          assertEqual "phase 2 clean exit" (Right ()) wait2
          assertEqual "diamond Epoch Barrier snapshot matches pure cut" expectedSnap1 snap1
          assertEqual "phase 1 + hot-restarted phase 2 outputs match pure full run"
            (pureOuts1 ++ pureOuts2)
            (outs1 ++ outs2)

  , TestCase $ do
      -- Causality gate, hoistStagedCircuit (Identity -> IO), and backpressured stop/cancel safety
      let badStaged :: StagedCircuit IO Int Int
          badStaged = stage "bad" $
            namedLoop "no-delay" (second (snapComponent "mealy" (foldlPSM (+) (0 :: Int))) >>> namedArr "dup" (\(a, b) -> (a + b, a + b)))
      eBad <- startConcurrentStaged 4 badStaged
      case eBad of
        Left (_ : _) -> pure ()
        _            -> assertFailure "Expected startConcurrentStaged to reject non-causal circuit"

      let pureStaged :: StagedCircuit Identity Int Int
          pureStaged = pipeBounded 2
            (stage "s1" (snapComponent "sum" (foldlPSM (+) (0 :: Int))))
            (stage "s2" (snapDelayCircuit "d" (0 :: Int)))
          liftedStaged :: StagedCircuit IO Int Int
          liftedStaged = hoistStagedCircuit (pure . runIdentity) pureStaged

      mStop <- timeout 3000000 $ do
        Right pipe <- startConcurrentStaged 1 liftedStaged
        -- Fill tiny capacity=1 channels without draining outputs, then stop cooperatively
        _ <- forkIO $
          mapM_ (feedPipeline pipe) ([1 .. 20] :: [Int])
            `catch` (\BoundedChanClosed -> pure ())
        threadDelay 10000
        live <- inspectPipelineLiveStates pipe
        stopConcurrentPipeline pipe
        -- Calling triggerBarrierCheckpoint after stop must fail immediately, never hang
        eAfterStop <- triggerBarrierCheckpointTimeout 200000 pipe
        pure (live, eAfterStop)

      case mStop of
        Nothing -> assertFailure "Backpressured stopConcurrentPipeline hung!"
        Just (live, eAfterStop) -> do
          assertBool "live state map populated for stages" (Map.size live == 2)
          case eAfterStop of
            Left _  -> pure ()
            Right _ -> assertFailure "Expected barrier after stop to fail cleanly"

  , TestCase $ do
      -- Worker exception propagates cleanly and unblocks waiting triggerBarrierCheckpoint
      let explodingStage :: StagedCircuit IO Int Int
          explodingStage =
            pipeBounded 2
              (stage "boom" (snapComponent "err" (mkPSM (\s x -> if x < 0 then error "boom-input" else pure (s + x, s + x)) (0 :: Int))))
              (stage "sink" (snapComponent "cnt" (foldlPSM (\c _ -> c + 1) (0 :: Int))))
      mCrash <- timeout 3000000 $ do
        Right pipe <- startConcurrentStaged 4 explodingStage
        feedPipeline pipe 5
        feedPipeline pipe (-1)
        eBarrier <- triggerBarrierCheckpointTimeout 1000000 pipe
        wRes <- waitConcurrentPipeline pipe
        pure (eBarrier, wRes)
      case mCrash of
        Nothing -> assertFailure "Worker crash test timed out"
        Just (eBarrier, wRes) -> do
          case eBarrier of
            Left _  -> pure ()
            Right _ -> assertFailure "Expected barrier to abort after worker exception"
          case wRes of
            Left _  -> pure ()
            Right _ -> assertFailure "Expected waitConcurrentPipeline to report worker exception"
  ]

v4UnitTests :: Test
v4UnitTests = TestLabel "AFSM v0.4 Durable WAL & Concurrent Circuits" $ TestList
  [ durableTests
  , concurrentCircuitTests
  ]

--------------------------------------------------------------------------------
-- QuickCheck Property: Durable Crash/Restart Equivalence
--------------------------------------------------------------------------------

-- | Verify arbitrary sequences of steps interleaved with simulated crashes,
-- flushes, and compactions match uninterrupted in-memory execution identically.
prop_durableCrashRestartEquivalence :: [Int] -> Positive Int -> Positive Int -> Property
prop_durableCrashRestartEquivalence xs (Positive rawP) (Positive rawC) = ioProperty $ do
  let persistEvery = 1 + (rawP `mod` 3)
      compactEvery = 1 + (rawC `mod` 4)
      c :: SnapCircuit IO Int (Int, Int)
      c = snapComponent "sum" (foldlPSM (+) (0 :: Int))
            &&& snapDelayCircuit "prev" (0 :: Int)
      template = compileOptimizedNamedSnapCircuit c
      cfg = defaultDurableConfig
        { dcPersistEvery = persistEvery
        , dcCompactEvery = compactEvery
        }
      (xs1, xs2) = splitAt (length xs `div` 2) xs

  -- Uninterrupted reference
  (refFinal, refOuts) <- execNamedSnapPSM template xs
  let refSnap = checkpointNamedSnapshot refFinal

  -- Run first half, explicitly flush, simulate crash/restart, run second half!
  store <- newMemoryStore
  r0 <- either fail pure =<< openDurable cfg store template
  (r1, outs1) <- either fail pure =<< execDurable r0 xs1
  r1Flushed <- either fail pure =<< flushDurable r1
  let seqAfterHalf = durableSeq r1Flushed

  rRestarted <- either fail pure =<< openDurable cfg store template
  (r2, outs2) <- either fail pure =<< execDurable rRestarted xs2
  r2Compacted <- either fail pure =<< compactDurable r2

  pure $
    (outs1 ++ outs2 === refOuts)
      .&&. (durableSnapshot r2Compacted === refSnap)
      .&&. (durableSeq rRestarted === seqAfterHalf)

v4QuickCheckProps :: [IO Result]
v4QuickCheckProps =
  [ quickCheckResult prop_durableCrashRestartEquivalence
  ]
