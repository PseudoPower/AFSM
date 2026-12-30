-- | End-to-end AFSM v0.4 reference application combining:
--
-- 1. Single-source multi-stage Trading Risk 'StagedCircuit' (pure verify + concurrent run)
-- 2. Multi-threaded parallel diamond fanout with Epoch Barrier global checkpoint
-- 3. Crash-safe 'AFSM.Durable' WAL persistence & automatic v1 -> v2 schema hot-upgrade
-- 4. Hot-restarting a fresh concurrent pipeline directly from the migrated checkpoint!
module Main (main) where

import Data.Functor.Identity (Identity(..))

import AFSM

-- | Single-source v1 Risk Engine topology (polymorphic in monad m, so the
-- exact same definition runs deterministically under Identity AND concurrently
-- across multiple GHC threads under IO!).
riskStagedV1 :: StagedCircuit Identity Int (Int, Int)
riskStagedV1 =
  pipeBounded 8
    (stage "ingest" (snapComponent "net_pos" (foldlPSM (+) (0 :: Int))))
    (fanoutStages
      (stage "peak_risk" (snapComponent "max_pos" (foldlPSM max (0 :: Int))))
      (stage "prev_pos"  (snapDelayCircuit "last_pos" (0 :: Int))))

-- | Upgraded v2 Risk Engine topology adding an explicit breach counter stage
-- and renaming component keys.
riskStagedV2 :: StagedCircuit Identity Int ((Int, Int), Int)
riskStagedV2 =
  pipeBounded 8
    (stage "ingest" (snapComponent "position" (foldlPSM (+) (0 :: Int))))
    (fanoutStages
      (fanoutStages
        (stage "peak_risk" (snapComponent "peak_position" (foldlPSM max (0 :: Int))))
        (stage "prev_pos"  (snapDelayCircuit "prev_position" (0 :: Int))))
      (stage "breaches" (snapComponent "breach_count" (foldlPSM (\c p -> if abs p >= 50 then c + 1 else c) (0 :: Int)))))

v1ToV2Plan :: MigrationPlan
v1ToV2Plan =
  assertSourceHash (stagedSchemaHash riskStagedV1)
    <> renameKey "net_pos" "position"
    <> renameKey "max_pos" "peak_position"
    <> renameKey "last_pos" "prev_position"
    <> insertDefault "breach_count" (0 :: Int)

main :: IO ()
main = do
  putStrLn "=== AFSM v0.4 Durable & Concurrent Epoch-Barrier Pipeline ==="

  -- 1. Static causality check + pure single-threaded reference
  case compileVerifiedPureStaged riskStagedV1 of
    Left issues -> fail ("Unexpected causality issue: " ++ show issues)
    Right pureV1 -> do
      let batch1 = [20, 35, -10, 15 :: Int]
          batch2 = [25, -40, 30 :: Int]
          (pureMid, pureOuts1) = execPureNamedSnapPSM pureV1 batch1
          pureSnapMid = checkpointNamedSnapshot pureMid
      putStrLn $ "[1] Pure reference batch1 outputs: " ++ show pureOuts1

      -- 2. Lift the EXACT same definition to IO and run concurrently!
      let ioV1 = hoistStagedCircuit (pure . runIdentity) riskStagedV1
      Right pipe1 <- startConcurrentStaged 8 ioV1
      mapM_ (feedPipeline pipe1) batch1
      Right barrierSnap <- triggerBarrierCheckpoint pipe1
      closePipelineInput pipe1
      concOuts1 <- drainPipelineOutputs pipe1
      Right () <- waitConcurrentPipeline pipe1

      putStrLn $ "[2] Concurrent batch1 outputs:     " ++ show concOuts1
      putStrLn $ "    Epoch Barrier == Pure Cut?     " ++ show (barrierSnap == pureSnapMid)
      putStrLn $ "    Shared schemaHash:             " ++ csSchemaHash barrierSnap

      -- 3. Persist the concurrent barrier snapshot into AFSM.Durable, then
      --    simulate process restart onto upgraded v2 schema (auto-migration!)
      store <- newMemoryStore
      Right () <- csSaveBase store (DurableRecord 4 barrierSnap)
      let ioV2 = hoistStagedCircuit (pure . runIdentity) riskStagedV2
          v2Template = compilePureStaged ioV2
          cfgV2 = defaultDurableConfig { dcMigration = v1ToV2Plan }
      Right runnerV2 <- openDurable cfgV2 store v2Template
      putStrLn $ "[3] Durable auto-migration info:   " ++ show (durableRecoveryInfo runnerV2)
      let migratedSnapV2 = durableSnapshot runnerV2

      -- 4. Hot-start a multi-threaded v2 concurrent pipeline directly from
      --    the migrated snapshot and process batch2!
      Right pipe2 <- startConcurrentStagedFromSnapshot 8 migratedSnapV2 ioV2
      mapM_ (feedPipeline pipe2) batch2
      closePipelineInput pipe2
      outsV2 <- drainPipelineOutputs pipe2
      Right () <- waitConcurrentPipeline pipe2
      putStrLn $ "[4] Hot-restarted concurrent v2 batch2 outputs: " ++ show outsV2
