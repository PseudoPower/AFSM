{-# LANGUAGE Arrows #-}
{-# LANGUAGE DeriveGeneric #-}

module Main (main) where

import Control.Arrow ((***), (>>>), returnA)
import Control.Concurrent (threadDelay)
import Control.Monad (forM_)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Functor.Identity (Identity(..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import GHC.Generics (Generic)

import AFSM

--------------------------------------------------------------------------------
-- Pillar 1: Closure-Free Explicit-Mode Controller (AFSM.Para)
--------------------------------------------------------------------------------

data ControlMode
  = EcoMode
  | BoostMode
  deriving (Eq, Ord, Show, Generic)

instance ToJSON ControlMode
instance FromJSON ControlMode

thermostatPSM :: PSM Identity (ControlMode, Int) (Int, Maybe ControlMode) (ControlMode, Int)
thermostatPSM =
  rSwitchPSM
    (\mode energy delta ->
        let gain = case mode of
              EcoMode   -> 1
              BoostMode -> 3
            energy' = energy + gain * delta
        in Identity (energy', (mode, energy')))
    (\newMode _ energy -> (newMode, energy))
    EcoMode
    10

demoPara :: IO ()
demoPara = do
  putStrLn "=== 1. AFSM.Para: Closure-Free Explicit-Mode Mealy Machine ==="
  let inputs =
        [ (2, Nothing)
        , (2, Just BoostMode)
        , (4, Nothing)
        , (1, Just EcoMode)
        ]
      (psmFinal, outputs) = execPurePSM thermostatPSM inputs
  putStrLn $ "  Outputs          : " ++ show outputs
  putStrLn $ "  Final flat state : " ++ show (getState psmFinal)
  putStrLn $ "  Saved state JSON : " ++ BLC.unpack (saveJSON psmFinal)
  putStrLn ""

--------------------------------------------------------------------------------
-- Pillar 2: Whole-Network SnapPSM Checkpointing & TimeTravel (AFSM.Snapshot)
--------------------------------------------------------------------------------

telemetryFilter :: SnapPSM Identity Int (Int, Int)
telemetryFilter = proc x -> do
  rec prev <- snapDelay 0 -< smoothed
      let smoothed = (x + prev) `quot` 2
  peak <- snapFoldl max 0 -< x
  returnA -< (smoothed, peak)

demoSnapshotAndTimeTravel :: IO ()
demoSnapshotAndTimeTravel = do
  putStrLn "=== 2. AFSM.Snapshot: Serializable proc Arrow & Time-Travel ==="
  let (netAt3, out1to3) = execPureSnapPSM telemetryFilter [10, 30, 20]
      snapBytes         = checkpointJSON netAt3
      (_, out4to5Orig)  = execPureSnapPSM netAt3 [50, 14]
  putStrLn $ "  Ticks 1..3 outputs       : " ++ show out1to3
  putStrLn $ "  Whole-arrow JSON snapshot: " ++ BLC.unpack snapBytes
  case restoreJSON snapBytes telemetryFilter of
    Left err -> putStrLn $ "  Restore failed: " ++ err
    Right restored -> do
      let (_, out4to5Restored) = execPureSnapPSM restored [50, 14]
      putStrLn $ "  Original ticks 4..5      : " ++ show out4to5Orig
      putStrLn $ "  Hot-restored ticks 4..5  : " ++ show out4to5Restored

  let accumMachine = foldlPSM (+) (0 :: Int)
      (tt5, baseTimeline) = runIdentity $ execTT (mkTimeTravel accumMachine) [5, 10, 15, 20]
  putStrLn $ "  Baseline timeline (0..4) : " ++ show baseTimeline
  case runIdentity (forkReplay 2 [100, 200] tt5) of
    Nothing             -> putStrLn "  Fork failed"
    Just (_, altBranch) -> putStrLn $ "  Forked from step 2       : " ++ show altBranch
  putStrLn ""

--------------------------------------------------------------------------------
-- Pillar 3: Reified SnapCircuit Compilation & Rendering (AFSM.Circuit)
--------------------------------------------------------------------------------

feedbackAccumCircuit :: SnapCircuit Identity Int (Int, Int)
feedbackAccumCircuit =
  namedLoop "accum-feedback" $
    (snapComponent "RunningSum" (foldlPSM (+) 0)
      *** snapComponent "UnitDelay(0)" (delayPSM 0))
    >>> namedArr "tapFeedback" (\(t, d) -> ((t, d), t))

demoCircuit :: IO ()
demoCircuit = do
  putStrLn "=== 3. AFSM.Circuit: Reified SnapCircuit, Diagrams & Compilation ==="
  putStrLn $ "  Circuit stats   : " ++ show (circuitStats feedbackAccumCircuit)
  putStrLn $ "  Components      : " ++ show (componentNames feedbackAccumCircuit)
  putStrLn "  Mermaid diagram :"
  putStr (renderMermaid feedbackAccumCircuit)
  putStrLn "  ASCII topology  :"
  putStr (renderASCII feedbackAccumCircuit)
  let compiled = compileSnapCircuit feedbackAccumCircuit
      (compiled', outs) = execPureSnapPSM compiled [3, 4, 5]
  putStrLn $ "  Compiled outputs: " ++ show outs
  putStrLn $ "  Compiled JSON   : " ++ BLC.unpack (checkpointJSON compiled')
  putStrLn ""

--------------------------------------------------------------------------------
-- Pillar 4: Backpressured & Multi-Rate Concurrent Pipelines (AFSM.Concurrent)
--------------------------------------------------------------------------------

demoConcurrent :: IO ()
demoConcurrent = do
  putStrLn "=== 4. AFSM.Concurrent: Backpressured Pipeline & LatestVar Sampler ==="
  inChan  <- newBoundedChan 4
  outChan <- newBoundedChan 4
  let stage1 = hoistPSM (pure . runIdentity) (foldlPSM (+) (0 :: Int))
      stage2 = hoistPSM (pure . runIdentity) (arrPSM (\s -> "sum=" ++ show s))
  (h1, h2) <- connectBoundedStages 2 stage1 stage2 inChan outChan
  forM_ [1 .. 6 :: Int] (writeBoundedChanIO inChan)
  closeBoundedChanIO inChan
  results <- drainBoundedChan outChan
  st1 <- waitStage h1
  st2 <- waitStage h2
  putStrLn $ "  Pipeline outputs : " ++ show results
  putStrLn $ "  Stage 1 final st : " ++ show st1
  putStrLn $ "  Stage 2 final st : " ++ show st2

  latest <- newLatestVar (100 :: Int)
  samplesRef <- newIORef ([] :: [Int])
  let samplerPSM = hoistPSM (pure . runIdentity) (foldlPSM (+) (0 :: Int))
  samplerH <- spawnPeriodicSampler 2000 samplerPSM latest $ \acc ->
    modifyIORef' samplesRef (acc :)
  threadDelay 3500
  writeLatestVarIO latest 250
  threadDelay 5000
  liveS <- inspectStageState samplerH
  _ <- stopStage samplerH
  sampled <- reverse <$> readIORef samplesRef
  putStrLn $ "  Live sampler st  : " ++ show liveS
  putStrLn $ "  Collected samples: " ++ show (take 3 sampled)

main :: IO ()
main = do
  demoPara
  demoSnapshotAndTimeTravel
  demoCircuit
  demoConcurrent
