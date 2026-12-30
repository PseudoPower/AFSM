{-# LANGUAGE DeriveGeneric #-}

-- | End-to-end AFSM v0.3 showcase demonstrating the unified PL + Engineering stack:
--
-- 1. Static tropical-semiring causality verification (catching <<loop>> at compile time)
-- 2. Schema-preserving AST optimization + zero-unit-state compilation
-- 3. Bounded BFS formal model checking on a safety-critical elevator circuit
-- 4. Component-level SnapshotDiff + atomic v1 -> v2 schema hot migration
-- 5. Branching counterfactual trace recording -> offline single-file HTML debugger
module Main (main) where

import Control.Arrow ((>>>), (&&&), second)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as Aeson
import Data.Functor.Identity (Identity)
import qualified Data.Map.Strict as Map
import GHC.Generics (Generic)
import System.Environment (getArgs)

import AFSM

--------------------------------------------------------------------------------
-- 1. Feedback Causality Check & Optimization
--------------------------------------------------------------------------------

buggyFeedback :: SnapCircuit Identity Int Int
buggyFeedback =
  namedLoop "missing-delay" $
    second (snapComponent "mealy-sum" (foldlPSM (+) (0 :: Int)))
      >>> namedArr "combine" (\(x, prev) -> let s = x + prev in (s, s))

safeFeedback :: SnapCircuit Identity Int Int
safeFeedback =
  CId
    >>> namedArr "pre-offset" (+ 0)
    >>> namedArr "pre-scale" (* 1)
    >>> namedLoop "delayed-acc"
          (second (snapDelayCircuit "reg" (0 :: Int))
            >>> namedArr "combine" (\(x, prev) -> let s = x + prev in (s, s)))
    >>> CId

--------------------------------------------------------------------------------
-- 2. Formal Model Checking on an Elevator Safety Circuit
--------------------------------------------------------------------------------

data ElevCmd = CmdUp | CmdDown | CmdOpenDoor | CmdCloseDoor | CmdIdle
  deriving (Eq, Ord, Show, Generic)

instance ToJSON ElevCmd
instance FromJSON ElevCmd

data ElevState = ElevState
  { esFloor    :: !Int
  , esDoorOpen :: !Bool
  , esMoving   :: !Bool
  } deriving (Eq, Ord, Show, Generic)

instance ToJSON ElevState
instance FromJSON ElevState

-- Buggy controller: forgets to check esDoorOpen before starting CmdUp!
buggyElevatorPSM :: PSM Identity ElevState ElevCmd ElevState
buggyElevatorPSM = mkPSM step (ElevState 0 False False)
  where
    step st cmd = pure (st', st')
      where
        st' = case cmd of
          CmdOpenDoor  -> st { esDoorOpen = True, esMoving = False }
          CmdCloseDoor -> st { esDoorOpen = False }
          CmdUp        -> st { esFloor = min 2 (esFloor st + 1), esMoving = True }
          CmdDown      -> st { esFloor = max 0 (esFloor st - 1), esMoving = not (esDoorOpen st) }
          CmdIdle      -> st { esMoving = False }

-- Fixed controller: enforces hardware interlock (door must be closed to move).
safeElevatorPSM :: PSM Identity ElevState ElevCmd ElevState
safeElevatorPSM = mkPSM step (ElevState 0 False False)
  where
    step st cmd = pure (st', st')
      where
        st' = case cmd of
          CmdOpenDoor
            | not (esMoving st) -> st { esDoorOpen = True }
            | otherwise         -> st
          CmdCloseDoor -> st { esDoorOpen = False }
          CmdUp
            | not (esDoorOpen st) && esFloor st < 2 -> st { esFloor = esFloor st + 1, esMoving = True }
            | otherwise -> st { esMoving = False }
          CmdDown
            | not (esDoorOpen st) && esFloor st > 0 -> st { esFloor = esFloor st - 1, esMoving = True }
            | otherwise -> st { esMoving = False }
          CmdIdle -> st { esMoving = False }

mkElevatorCircuit :: PSM Identity ElevState ElevCmd ElevState -> SnapCircuit Identity ElevCmd ElevState
mkElevatorCircuit ctrl =
  snapComponent "controller" ctrl

elevatorSafetySpec :: Spec CircuitSnapshot ElevCmd ElevState
elevatorSafetySpec =
  stateInvariant "door-open-never-moving" $ \snap ->
    case Map.lookup "controller" (csEntries snap) >>= decodeElev of
      Nothing -> False
      Just st -> not (esDoorOpen st && esMoving st)
  where
    decodeElev v = case Aeson.fromJSON v of
      Aeson.Success s -> Just s
      Aeson.Error _   -> Nothing

--------------------------------------------------------------------------------
-- 3. Schema Migration (v1 -> v2) & Counterfactual Trace + Offline HTML
--------------------------------------------------------------------------------

riskCircuitV1 :: SnapCircuit Identity Int (Int, Int)
riskCircuitV1 =
  snapComponent "exposure" (foldlPSM (+) (0 :: Int))
    &&& snapComponent "peak" (foldlPSM max (0 :: Int))

riskCircuitV2 :: SnapCircuit Identity Int ((Int, Int), Int)
riskCircuitV2 =
  (snapComponent "net_exposure" (foldlPSM (+) (0 :: Int))
    &&& snapComponent "peak_scaled" (foldlPSM max (0 :: Int)))
    &&& snapComponent "tick_count" (foldlPSM (\c _ -> c + 1) (0 :: Int))

v1ToV2Plan :: MigrationPlan
v1ToV2Plan =
  assertSourceHash (circuitSchemaHash riskCircuitV1)
    <> renameKey "exposure" "net_exposure"
    <> renameKey "peak" "peak_scaled"
    <> transformKeyTyped "peak_scaled" (\p -> Right ((p :: Int) * 100))
    <> insertDefault "tick_count" (0 :: Int)

parseOutDir :: [String] -> Maybe FilePath
parseOutDir ("--write-html" : dir : _) = Just dir
parseOutDir _                          = Nothing

main :: IO ()
main = do
  mOutDir <- parseOutDir <$> getArgs
  putStrLn "=== AFSM v0.3 Unified PL + Engineering Showcase ==="

  -- 1. Causality + Optimization
  putStrLn "\n[1] Static Causality & Schema-Preserving Optimization"
  putStrLn $ "  buggyFeedback causal? " ++ show (isCausal buggyFeedback)
  putStrLn $ "  safeFeedback  causal? " ++ show (isCausal safeFeedback)
  let (optSafe, optStats) = optimizeCircuitWithStats safeFeedback
  putStrLn $ "  schemaHash preserved? " ++ show (circuitSchemaHash safeFeedback == circuitSchemaHash optSafe)
  putStrLn $ "  eliminated IDs=" ++ show (osEliminatedIds optStats)
    ++ ", fusedPure=" ++ show (osFusedPureArrows optStats)
  case compileVerifiedCircuit safeFeedback of
    Left issues -> putStrLn $ "  Unexpected causality failure: " ++ show issues
    Right compiled ->
      putStrLn $ "  safeFeedback [1..5] = " ++ show (evalPureNamedSnapPSM compiled [1, 2, 3, 4, 5])

  -- 2. Formal BFS Model Checking
  putStrLn "\n[2] Bounded BFS Formal Verification (Elevator Safety)"
  let alphabet = [CmdUp, CmdDown, CmdOpenDoor, CmdCloseDoor, CmdIdle]
      buggyCircuit = mkElevatorCircuit buggyElevatorPSM
      safeCircuit  = mkElevatorCircuit safeElevatorPSM
  case checkNamedSnapCircuit defaultCheckConfig alphabet elevatorSafetySpec buggyCircuit of
    Violated ce -> do
      putStrLn $ "  Buggy elevator counterexample found in " ++ show (length (ceSteps ce)) ++ " step(s): " ++ show (ceInputs ce)
      let ceTrace = counterexampleToTrace "Buggy Elevator Counterexample" ce
          ceHtml  = renderDebugHTML "Buggy Elevator Counterexample" buggyCircuit ceTrace
      putStrLn $ "  Generated offline counterexample HTML debugger (" ++ show (length ceHtml) ++ " bytes)"
      case mOutDir of
        Just dir -> do
          let fp = dir ++ "/afsm_elevator_counterexample.html"
          writeDebugHTML fp "Buggy Elevator Counterexample" buggyCircuit ceTrace
          putStrLn $ "  Wrote " ++ fp
        Nothing -> pure ()
    other -> putStrLn $ "  Unexpected result: " ++ show other

  let safeRes = checkNamedSnapCircuit defaultCheckConfig alphabet elevatorSafetySpec safeCircuit
  putStrLn $ "  Safe elevator verification: " ++ show safeRes

  -- 3. Hot Migration v1 -> v2
  putStrLn "\n[3] Declarative Schema Hot Migration (v1 -> v2)"
  let mV1 = compileOptimizedNamedSnapCircuit riskCircuitV1
      (mV1', _) = execPureNamedSnapPSM mV1 [10, 25, -5]
      snapV1 = checkpointNamedSnapshot mV1'
      mV2Template = compileOptimizedNamedSnapCircuit riskCircuitV2
  case migrateAndRestoreNamed v1ToV2Plan snapV1 mV2Template of
    Left err -> putStrLn $ "  Migration failed: " ++ err
    Right mV2 -> do
      let (_, outV2) = execPureNamedSnapPSM mV2 [15]
      putStrLn $ "  v1 snapshot migrated -> v2 next step output: " ++ show outV2

  -- 4. Counterfactual Branching Trace + Offline HTML Debugger
  putStrLn "\n[4] Delta Trace Recorder + Counterfactual Fork -> Offline HTML"
  let rec0 = mkCircuitRecorder "Risk Exposure Demo" (compileOptimizedNamedSnapCircuit riskCircuitV1)
      (rec1, mainOuts) = execPureRecorder rec0 [10, 25, -5, 40, -10]
  case forkPureRecorderBranch "stress-shock" "main" 2 [100, -50, 20] rec1 of
    Left err -> putStrLn $ "  Fork failed: " ++ err
    Right (rec2, forkOuts) -> do
      let trace = exportCircuitTrace rec2
          html  = renderDebugHTML "Risk Exposure Counterfactual Debugger" riskCircuitV1 trace
      putStrLn $ "  main outputs:         " ++ show mainOuts
      putStrLn $ "  stress-shock outputs: " ++ show forkOuts
      putStrLn $ "  branches recorded:    " ++ show (listRecorderBranches rec2)
      putStrLn $ "  offline HTML size:    " ++ show (length html) ++ " bytes"
      case mOutDir of
        Just dir -> do
          let fp = dir ++ "/afsm_risk_debugger.html"
          writeDebugHTML fp "Risk Exposure Counterfactual Debugger" riskCircuitV1 trace
          putStrLn $ "  Wrote " ++ fp
        Nothing -> pure ()
