{-# LANGUAGE DeriveGeneric #-}

-- | AFSM v0.5 End-to-End Showcase:
--   "Write Once, Formally Verify, Chaos-Test, Rollback, and Compile to C99 / Rust / WebAssembly+TS"
--
-- Run with:
--   cabal run afsm-v5-trading-kernel -fexamples
--   cabal run afsm-v5-trading-kernel -fexamples -- --emit-dir ./out-kernel
module Main (main) where

import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.Functor.Identity (Identity)
import qualified Data.Map.Strict as Map
import GHC.Generics (Generic)
import System.Directory (createDirectoryIfMissing)
import System.Environment (getArgs)
import System.FilePath ((</>))

import AFSM

--------------------------------------------------------------------------------
-- 1. Two-Stage Fixed-Point Trading Risk Kernel (AFSM.Kernel)
--------------------------------------------------------------------------------

orderPricer :: KernelSpec
orderPricer = KernelSpec
  { ksName  = "OrderPricer"
  , ksEnums = []
  , ksInputs =
      [ KField "price" (KFixed64 10000) -- scaled 1e4 (e.g. 100.2500 -> 1002500)
      , KField "qty"   (KFixed64 10000) -- signed quantity (+buy / -sell)
      ]
  , ksRegs =
      [ KRegDecl "last_notional" (KFixed64 10000) (VFixed64 10000 0) (kWire "notional") ]
  , ksWires =
      [ KWireDecl "notional" (KFixed64 10000) (kFixedMul 10000 (kIn "price") (kIn "qty")) ]
  , ksOutputs =
      [ KOutDecl "notional" (KFixed64 10000) (kWire "notional") ]
  }

riskBreaker :: KernelSpec
riskBreaker = KernelSpec
  { ksName  = "RiskBreaker"
  , ksEnums = [("BreakerState", ["Armed", "Tripped"])]
  , ksInputs =
      [ KField "notional" (KFixed64 10000)
      , KField "limit"    (KFixed64 10000)
      ]
  , ksRegs =
      [ KRegDecl "exposure" (KFixed64 10000) (VFixed64 10000 0)
          (kIf (kWire "trip_now") (kReg "exposure") (kWire "candidate_exp"))
      , KRegDecl "state_flag" (KEnum "BreakerState" ["Armed", "Tripped"]) (VEnum "BreakerState" 0)
          (kIf (kWire "trip_now") (litEnum "BreakerState" 1) (kReg "state_flag"))
      ]
  , ksWires =
      [ KWireDecl "candidate_exp" (KFixed64 10000) (kReg "exposure" .+| kIn "notional")
      , KWireDecl "was_tripped"   KBool (kReg "state_flag" .== litEnum "BreakerState" 1)
      , KWireDecl "trip_now"      KBool (kWire "was_tripped" .|| (kAbsSat (kWire "candidate_exp") .> kIn "limit"))
      ]
  , ksOutputs =
      [ KOutDecl "approved"     KBool (kNot (kWire "trip_now"))
      , KOutDecl "breaker"      (KEnum "BreakerState" ["Armed", "Tripped"])
          (kIf (kWire "trip_now") (litEnum "BreakerState" 1) (kReg "state_flag"))
      , KOutDecl "new_exposure" (KFixed64 10000)
          (kIf (kWire "trip_now") (kReg "exposure") (kWire "candidate_exp"))
      ]
  }

--------------------------------------------------------------------------------
-- 2. Pure Outbox Order Ledger for AFSM.Effect + AFSM.DST
--------------------------------------------------------------------------------

data Ledger = Ledger
  { lgOrdered :: !Int
  , lgFilled  :: !Int
  , lgSeen    :: ![String]
  } deriving (Eq, Show, Generic)

instance ToJSON Ledger
instance FromJSON Ledger

ledgerCircuit :: SnapCircuit Identity (KernelEvent Int Int) (Int, [EffectIntent Int])
ledgerCircuit = snapComponent "ledger" $ mkPSM stepFn (Ledger 0 0 [])
  where
    stepFn st (UserInput qty) =
      let st' = st { lgOrdered = lgOrdered st + qty }
      in pure (st', (lgFilled st', [irreversibleIntent "venue" qty]))
    stepFn st (EffectReply key filled) =
      let k = unEffectKey key
          st' = if k `elem` lgSeen st
                  then st
                  else st { lgFilled = lgFilled st + filled, lgSeen = k : lgSeen st }
      in pure (st', (lgFilled st', []))

checkLedger :: () -> CircuitSnapshot -> Either String ()
checkLedger () snap =
  case Map.lookup "ledger" (csEntries snap) of
    Nothing -> Left "missing ledger"
    Just v  -> case Aeson.fromJSON v of
      Aeson.Error e -> Left e
      Aeson.Success lg ->
        if lgFilled lg <= lgOrdered lg
          then Right ()
          else Left ("over-fill: " ++ show lg)

--------------------------------------------------------------------------------
-- Main
--------------------------------------------------------------------------------

main :: IO ()
main = do
  args <- getArgs
  let mEmitDir = case args of
        ["--emit-dir", d] -> Just d
        _                 -> Nothing

  putStrLn "=== AFSM v0.5 Verified Trading Kernel & Multi-Backend Showcase ==="

  -- 1. Compose & Validate Kernel
  kernel <- either (fail . show) pure $
    composeKernels "TradingRiskKernel" orderPricer riskBreaker [("notional", "notional")]
  putStrLn $ "[1] Composed & validated kernel: " ++ ksName kernel
    ++ " (inputs=" ++ show (length (ksInputs kernel))
    ++ ", regs=" ++ show (length (ksRegs kernel))
    ++ ", wires=" ++ show (length (ksWires kernel))
    ++ ", outputs=" ++ show (length (ksOutputs kernel)) ++ ")"

  -- 2. Formal Bounded BFS Verification via AFSM.Verify
  snapC <- either (fail . show) pure (kernelToSnapCircuit kernel)
  let limitV   = VFixed64 10000 20000
      alphabet =
        [ Map.fromList [("price", VFixed64 10000 10000), ("qty", VFixed64 10000 10000), ("limit", limitV)]
        , Map.fromList [("price", VFixed64 10000 10000), ("qty", VFixed64 10000 15000), ("limit", limitV)]
        , Map.fromList [("price", VFixed64 10000 10000), ("qty", VFixed64 10000 (-5000)), ("limit", limitV)]
        ]
      safety = always "exposure_never_exceeds_limit" $ \_ _ outMap _ ->
        case Map.lookup "new_exposure" outMap of
          Just (VFixed64 _ raw) -> abs raw <= 20000
          _                     -> False
  case checkNamedSnapCircuit (CheckConfig 16 1000) alphabet safety snapC of
    Verified states trans ->
      putStrLn $ "[2] Formal BFS proof PASSED: exposure_never_exceeds_limit ("
        ++ show states ++ " states, " ++ show trans ++ " transitions)"
    other -> fail ("Unexpected verification result: " ++ show other)

  -- 3. Compile to ISO C99, Rust (#![no_std]), and WebAssembly 1.0 + TypeScript
  c99  <- either (fail . show) pure (emitC99 kernel)
  rust <- either (fail . show) pure (emitRust (defaultRustOptions { roNoStd = True }) kernel)
  wasm <- either (fail . show) pure (emitWasm kernel)
  putStrLn $ "[3] Generated 3 native backends:"
    ++ "\n    - ISO C99 : " ++ c99HeaderName c99 ++ " (" ++ show (length (c99Header c99)) ++ " B), "
                          ++ c99SourceName c99 ++ " (" ++ show (length (c99Source c99)) ++ " B)"
    ++ "\n    - Rust    : trading_risk_kernel.rs #![no_std] (" ++ show (length rust) ++ " B)"
    ++ "\n    - Wasm+TS : kernel.wasm (" ++ show (BL.length (woWasmBytes wasm)) ++ " B), "
                          ++ "kernel.wat (" ++ show (length (woWatText wasm)) ++ " B), "
                          ++ "kernel.d.ts (" ++ show (length (woTsDecl wasm)) ++ " B), "
                          ++ "wrapper.mjs (" ++ show (length (woJsWrapper wasm)) ++ " B)"

  case mEmitDir of
    Nothing -> pure ()
    Just d  -> do
      createDirectoryIfMissing True d
      writeFile (d </> c99HeaderName c99) (c99Header c99)
      writeFile (d </> c99SourceName c99) (c99Source c99)
      writeFile (d </> "trading_risk_kernel.rs") rust
      BL.writeFile (d </> "trading_risk_kernel.wasm") (woWasmBytes wasm)
      writeFile (d </> "trading_risk_kernel.wat") (woWatText wasm)
      writeFile (d </> "trading_risk_kernel.d.ts") (woTsDecl wasm)
      writeFile (d </> "trading_risk_kernel.mjs") (woJsWrapper wasm)
      putStrLn $ "    -> Wrote all C99 / Rust / Wasm / TS artifacts to " ++ d

  -- 4. Deterministic Simulation Testing (AFSM.DST) across 10 chaos seeds
  let dstInputs = [ (t * 3, 10 :: Int) | t <- [1 .. 15] ]
      world () rng _ qty = ((), rng, Just qty)
  case fuzzDST "trading-ledger" [1 .. 10] chaosFaultConfig dstInputs () world checkLedger ledgerCircuit of
    Left f -> fail ("DST failed on seed " ++ show (dfSeed f) ++ ": " ++ dfReason f)
    Right stats ->
      putStrLn $ "[4] DST chaos fuzzing PASSED across " ++ show (length stats) ++ " seeds"
        ++ " (drops=" ++ show (sum (map dsDroppedReplies stats))
        ++ ", dups=" ++ show (sum (map dsDuplicatedCount stats))
        ++ ", crashes=" ++ show (sum (map dsInjectedCrashes stats)) ++ ")"

  -- 5. GGPO-style Speculative Rollback + Commit Fence (AFSM.Rollback)
  let rbMach = mkPSM (\s x -> let s' = s + x in pure (s', (s', [speculativeIntent "hud" s', irreversibleIntent "commit" s']))) (0 :: Int)
      e0 = mkRollbackEngine 8 rbMach
      (e1, _, _) = advancePredictedFrame 10 e0
      (e2, _, _) = advancePredictedFrame 20 e1 -- predicted 20, actual will be 5
  (e3, _)    <- either fail pure (confirmFrameInput 0 10 e2)
  (e4, rep1) <- either fail pure (confirmFrameInput 1 5 e3)
  putStrLn $ "[5] Rollback engine verified: misprediction triggered rollback="
    ++ show (rrDidRollback rep1) ++ " (depth=" ++ show (rrRollbackDepth rep1)
    ++ "), final state=" ++ show (rollbackState e4)
    ++ ", committed irreversible effects=" ++ show (length (rollbackCommittedEffects e4))
