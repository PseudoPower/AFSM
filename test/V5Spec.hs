{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}

module V5Spec
  ( v5UnitTests
  , v5QuickCheckProps
    -- * Shared kernel fixtures (reused by KernelJSONSpec)
  , tortureKernel
  , orderPricerKernel
  , riskBreakerKernel
  , arrayEdgeCasesKernel
  , ringBufferAvgKernel
  , microStepSortKernel
  , largeMemKernel
  ) where

import Control.Exception (finally)
import Control.Monad (forM_, unless, when)
import Data.Aeson (FromJSON, ToJSON)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import Data.Functor.Identity (Identity, runIdentity)
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int32, Int64)
import Data.List (isInfixOf, sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Vector as V
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import GHC.Generics (Generic)
import Numeric (showHex)
import System.Directory
  ( createDirectoryIfMissing
  , findExecutable
  , getTemporaryDirectory
  , removePathForcibly
  )
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.FilePath ((</>))
import System.Process (readProcessWithExitCode)

import Test.HUnit
import Test.QuickCheck

import AFSM

--------------------------------------------------------------------------------
-- Shared Helpers
--------------------------------------------------------------------------------

withTempDir :: String -> (FilePath -> IO a) -> IO a
withTempDir tag action = do
  tmp <- getTemporaryDirectory
  let dir = tmp </> ("afsm-v5-" ++ tag)
  removePathForcibly dir
  createDirectoryIfMissing True dir
  action dir `finally` removePathForcibly dir

expectRight :: Show e => String -> Either e a -> IO a
expectRight ctx (Left err) = assertFailure (ctx ++ ": unexpected Left: " ++ show err) >> error "unreachable"
expectRight _   (Right x)  = pure x

hexWord64 :: Word64 -> String
hexWord64 w =
  let h = showHex w ""
  in replicate (max 0 (16 - length h)) '0' ++ h

formatKVal :: KVal -> String
formatKVal (VBool True)     = "1"
formatKVal (VBool False)    = "0"
formatKVal (VI32 n)         = show n
formatKVal (VI64 n)         = show n
formatKVal (VFixed64 _ raw) = show raw
formatKVal (VEnum _ tag)    = show tag
formatKVal (VF64 d)
  | isNaN d   = "NaN"
  | otherwise = hexWord64 (castDoubleToWord64 d)

formatInputVal :: KVal -> String
formatInputVal (VF64 d) = hexWord64 (castDoubleToWord64 d)
formatInputVal v        = formatKVal v

--------------------------------------------------------------------------------
-- 1. AFSM.Effect Unit Tests
--------------------------------------------------------------------------------

data OrderState = OrderState
  { osOrdersSent  :: !Int
  , osFilledTotal :: !Int
  , osSeenReplies :: ![String]
  } deriving (Eq, Show, Generic)

instance ToJSON OrderState
instance FromJSON OrderState

orderCircuit :: SnapCircuit IO (KernelEvent Int Int) (OrderState, [EffectIntent Int])
orderCircuit = snapComponent "order_engine" $ mkPSM stepFn (OrderState 0 0 [])
  where
    stepFn st (UserInput qty) =
      let st' = st { osOrdersSent = osOrdersSent st + 1 }
          intent = irreversibleIntent "order_engine" qty
      in pure (st', (st', [intent]))
    stepFn st (EffectReply key filled) =
      let k = unEffectKey key
          st' = if k `elem` osSeenReplies st
                  then st
                  else st { osFilledTotal = osFilledTotal st + filled
                          , osSeenReplies = k : osSeenReplies st
                          }
      in pure (st', (st', []))

cascadingCircuit :: SnapCircuit IO (KernelEvent Int Int) (Int, [EffectIntent Int])
cascadingCircuit = snapComponent "cascade" $ mkPSM stepFn (0 :: Int)
  where
    stepFn acc (UserInput x) =
      pure (acc + x, (acc + x, [irreversibleIntent "hop1" x]))
    stepFn acc (EffectReply _ res) =
      if res < 10
        then pure (acc + res, (acc + res, [irreversibleIntent "hop2" (res * 10)]))
        else pure (acc + res, (acc + res, []))

effectUnitTests :: Test
effectUnitTests = TestLabel "AFSM.Effect" $ TestList
  [ TestCase $ withTempDir "effect-basic" $ \dir -> do
      execCalls <- newIORef (0 :: Int)
      let store   = fileJournalStore (dir </> "state")
          journal = fileEffectJournal (dir </> "journal")
          handler = EffectHandler
            { ehExecute = \_ qty -> do
                modifyIORef' execCalls (+ 1)
                pure (Right (qty * 2))
            , ehReconcile = \_ _ -> pure ReconciledNotExecuted
            }
          template = compileOptimizedNamedSnapCircuit orderCircuit
      runner0 <- openDurableEffect defaultDurableEffectConfig store journal handler template
                   >>= expectRight "openDurableEffect"
      (runner1, rep1) <- stepDurableEffect runner0 10 >>= expectRight "stepDurableEffect"
      assertEqual "primary ordersSent" 1 (osOrdersSent (esrPrimaryOutput rep1))
      assertEqual "reply filledTotal" [20] (map osFilledTotal (esrReplyOutputs rep1))
      assertEqual "executed keys count" 1 (length (esrExecutedKeys rep1))
      assertEqual "replayed keys empty" [] (esrReplayedKeys rep1)
      calls1 <- readIORef execCalls
      assertEqual "external executed once" 1 calls1
      assertEqual "journal cache has 1 completed entry" 1 (Map.size (durableEffectJournalCache runner1))

  , TestCase $ withTempDir "effect-crash-replay-and-reconcile" $ \dir -> do
      execCalls      <- newIORef (0 :: Int)
      reconcileCalls <- newIORef (0 :: Int)
      let store    = fileJournalStore (dir </> "state")
          journal  = fileEffectJournal (dir </> "journal")
          template = compileOptimizedNamedSnapCircuit orderCircuit
          -- Pre-seed journal with:
          -- (a) a completed record for key "0:order_engine:0" (simulating crash after effect commit, before state commit)
          -- (b) a pending record for key "2:order_engine:0" (simulating crash mid-call)
          key0 = mkEffectKey 0 "order_engine" 0
          key2 = mkEffectKey 2 "order_engine" 0
      _ <- ejAppend journal (EffectRecord key0 (EffectCompleted (Aeson.toJSON (5 :: Int)) (Aeson.toJSON (99 :: Int))))
      _ <- ejAppend journal (EffectRecord key2 (EffectPending (Aeson.toJSON (7 :: Int))))
      -- Also append a torn tail line to effects.jsonl to verify crash recovery
      appendFile (dir </> "journal" </> "effects.jsonl") "{\"erKey\":\"torn-half-json"

      let handler = EffectHandler
            { ehExecute = \_ qty -> do
                modifyIORef' execCalls (+ 1)
                pure (Right (qty * 10))
            , ehReconcile = \k _ -> do
                modifyIORef' reconcileCalls (+ 1)
                if k == key2
                  then pure (ReconciledResult 77)
                  else pure ReconciledNotExecuted
            }

      runner0 <- openDurableEffect defaultDurableEffectConfig store journal handler template
                   >>= expectRight "openDurableEffect after torn tail"
      -- Recover pending key2 first via recoverPendingEffects
      (_, recOuts) <- recoverPendingEffects runner0
                        >>= expectRight "recoverPendingEffects"
      assertEqual "recoverPendingEffects fed reply 77" [(key2, 77)] (map (\(k, s) -> (k, osFilledTotal s)) recOuts)
      recN <- readIORef reconcileCalls
      assertEqual "ehReconcile invoked once" 1 recN
      exN0 <- readIORef execCalls
      assertEqual "ehExecute not called for reconciled effect" 0 exN0

      -- Now step with fresh seq=0 on a fresh state store sharing the same journal (key0 already EffectCompleted)
      let storeFresh = fileJournalStore (dir </> "state-fresh")
      runnerFresh <- openDurableEffect defaultDurableEffectConfig storeFresh journal handler template
                       >>= expectRight "openDurableEffect fresh state + populated journal"
      (_, repCached) <- stepDurableEffect runnerFresh 5 >>= expectRight "stepDurableEffect cached replay"
      assertEqual "replayed cached result 99" [99] (map osFilledTotal (esrReplyOutputs repCached))
      assertEqual "replayed key recorded" [key0] (esrReplayedKeys repCached)
      exN1 <- readIORef execCalls
      assertEqual "zero external calls on cached replay" 0 exN1

  , TestCase $ withTempDir "effect-reconcile-not-executed-retries" $ \dir -> do
      execCalls <- newIORef (0 :: Int)
      let store    = fileJournalStore (dir </> "state")
          journal  = fileEffectJournal (dir </> "journal")
          template = compileOptimizedNamedSnapCircuit orderCircuit
          key0     = mkEffectKey 0 "order_engine" 0
      _ <- ejAppend journal (EffectRecord key0 (EffectPending (Aeson.toJSON (4 :: Int))))
      let handler = EffectHandler
            { ehExecute = \_ qty -> do
                modifyIORef' execCalls (+ 1)
                pure (Right (qty + 100))
            , ehReconcile = \_ _ -> pure ReconciledNotExecuted
            }
      runner0 <- openDurableEffect defaultDurableEffectConfig store journal handler template
                   >>= expectRight "openDurableEffect"
      (_, rep) <- stepDurableEffect runner0 4 >>= expectRight "stepDurableEffect retry"
      assertEqual "retried execute produced 104" [104] (map osFilledTotal (esrReplyOutputs rep))
      assertEqual "executed keys has key0" [key0] (esrExecutedKeys rep)
      exN <- readIORef execCalls
      assertEqual "ehExecute called once on retry" 1 exN

  , TestCase $ do
      -- In-memory journal + multi-hop cascading replies
      store   <- newMemoryStore
      journal <- newMemoryEffectJournal
      let handler = EffectHandler
            { ehExecute   = \_ x -> pure (Right (x + 1))
            , ehReconcile = \_ _ -> pure ReconciledNotExecuted
            }
          template = compileOptimizedNamedSnapCircuit cascadingCircuit
      runner0 <- openDurableEffect defaultDurableEffectConfig store journal handler template
                   >>= expectRight "openDurableEffect cascade"
      -- Input 3 -> acc=3, emit hop1(3) -> reply 4 (<10) -> acc=7, emit hop2(40) -> reply 41 (>=10) -> acc=48
      (_, rep) <- stepDurableEffect runner0 3 >>= expectRight "stepDurableEffect cascade"
      assertEqual "primary output" 3 (esrPrimaryOutput rep)
      assertEqual "cascading reply outputs" [7, 48] (esrReplyOutputs rep)
      assertEqual "2 effects executed across hops" 2 (length (esrExecutedKeys rep))
  ]

--------------------------------------------------------------------------------
-- 2. AFSM.DST Unit Tests
--------------------------------------------------------------------------------

data LedgerState = LedgerState
  { lsOrdered :: !Int
  , lsFilled  :: !Int
  , lsSeen    :: ![String]
  } deriving (Eq, Show, Generic)

instance ToJSON LedgerState
instance FromJSON LedgerState

mkLedgerCircuit :: Bool -> SnapCircuit Identity (KernelEvent Int Int) (Int, [EffectIntent Int])
mkLedgerCircuit dedupEnabled = snapComponent "ledger" $ mkPSM stepFn (LedgerState 0 0 [])
  where
    stepFn st (UserInput qty) =
      let st' = st { lsOrdered = lsOrdered st + qty }
      in pure (st', (lsFilled st', [irreversibleIntent "exchange" qty]))
    stepFn st (EffectReply key filled) =
      let k = unEffectKey key
          alreadySeen = dedupEnabled && (k `elem` lsSeen st)
          st' = if alreadySeen
                  then st
                  else st { lsFilled = lsFilled st + filled
                          , lsSeen   = k : lsSeen st
                          }
      in pure (st', (lsFilled st', []))

checkLedgerInvariant :: () -> CircuitSnapshot -> Either String ()
checkLedgerInvariant () snap =
  case Map.lookup "ledger" (csEntries snap) of
    Nothing -> Left "missing ledger component"
    Just v  ->
      case Aeson.fromJSON v of
        Aeson.Error e -> Left ("decode error: " ++ e)
        Aeson.Success st ->
          if lsFilled st <= lsOrdered st
            then Right ()
            else Left ("over-fill violation: filled=" ++ show (lsFilled st) ++ " > ordered=" ++ show (lsOrdered st))

dstWorld :: () -> SimRng -> EffectKey -> Int -> ((), SimRng, Maybe Int)
dstWorld () rng _ qty = ((), rng, Just qty)

dstUnitTests :: Test
dstUnitTests = TestLabel "AFSM.DST" $ TestList
  [ TestCase $ do
      -- Seed reproducibility: identical seed => identical stats and CircuitTrace
      let inputs = [ (t * 5, 10 :: Int) | t <- [1 .. 15] ]
          r1 = runDST "repro" 0xCAFEBABE12345678 chaosFaultConfig inputs () dstWorld checkLedgerInvariant (mkLedgerCircuit True)
          r2 = runDST "repro" 0xCAFEBABE12345678 chaosFaultConfig inputs () dstWorld checkLedgerInvariant (mkLedgerCircuit True)
      assertEqual "identical seed yields identical DSTResult" r1 r2
      case r1 of
        DSTFailed f -> assertFailure ("Expected idempotent ledger to pass: " ++ dfReason f)
        DSTPassed stats _ -> do
          assertBool "processed events > 15" (dsEventsProcessed stats > 15)
          assertBool "injected faults occurred" (dsDroppedReplies stats + dsDuplicatedCount stats + dsInjectedCrashes stats > 0)

  , TestCase $ do
      -- Bug catching: non-idempotent ledger MUST fail under duplicate reply injection
      -- and export a valid interactive Debug HTML trace!
      let inputs = [ (t * 2, 10 :: Int) | t <- [1 .. 20] ]
          dupCfg = defaultFaultConfig { fcDuplicateProb = 0.6, fcMaxDelay = 4 }
          buggyC = mkLedgerCircuit False
      case runDST "buggy-ledger" 42 dupCfg inputs () dstWorld checkLedgerInvariant buggyC of
        DSTPassed _ _ -> assertFailure "Expected non-idempotent ledger to fail under duplicate delivery!"
        DSTFailed failure -> do
          assertBool "failure reason mentions over-fill" ("over-fill" `isInfixOf` dfReason failure)
          let html = renderDebugHTML "DST Buggy Ledger" buggyC (dfTrace failure)
          assertBool "failure trace renders to standalone HTML" ("<!DOCTYPE html>" `isInfixOf` html)
          assertBool "HTML embeds seed title" ("seed=42" `isInfixOf` html)

  , TestCase $ do
      -- Multi-seed fuzzing: fixed idempotent ledger passes 25 chaos seeds!
      let inputs = [ (t * 3, 5 :: Int) | t <- [1 .. 20] ]
          seeds  = [1001 .. 1025]
      case fuzzDST "idempotent-ledger" seeds chaosFaultConfig inputs () dstWorld checkLedgerInvariant (mkLedgerCircuit True) of
        Left failure -> assertFailure ("Unexpected DST failure on seed " ++ show (dfSeed failure) ++ ": " ++ dfReason failure)
        Right statsList -> do
          assertEqual "all 25 seeds passed" 25 (length statsList)
          assertBool "chaos injected drops across suite" (sum (map dsDroppedReplies statsList) > 0)
          assertBool "chaos injected duplicates across suite" (sum (map dsDuplicatedCount statsList) > 0)
          assertBool "chaos injected crashes across suite" (sum (map dsInjectedCrashes statsList) > 0)
  ]

--------------------------------------------------------------------------------
-- 3. AFSM.Rollback Unit & QuickCheck Tests
--------------------------------------------------------------------------------

-- | Deterministic game/ledger machine emitting both speculative and irreversible effects.
rollbackTestMachine :: PSM Identity Int Int (Int, [EffectIntent Int])
rollbackTestMachine = mkPSM stepFn 0
  where
    stepFn st x =
      let st'  = st * 2 + x
          spec = speculativeIntent "render" st'
          irr  = [ irreversibleIntent "score_commit" st' | even st' ]
      in pure (st', (st', spec : irr))

rollbackUnitTests :: Test
rollbackUnitTests = TestLabel "AFSM.Rollback" $ TestList
  [ TestCase $ do
      -- Exact prediction => zero rollback, immediate commit fence advancement
      let e0 = mkRollbackEngine 16 rollbackTestMachine
          (e1, out0, spec0) = advancePredictedFrame 3 e0
      assertEqual "frame 0 output" 3 out0
      assertEqual "only speculative emitted before confirmation" [SpeculativeEffect] (map eiTag spec0)
      assertEqual "nothing committed yet" [] (rollbackCommittedEffects e1)
      (e2, rep0) <- expectRight "confirm 0" (confirmFrameInput 0 3 e1)
      assertEqual "zero rollback on exact prediction" False (rrDidRollback rep0)
      assertEqual "zero rollback depth" 0 (rrRollbackDepth rep0)
      assertEqual "confirmed frame advanced to 1" 1 (rollbackConfirmedFrame e2)

  , TestCase $ do
      -- Misprediction rollback + out-of-order confirmation + commit fence isolation
      let e0 = mkRollbackEngine 16 rollbackTestMachine
          -- Predict frames 0, 1, 2 with inputs [2, 1, 1]
          -- Frame 0: st 0 -> 2 (even -> irrev 2)
          -- Frame 1 (WRONG prediction 1): st 2 -> 5 (odd -> no irrev)
          -- Frame 2: st 5 -> 11 (odd -> no irrev)
          (e1, _, _) = advancePredictedFrame 2 e0
          (e2, _, _) = advancePredictedFrame 1 e1
          (e3, _, _) = advancePredictedFrame 1 e2
      -- Confirm frame 2 OUT OF ORDER first (authoritative input 1 matches prediction 1)
      (e4, rep2) <- expectRight "confirm 2 ooo" (confirmFrameInput 2 1 e3)
      assertEqual "ooo confirmation matches prediction => no rollback" False (rrDidRollback rep2)
      assertEqual "confirmed fence still 0 (frame 0 & 1 unconfirmed)" 0 (rollbackConfirmedFrame e4)
      assertEqual "no irreversible committed behind fence" [] (rrNewlyCommitted rep2)

      -- Confirm frame 0 (exact match 2) -> fence advances to 1, commits (0, 2)
      (e5, rep0) <- expectRight "confirm 0" (confirmFrameInput 0 2 e4)
      assertEqual "fence at 1" 1 (rollbackConfirmedFrame e5)
      assertEqual "committed frame 0 irrev" [(0, irreversibleIntent "score_commit" 2)] (rrNewlyCommitted rep0)

      -- Now confirm frame 1 with authoritative input 2 (DISAGREES with prediction 1!)
      -- Rollback re-simulates frames 1 & 2:
      -- Frame 1: st 2 -> 2*2 + 2 = 6 (even -> irrev 6)
      -- Frame 2: st 6 -> 2*6 + 1 = 13 (odd -> no irrev)
      -- Since frame 2 was ALREADY confirmed earlier, fence jumps straight to 3!
      (e6, rep1) <- expectRight "confirm 1 mispredict" (confirmFrameInput 1 2 e5)
      assertEqual "did rollback" True (rrDidRollback rep1)
      assertEqual "rollback depth 2 (frames 1 and 2)" 2 (rrRollbackDepth rep1)
      assertEqual "latest recomputed output is 13" (Just 13) (rrLatestOutput rep1)
      assertEqual "fence jumped to 3" 3 (rollbackConfirmedFrame e6)
      assertEqual "newly committed has authoritative frame 1 irrev 6"
        [(1, irreversibleIntent "score_commit" 6)]
        (rrNewlyCommitted rep1)
      assertEqual "final rollback state equals authoritative 13" 13 (rollbackState e6)
      assertEqual "total committed matches sequential authoritative run"
        [(0, irreversibleIntent "score_commit" 2), (1, irreversibleIntent "score_commit" 6)]
        (rollbackCommittedEffects e6)
  ]

-- | QuickCheck property: for ANY sequence of authoritative inputs, ANY wrong
-- local predictions, and ANY out-of-order confirmation permutation, the final
-- state and committed IrreversibleEffects equal sequential authoritative execution!
prop_rollbackEquivalence :: [(Int, Int, Int)] -> Property
prop_rollbackEquivalence rawTrips =
  let trips     = take 24 rawTrips
      n         = length trips
      authIns   = [ (x `mod` 7) - 3 | (x, _, _) <- trips ]
      predIns   = [ (p `mod` 7) - 3 | (_, p, _) <- trips ]
      -- Deterministic permutation from sort keys
      confOrder = map fst (sortOn snd (zip [0 .. n - 1] [ k | (_, _, k) <- trips ]))
      -- Sequential authoritative reference
      (refFinal, refOuts) = execPurePSM rollbackTestMachine authIns
      refState = getState refFinal
      refCommitted =
        [ (i, eff)
        | (i, (_, effs)) <- zip [0 :: Int ..] refOuts
        , eff <- effs
        , eiTag eff == IrreversibleEffect
        ]
      -- Rollback engine: predict all frames, then confirm in arbitrary out-of-order permutation
      eng0 = mkRollbackEngine (max 1 (n + 2)) rollbackTestMachine
      engPred = foldl (\e p -> let (e', _, _) = advancePredictedFrame p e in e') eng0 predIns
      engConfRes = foldl
        (\acc idx -> do
          e <- acc
          (e', _) <- confirmFrameInput idx (authIns !! idx) e
          Right e')
        (Right engPred)
        confOrder
  in case engConfRes of
       Left err -> counterexample ("confirmFrameInput failed: " ++ err) False
       Right engFinal ->
         (rollbackState engFinal === refState)
         .&&. (rollbackConfirmedFrame engFinal === n)
         .&&. (rollbackCommittedEffects engFinal === refCommitted)

--------------------------------------------------------------------------------
-- 4. AFSM.Kernel Unit Tests & Torture / Composed Kernel Specs
--------------------------------------------------------------------------------

-- | Comprehensive torture kernel exercising EVERY KType, KUnOp, KBinOp, EIf,
-- EClamp, out-of-order wires, and cross-coupled two-phase synchronous registers.
tortureKernel :: KernelSpec
tortureKernel = (emptyKernel "TortureKernel")
  { ksEnums = [("Mode", ["Idle", "Active", "Fault"])]
  , ksInputs =
      [ KField "in_b"   KBool
      , KField "in_i32" KI32
      , KField "in_b32" KI32
      , KField "in_i64" KI64
      , KField "in_b64" KI64
      , KField "in_fx1" (KFixed64 10000)
      , KField "in_fx2" (KFixed64 10000)
      , KField "in_f1"  KF64
      , KField "in_f2"  KF64
      , KField "in_m"   (KEnum "Mode" ["Idle", "Active", "Fault"])
      ]
  , ksRegs =
      [ KRegDecl "reg_a"    KI32 (VI32 7) (kReg "reg_b" .+| kIn "in_i32")
      , KRegDecl "reg_b"    KI32 (VI32 (-3)) (kReg "reg_a" .-| kIn "in_b32")
      , KRegDecl "reg_acc"  KI64 (VI64 100) (kReg "reg_acc" .+| kWire "w_i64_mix")
      , KRegDecl "reg_fx"   (KFixed64 10000) (VFixed64 10000 10000) (kWire "w_fx_mul")
      , KRegDecl "reg_mode" (KEnum "Mode" ["Idle", "Active", "Fault"]) (VEnum "Mode" 0)
          (kIf (kWire "w_flag") (litEnum "Mode" 2) (kIn "in_m"))
      ]
  -- Intentionally declare w_outer BEFORE w_i64_mix to verify topological sorting!
  , ksWires =
      [ KWireDecl "w_flag" KBool
          ((kIn "in_b" .&& kNot (kIn "in_m" .== litEnum "Mode" 0))
           .|| (kIn "in_i32" .< kIn "in_b32"))
      , KWireDecl "w_i64_mix" KI64
          (kClamp (kIn "in_i64" .+| kI32ToI64 (kReg "reg_a")) (litI64 (-1000000)) (litI64 1000000))
      , KWireDecl "w_fx_mul" (KFixed64 10000)
          (kFixedMul 10000 (kIn "in_fx1" .+| kReg "reg_fx") (kIn "in_fx2"))
      ]
  , ksOutputs =
      [ KOutDecl "o_i32_add_w"  KI32 (kIn "in_i32" .+ kIn "in_b32")
      , KOutDecl "o_i32_sub_w"  KI32 (kIn "in_i32" .- kIn "in_b32")
      , KOutDecl "o_i32_mul_w"  KI32 (kIn "in_i32" .* kIn "in_b32")
      , KOutDecl "o_i32_add_s"  KI32 (kIn "in_i32" .+| kIn "in_b32")
      , KOutDecl "o_i32_sub_s"  KI32 (kIn "in_i32" .-| kIn "in_b32")
      , KOutDecl "o_i32_mul_s"  KI32 (kIn "in_i32" .*| kIn "in_b32")
      , KOutDecl "o_i32_quot"   KI32 (kIn "in_i32" ./? kIn "in_b32")
      , KOutDecl "o_i32_rem"    KI32 (kIn "in_i32" .%? kIn "in_b32")
      , KOutDecl "o_i32_neg_w"  KI32 (kNegWrap (kIn "in_i32"))
      , KOutDecl "o_i32_neg_s"  KI32 (kNegSat (kIn "in_i32"))
      , KOutDecl "o_i32_abs_s"  KI32 (kAbsSat (kIn "in_i32"))
      , KOutDecl "o_i32_bits"   KI32
          (kBitXor (kBitOr (kBitAnd (kIn "in_i32") (kIn "in_b32")) (kShl (kIn "in_i32") (kIn "in_b32")))
                   (kBitXor (kShrLogical (kIn "in_i32") (kIn "in_b32")) (kShrArith (kIn "in_i32") (kIn "in_b32"))))
      , KOutDecl "o_i32_minmax" KI32 (kMin (kIn "in_i32") (kIn "in_b32") .+| kMax (kIn "in_i32") (kIn "in_b32"))
      , KOutDecl "o_i64_add_w"  KI64 (kIn "in_i64" .+ kIn "in_b64")
      , KOutDecl "o_i64_sub_w"  KI64 (kIn "in_i64" .- kIn "in_b64")
      , KOutDecl "o_i64_mul_w"  KI64 (kIn "in_i64" .* kIn "in_b64")
      , KOutDecl "o_i64_add_s"  KI64 (kIn "in_i64" .+| kIn "in_b64")
      , KOutDecl "o_i64_sub_s"  KI64 (kIn "in_i64" .-| kIn "in_b64")
      , KOutDecl "o_i64_mul_s"  KI64 (kIn "in_i64" .*| kIn "in_b64")
      , KOutDecl "o_i64_quot"   KI64 (kIn "in_i64" ./? kIn "in_b64")
      , KOutDecl "o_i64_rem"    KI64 (kIn "in_i64" .%? kIn "in_b64")
      , KOutDecl "o_i64_neg_w"  KI64 (kNegWrap (kIn "in_i64"))
      , KOutDecl "o_i64_neg_s"  KI64 (kNegSat (kIn "in_i64"))
      , KOutDecl "o_i64_abs_s"  KI64 (kAbsSat (kIn "in_i64"))
      , KOutDecl "o_i64_bits"   KI64
          (kBitXor (kBitOr (kBitAnd (kIn "in_i64") (kIn "in_b64")) (kShl (kIn "in_i64") (kIn "in_b64")))
                   (kBitXor (kShrLogical (kIn "in_i64") (kIn "in_b64")) (kShrArith (kIn "in_i64") (kIn "in_b64"))))
      , KOutDecl "o_i64_to_i32" KI32 (kI64ToI32 (kIn "in_i64"))
      , KOutDecl "o_fx_mul"     (KFixed64 10000) (kWire "w_fx_mul")
      , KOutDecl "o_fx_sat"     (KFixed64 10000) (kIn "in_fx1" .-| kIn "in_fx2")
      , KOutDecl "o_f_add"      KF64 (kFAdd (kIn "in_f1") (kIn "in_f2"))
      , KOutDecl "o_f_sub"      KF64 (kFSub (kIn "in_f1") (kIn "in_f2"))
      , KOutDecl "o_f_mul"      KF64 (kFMul (kIn "in_f1") (kIn "in_f2"))
      , KOutDecl "o_f_div"      KF64 (kFDiv (kIn "in_f1") (kIn "in_f2"))
      , KOutDecl "o_f_min"      KF64 (kMin (kIn "in_f1") (kIn "in_f2"))
      , KOutDecl "o_f_max"      KF64 (kMax (kIn "in_f1") (kIn "in_f2"))
      , KOutDecl "o_f_abs_neg"  KF64 (kFAdd (kAbsSat (kIn "in_f1")) (kNegSat (kIn "in_f2")))
      , KOutDecl "o_f_from_i64" KF64 (kI64ToF64 (kIn "in_i64"))
      , KOutDecl "o_cmp"        KBool
          ((kIn "in_f1" .<= kIn "in_f2") .|| (kIn "in_i64" .>= kIn "in_b64") .|| (kIn "in_i32" ./= kReg "reg_a"))
      , KOutDecl "o_tag"        KI32 (kEnumTag (kReg "reg_mode"))
      , KOutDecl "o_prev_ab"    KI32 (kReg "reg_a" .- kReg "reg_b")
      ]
  }

-- | Two-stage composed trading risk kernel (OrderPricer >>> RiskBreaker).
orderPricerKernel :: KernelSpec
orderPricerKernel = (emptyKernel "OrderPricer")
  { ksInputs =
      [ KField "price" (KFixed64 10000)
      , KField "qty"   (KFixed64 10000)
      ]
  , ksRegs =
      [ KRegDecl "last_notional" (KFixed64 10000) (VFixed64 10000 0) (kWire "notional") ]
  , ksWires =
      [ KWireDecl "notional" (KFixed64 10000) (kFixedMul 10000 (kIn "price") (kIn "qty")) ]
  , ksOutputs =
      [ KOutDecl "notional" (KFixed64 10000) (kWire "notional")
      , KOutDecl "delta"    (KFixed64 10000) (kWire "notional" .-| kReg "last_notional")
      ]
  }

riskBreakerKernel :: KernelSpec
riskBreakerKernel = (emptyKernel "RiskBreaker")
  { ksEnums = [("BreakerStatus", ["Normal", "Tripped"])]
  , ksInputs =
      [ KField "notional" (KFixed64 10000)
      , KField "limit"    (KFixed64 10000)
      ]
  , ksRegs =
      [ KRegDecl "exposure" (KFixed64 10000) (VFixed64 10000 0)
          (kIf (kWire "tripped_now") (kReg "exposure") (kWire "next_exp"))
      , KRegDecl "status" (KEnum "BreakerStatus" ["Normal", "Tripped"]) (VEnum "BreakerStatus" 0)
          (kIf (kWire "tripped_now") (litEnum "BreakerStatus" 1) (kReg "status"))
      ]
  , ksWires =
      [ KWireDecl "next_exp" (KFixed64 10000) (kReg "exposure" .+| kIn "notional")
      , KWireDecl "already_tripped" KBool (kReg "status" .== litEnum "BreakerStatus" 1)
      , KWireDecl "tripped_now" KBool (kWire "already_tripped" .|| (kAbsSat (kWire "next_exp") .> kIn "limit"))
      ]
  , ksOutputs =
      [ KOutDecl "allowed" KBool (kNot (kWire "tripped_now"))
      , KOutDecl "status"  (KEnum "BreakerStatus" ["Normal", "Tripped"])
          (kIf (kWire "tripped_now") (litEnum "BreakerStatus" 1) (kReg "status"))
      , KOutDecl "new_exposure" (KFixed64 10000)
          (kIf (kWire "tripped_now") (kReg "exposure") (kWire "next_exp"))
      ]
  }

-- | Comprehensive Kernel IR v2 torture fixture covering all 6 element types
-- (bool, i32, i64, fixed64, f64 with NaN/-0/Inf, enum), fill & list inits,
-- ROM lookups, OOB reads/writes, same-index write conflicts (last wins),
-- disabled writes, in-place and buffered forall loops, empty ranges, and
-- nested folds reading mems/roms with dynamic indices.
arrayEdgeCasesKernel :: KernelSpec
arrayEdgeCasesKernel = (emptyKernel "ArrayEdgeCases")
  { ksEnums = [("Cell", ["Empty", "Black", "White"])]
  , ksInputs =
      [ KField "idx1"  KI32
      , KField "idx2"  KI32
      , KField "val32" KI32
      , KField "val64" KI64
      , KField "valFx" (KFixed64 10000)
      , KField "valF"  KF64
      , KField "valB"  KBool
      , KField "valE"  cellTy
      , KField "en1"   KBool
      , KField "en2"   KBool
      , KField "shift" KBool
      ]
  , ksRegs =
      [ KRegDecl "tick" KI32 (VI32 0) (kReg "tick" .+ litI32 1) ]
  , ksMems =
      [ KMemDecl "m_i32"  KI32 6 (KMemList [VI32 10, VI32 (-20), VI32 30, VI32 40, VI32 (-50), VI32 60]) (VI32 (-999))
      , KMemDecl "m_i64"  KI64 4 (KMemFill (VI64 1000000000000)) (VI64 minBound)
      , KMemDecl "m_fx"   (KFixed64 10000) 4 (KMemFill (VFixed64 10000 0)) (VFixed64 10000 (-10000))
      , KMemDecl "m_f64"  KF64 4 (KMemList [VF64 1.5, VF64 (-0.0), VF64 (0.0 / 0.0), VF64 (1.0 / 0.0)]) (VF64 (-0.0))
      , KMemDecl "m_bool" KBool 4 (KMemFill (VBool True)) (VBool False)
      , KMemDecl "m_enum" cellTy 4 (KMemList [VEnum "Cell" 0, VEnum "Cell" 1, VEnum "Cell" 2, VEnum "Cell" 1]) (VEnum "Cell" 2)
      , KMemDecl "m_dst"  KI32 6 (KMemFill (VI32 0)) (VI32 77)
      ]
  , ksRoms =
      [ KRomDecl "r_i32"  KI32 [VI32 3, VI32 1, VI32 4, VI32 1, VI32 5] (VI32 (-7))
      , KRomDecl "r_f64"  KF64 [VF64 (-0.0), VF64 2.5, VF64 (0.0 / 0.0)] (VF64 (1.0 / 0.0))
      , KRomDecl "r_enum" cellTy [VEnum "Cell" 2, VEnum "Cell" 0, VEnum "Cell" 1] (VEnum "Cell" 0)
      ]
  , ksWires =
      [ KWireDecl "w_sum_i32" KI32
          (kFold "i" 0 6 "s" KI32 (litI32 0) (kLocal "s" .+| kMem "m_i32" (kLocal "i")))
      , KWireDecl "w_nested" KI32
          (kFold "i" (-1) 3 "outer" KI32 (litI32 0)
            (kFold "j" 0 4 "inner" KI32 (kLocal "outer")
              (kLocal "inner" .+| (kMem "m_i32" (kLocal "i" .+ kLocal "j") .*| kRom "r_i32" (kLocal "j")))))
      , KWireDecl "w_empty_fold" KI32
          (kFold "k" 5 5 "a" KI32 (litI32 42) (kLocal "a" .+ kLocal "k"))
      ]
  , ksWrites =
      [ -- 0. WriteLoopInPlace: reads m_i32 & r_i32, writes m_dst (neither written yet)
        kForallWrite "i" 0 6 "m_dst" (kLocal "i")
          (kMem "m_i32" (kLocal "i") .+| kRom "r_i32" (kLocal "i")) (kIn "en1")
      , -- 1 & 2. Scalar writes to m_i32: same-index conflict (later wins when en2)
        kWrite "m_i32" (kIn "idx1") (kIn "val32") (kIn "en1")
      , kWrite "m_i32" (kIn "idx2") (kIn "val32" .+| litI32 100) (kIn "en2")
      , -- 3. WriteLoopBuffered (self-reading shift right by 1; index 0 gets OOB default -999)
        kForallWrite "i" 0 6 "m_i32" (kLocal "i")
          (kMem "m_i32" (kLocal "i" .- litI32 1)) (kIn "shift")
      , -- 4. WriteLoopBuffered (cross-mem hazard: reads m_i32 written above, writes m_dst; OOB at -1 and 6 dropped)
        kForallWrite "i" (-1) 7 "m_dst" (kLocal "i")
          (kMem "m_i32" (kLocal "i") .+ litI32 1) (kIn "en2" .&& kNot (kIn "shift"))
      , -- 5. Empty-range forall (no-op)
        kForallWrite "z" 3 3 "m_i32" (kLocal "z") (litI32 12345) (litBool True)
      , -- 6..10. Writes to i64, fixed64, f64, bool, enum mems
        kWrite "m_i64"  (kIn "idx1") (kIn "val64") (kIn "en1")
      , kWrite "m_fx"   (kIn "idx1") (kFixedMul 10000 (kIn "valFx") (kMem "m_fx" (kIn "idx2") .+| litFixed 10000 10000)) (kIn "en1")
      , kWrite "m_f64"  (kIn "idx1") (kIn "valF")  (kIn "en1")
      , kWrite "m_bool" (kIn "idx1") (kIn "valB")  (kIn "en1")
      , kWrite "m_enum" (kIn "idx1") (kIn "valE")  (kIn "en1")
      ]
  , ksOutputs =
      [ KOutDecl "o_rd_i32_1" KI32 (kMem "m_i32" (kIn "idx1"))
      , KOutDecl "o_rd_i32_2" KI32 (kMem "m_i32" (kIn "idx2"))
      , KOutDecl "o_rd_dst"   KI32 (kMem "m_dst" (kIn "idx1"))
      , KOutDecl "o_rd_i64"   KI64 (kMem "m_i64" (kIn "idx1"))
      , KOutDecl "o_rd_fx"    (KFixed64 10000) (kMem "m_fx" (kIn "idx1"))
      , KOutDecl "o_rd_f64"   KF64 (kMem "m_f64" (kIn "idx1"))
      , KOutDecl "o_rd_bool"  KBool (kMem "m_bool" (kIn "idx1"))
      , KOutDecl "o_rd_enum"  cellTy (kMem "m_enum" (kIn "idx1"))
      , KOutDecl "o_rom_i32"  KI32 (kRom "r_i32" (kIn "idx1"))
      , KOutDecl "o_rom_f64"  KF64 (kRom "r_f64" (kIn "idx1"))
      , KOutDecl "o_rom_enum" cellTy (kRom "r_enum" (kIn "idx1"))
      , KOutDecl "o_sum_i32"  KI32 (kWire "w_sum_i32")
      , KOutDecl "o_nested"   KI32 (kWire "w_nested")
      , KOutDecl "o_empty"    KI32 (kWire "w_empty_fold")
      , KOutDecl "o_cond_fold" KI64
          (kIf (kIn "en1")
            (kFold "i" 0 4 "acc" KI64 (litI64 0) (kLocal "acc" .+| kMem "m_i64" (kLocal "i")))
            (litI64 (-1)))
      ]
  }
  where
    cellTy = KEnum "Cell" ["Empty", "Black", "White"]

-- | Realistic streaming ring-buffer moving average + ROM-weighted FIR filter.
ringBufferAvgKernel :: KernelSpec
ringBufferAvgKernel = (emptyKernel "RingBufferAvg")
  { ksInputs =
      [ KField "sample" fxTy
      , KField "push"   KBool
      ]
  , ksRegs =
      [ KRegDecl "head"  KI32 (VI32 0) (kIf (kIn "push") ((kReg "head" .+ litI32 1) .%? litI32 16) (kReg "head"))
      , KRegDecl "count" KI32 (VI32 0) (kIf (kIn "push") (kMin (kReg "count" .+ litI32 1) (litI32 16)) (kReg "count"))
      ]
  , ksMems =
      [ KMemDecl "samples" fxTy 16 (KMemFill (VFixed64 10000 0)) (VFixed64 10000 0) ]
  , ksRoms =
      [ KRomDecl "inv_count" fxTy
          [ VFixed64 10000 (if k == 0 then 0 else 10000 `div` k) | k <- [0 :: Int64 .. 16] ]
          (VFixed64 10000 0)
      , KRomDecl "weights" fxTy
          [ VFixed64 10000 (fromIntegral ((16 - i) * 735)) | i <- [0 :: Int .. 15] ]
          (VFixed64 10000 0)
      ]
  , ksWires =
      [ KWireDecl "sum" fxTy
          (kFold "i" 0 16 "acc" fxTy (litFixed 10000 0)
            (kLocal "acc" .+| kMem "samples" (kLocal "i")))
      , KWireDecl "weighted" fxTy
          (kFold "i" 0 16 "acc" fxTy (litFixed 10000 0)
            (kLocal "acc" .+| kFixedMul 10000
              (kMem "samples" ((kReg "head" .+ kLocal "i") .%? litI32 16))
              (kRom "weights" (kLocal "i"))))
      ]
  , ksWrites =
      [ kWrite "samples" (kReg "head") (kIn "sample") (kIn "push") ]
  , ksOutputs =
      [ KOutDecl "sum"      fxTy (kWire "sum")
      , KOutDecl "avg"      fxTy (kFixedMul 10000 (kWire "sum") (kRom "inv_count" (kReg "count")))
      , KOutDecl "weighted" fxTy (kWire "weighted")
      , KOutDecl "filled"   KI32 (kReg "count")
      ]
  }
  where
    fxTy = KFixed64 10000

-- | Realistic multi-tick micro-step insertion sort over a 12-element memory
-- with a @busy@ output (illustrating tick-bounded micro-stepping over state arrays).
microStepSortKernel :: KernelSpec
microStepSortKernel = (emptyKernel "MicroStepSort")
  { ksEnums = [("SortPhase", ["Idle", "Sorting"])]
  , ksInputs =
      [ KField "load_en"  KBool
      , KField "load_idx" KI32
      , KField "load_val" KI32
      , KField "start"    KBool
      ]
  , ksRegs =
      [ KRegDecl "phase" phaseTy (VEnum "SortPhase" 0)
          (kIf (kWire "is_sorting")
            (kIf (kWire "done_now") (litEnum "SortPhase" 0) (litEnum "SortPhase" 1))
            (kIf (kIn "start") (litEnum "SortPhase" 1) (litEnum "SortPhase" 0)))
      , KRegDecl "outer" KI32 (VI32 1)
          (kIf (kWire "is_sorting")
            (kIf (kWire "advance_outer") (kWire "next_outer") (kReg "outer"))
            (kIf (kIn "start") (litI32 1) (kReg "outer")))
      , KRegDecl "inner" KI32 (VI32 1)
          (kIf (kWire "is_sorting")
            (kIf (kWire "do_swap") (kReg "inner" .- litI32 1) (kWire "next_outer"))
            (kIf (kIn "start") (litI32 1) (kReg "inner")))
      ]
  , ksMems =
      [ KMemDecl "arr" KI32 12 (KMemFill (VI32 0)) (VI32 0) ]
  , ksWires =
      [ KWireDecl "is_sorting"    KBool (kReg "phase" .== litEnum "SortPhase" 1)
      , KWireDecl "prev_val"      KI32  (kMem "arr" (kReg "inner" .- litI32 1))
      , KWireDecl "curr_val"      KI32  (kMem "arr" (kReg "inner"))
      , KWireDecl "do_swap"       KBool (kWire "is_sorting" .&& (kReg "inner" .> litI32 0) .&& (kWire "prev_val" .> kWire "curr_val"))
      , KWireDecl "advance_outer" KBool (kWire "is_sorting" .&& kNot (kWire "do_swap"))
      , KWireDecl "next_outer"    KI32  (kReg "outer" .+ litI32 1)
      , KWireDecl "done_now"      KBool (kWire "advance_outer" .&& (kWire "next_outer" .>= litI32 12))
      ]
  , ksWrites =
      [ kWrite "arr" (kIn "load_idx") (kIn "load_val") (kIn "load_en" .&& kNot (kWire "is_sorting"))
      , kWrite "arr" (kReg "inner" .- litI32 1) (kWire "curr_val") (kWire "do_swap")
      , kWrite "arr" (kReg "inner")            (kWire "prev_val") (kWire "do_swap")
      ]
  , ksOutputs =
      [ KOutDecl "busy"      KBool (kWire "is_sorting")
      , KOutDecl "is_sorted" KBool
          (kFold "k" 0 11 "ok" KBool (litBool True)
            (kLocal "ok" .&& (kMem "arr" (kLocal "k") .<= kMem "arr" (kLocal "k" .+ litI32 1))))
      , KOutDecl "checksum"  KI32
          (kFold "k" 0 12 "s" KI32 (litI32 0) (kLocal "s" .+ kMem "arr" (kLocal "k")))
      ]
  }
  where
    phaseTy = KEnum "SortPhase" ["Idle", "Sorting"]

-- | Large-state (> 64 KiB) Gomoku 15x15 board + 4096-node MCTS tree fixture
-- verifying raised state-cap validation, compact Wasm loop emission, and
-- memcpy/memset-free freestanding ESP32 compilation.
largeMemKernel :: KernelSpec
largeMemKernel = (emptyKernel "GomokuBoardStep")
  { ksEnums = [("Stone", ["Empty", "Black", "White"])]
  , ksInputs =
      [ KField "pos"       KI32
      , KField "stone"     stoneTy
      , KField "node_idx"  KI32
      , KField "reward"    KI64
      , KField "place"     KBool
      , KField "clear_row" KBool
      ]
  , ksRegs =
      [ KRegDecl "move_count" KI32 (VI32 0)
          (kIf (kIn "place") (kReg "move_count" .+ litI32 1) (kReg "move_count"))
      ]
  , ksMems =
      [ KMemDecl "board"       stoneTy 225  (KMemFill (VEnum "Stone" 0)) (VEnum "Stone" 0)
      , KMemDecl "tree_score"  KI64    4096 (KMemFill (VI64 0))          (VI64 0)
      , KMemDecl "tree_visits" KI32    4096 (KMemFill (VI32 0))          (VI32 0)
      , KMemDecl "tree_parent" KI32    4096 (KMemFill (VI32 (-1)))       (VI32 (-1))
      ]
  , ksWires =
      [ KWireDecl "black_count" KI32
          (kFold "i" 0 225 "cnt" KI32 (litI32 0)
            (kLocal "cnt" .+ kIf (kMem "board" (kLocal "i") .== litEnum "Stone" 1) (litI32 1) (litI32 0)))
      , KWireDecl "cur_visits" KI32 (kMem "tree_visits" (kIn "node_idx"))
      , KWireDecl "cur_score"  KI64 (kMem "tree_score"  (kIn "node_idx"))
      ]
  , ksWrites =
      [ kWrite "board" (kIn "pos") (kIn "stone") (kIn "place")
      , kForallWrite "c" 0 15 "board" (kLocal "c") (litEnum "Stone" 0) (kIn "clear_row")
      , kWrite "tree_visits" (kIn "node_idx") (kWire "cur_visits" .+| litI32 1) (kIn "place")
      , kWrite "tree_score"  (kIn "node_idx") (kWire "cur_score"  .+| kIn "reward") (kIn "place")
      , kWrite "tree_parent" (kIn "node_idx") (kReg "move_count") (kIn "place")
      ]
  , ksOutputs =
      [ KOutDecl "black_count" KI32    (kWire "black_count")
      , KOutDecl "node_visits" KI32    (kWire "cur_visits")
      , KOutDecl "node_score"  KI64    (kWire "cur_score")
      , KOutDecl "cell_at_pos" stoneTy (kMem "board" (kIn "pos"))
      ]
  }
  where
    stoneTy = KEnum "Stone" ["Empty", "Black", "White"]

-- | Two small v2 kernels sharing colliding internal mem/rom names (@buf@, @lut@)
-- to verify collision-free renaming in 'composeKernels'.
v2Stage1Kernel :: KernelSpec
v2Stage1Kernel = (emptyKernel "V2Stage1")
  { ksInputs = [KField "x" KI32, KField "idx" KI32]
  , ksMems   = [KMemDecl "buf" KI32 4 (KMemFill (VI32 1)) (VI32 0)]
  , ksRoms   = [KRomDecl "lut" KI32 [VI32 2, VI32 3, VI32 5, VI32 7] (VI32 1)]
  , ksWrites = [kWrite "buf" (kIn "idx") (kIn "x") (litBool True)]
  , ksOutputs =
      [ KOutDecl "sum" KI32
          (kFold "i" 0 4 "s" KI32 (litI32 0)
            (kLocal "s" .+| (kMem "buf" (kLocal "i") .*| kRom "lut" (kLocal "i"))))
      ]
  }

v2Stage2Kernel :: KernelSpec
v2Stage2Kernel = (emptyKernel "V2Stage2")
  { ksInputs = [KField "v" KI32, KField "pos" KI32]
  , ksMems   = [KMemDecl "buf" KI32 4 (KMemList [VI32 10, VI32 20, VI32 30, VI32 40]) (VI32 (-1))]
  , ksRoms   = [KRomDecl "lut" KI32 [VI32 100, VI32 200] (VI32 0)]
  , ksWrites = [kForallWrite "i" 0 4 "buf" (kLocal "i") (kMem "buf" (kLocal "i") .+| kIn "v") (kIn "pos" .== litI32 0)]
  , ksOutputs =
      [ KOutDecl "out" KI32 (kMem "buf" (kIn "pos") .+| kRom "lut" (kIn "pos" .%? litI32 2)) ]
  }

kernelUnitTests :: Test
kernelUnitTests = TestLabel "AFSM.Kernel" $ TestList
  [ TestCase $ do
      -- Rejects type mismatch
      let badType = (emptyKernel "BadType")
            { ksInputs  = [KField "a" KI32, KField "b" KI64]
            , ksOutputs = [KOutDecl "o" KI32 (kIn "a" .+ kIn "b")]
            }
      case validateKernel badType of
        Right _   -> assertFailure "Expected type mismatch rejection"
        Left errs -> assertBool "mentions mismatch" (any ("mismatch" `isInfixOf`) errs)

  , TestCase $ do
      -- Rejects combinational wire cycle
      let cyclic = (emptyKernel "Cyclic")
            { ksWires =
                [ KWireDecl "w1" KI32 (kWire "w2" .+ litI32 1)
                , KWireDecl "w2" KI32 (kWire "w1" .+ litI32 1)
                ]
            , ksOutputs = [KOutDecl "o" KI32 (kWire "w1")]
            }
      case validateKernel cyclic of
        Right _   -> assertFailure "Expected combinational wire cycle rejection"
        Left errs -> assertBool "mentions cycle" (any ("cycle" `isInfixOf`) errs)

  , TestCase $ do
      -- Rejects invalid fixed-point scale
      let badScale = (emptyKernel "BadScale")
            { ksInputs  = [KField "x" (KFixed64 0)]
            , ksOutputs = [KOutDecl "o" (KFixed64 0) (kIn "x")]
            }
      case validateKernel badScale of
        Right _   -> assertFailure "Expected invalid KFixed64 scale rejection"
        Left errs -> assertBool "mentions scale" (any ("scale" `isInfixOf`) errs)

  , TestCase $ do
      -- Topological wire sort accepts reverse-declared acyclic wires
      let outOfOrder = (emptyKernel "Topo")
            { ksInputs = [KField "x" KI32]
            , ksWires =
                [ KWireDecl "w_outer" KI32 (kWire "w_inner" .* litI32 2)
                , KWireDecl "w_inner" KI32 (kIn "x" .+ litI32 1)
                ]
            , ksOutputs = [KOutDecl "y" KI32 (kWire "w_outer")]
            }
      spec <- expectRight "validateKernel topo" (validateKernel outOfOrder)
      assertEqual "wires sorted topologically" ["w_inner", "w_outer"] (map kwName (ksWires spec))
      (_, outs) <- expectRight "evalKernelStream topo"
                     (evalKernelStream spec [Map.singleton "x" (VI32 5)])
      assertEqual "computed (5+1)*2 = 12" [Map.singleton "y" (VI32 12)] outs

  , TestCase $ do
      -- composeKernels + kernelToSnapCircuit + AFSM.Verify BFS safety proof!
      composed <- expectRight "composeKernels"
                    (composeKernels "TradingRiskGate" orderPricerKernel riskBreakerKernel [("notional", "notional")])
      snapC <- expectRight "kernelToSnapCircuit" (kernelToSnapCircuit composed)
      -- Bounded BFS over small discrete inputs proving: once breaker trips,
      -- allowed is NEVER True again and exposure never exceeds limit (2.0000)!
      let limitVal = VFixed64 10000 20000
          alphabet =
            [ Map.fromList [("price", VFixed64 10000 10000), ("qty", VFixed64 10000 10000), ("limit", limitVal)]
            , Map.fromList [("price", VFixed64 10000 10000), ("qty", VFixed64 10000 15000), ("limit", limitVal)]
            , Map.fromList [("price", VFixed64 10000 10000), ("qty", VFixed64 10000 (-5000)), ("limit", limitVal)]
            ]
          invProp = always "exposure_within_limit" $ \_ _ outMap _ ->
            case Map.lookup "new_exposure" outMap of
              Just (VFixed64 _ raw) -> abs raw <= 20000
              _                     -> False
      case checkNamedSnapCircuit (CheckConfig 16 1000) alphabet invProp snapC of
        Verified states _ -> assertBool "BFS explored multiple states" (states >= 3)
        Violated ce       -> assertFailure ("Unexpected counterexample: " ++ show ce)
        Truncated{}       -> assertFailure "Unexpected state limit"

  , TestLabel "v2 validation errors" $ TestCase $ do
      let expectFail lbl needle k = case validateKernel k of
            Right _   -> assertFailure (lbl ++ ": expected validation failure")
            Left errs -> assertBool (lbl ++ ": errors " ++ show errs ++ " should mention " ++ show needle)
                                    (any (needle `isInfixOf`) errs)
      -- mem size < 1
      expectFail "mem size 0" "size must be >= 1"
        (emptyKernel "BadMemSize") { ksMems = [KMemDecl "m" KI32 0 (KMemFill (VI32 0)) (VI32 0)] }
      -- init list length mismatch
      expectFail "mem list len" "init list has 2"
        (emptyKernel "BadMemList") { ksMems = [KMemDecl "m" KI32 3 (KMemList [VI32 1, VI32 2]) (VI32 0)] }
      -- rom empty
      expectFail "rom empty" "at least one value"
        (emptyKernel "EmptyRom") { ksRoms = [KRomDecl "r" KI32 [] (VI32 0)] }
      -- mem/rom name collision
      expectFail "mem/rom clash" "both as a mem and as a rom"
        (emptyKernel "ClashMR")
          { ksMems = [KMemDecl "x" KI32 2 (KMemFill (VI32 0)) (VI32 0)]
          , ksRoms = [KRomDecl "x" KI32 [VI32 1] (VI32 0)]
          }
      -- reg/mem name collision
      expectFail "reg/mem clash" "both as a register and as a mem"
        (emptyKernel "ClashRM")
          { ksRegs = [KRegDecl "x" KI32 (VI32 0) (kReg "x")]
          , ksMems = [KMemDecl "x" KI32 2 (KMemFill (VI32 0)) (VI32 0)]
          }
      -- write to rom
      expectFail "write to rom" "read-only"
        (emptyKernel "WriteRom")
          { ksRoms   = [KRomDecl "r" KI32 [VI32 1] (VI32 0)]
          , ksWrites = [kWrite "r" (litI32 0) (litI32 2) (litBool True)]
          }
      -- read mem as rom / rom as mem
      expectFail "EMemRead on rom" "is a rom, not a mem"
        (emptyKernel "MemOnRom")
          { ksRoms    = [KRomDecl "r" KI32 [VI32 1] (VI32 0)]
          , ksOutputs = [KOutDecl "o" KI32 (kMem "r" (litI32 0))]
          }
      expectFail "ERomRead on mem" "is a mem, not a rom"
        (emptyKernel "RomOnMem")
          { ksMems    = [KMemDecl "m" KI32 2 (KMemFill (VI32 0)) (VI32 0)]
          , ksOutputs = [KOutDecl "o" KI32 (kRom "m" (litI32 0))]
          }
      -- non-KI32 index
      expectFail "i64 index on mem" "must be KI32"
        (emptyKernel "BadIdx")
          { ksMems    = [KMemDecl "m" KI32 2 (KMemFill (VI32 0)) (VI32 0)]
          , ksOutputs = [KOutDecl "o" KI32 (kMem "m" (litI64 0))]
          }
      -- reversed fold range
      expectFail "reversed fold" "reversed"
        (emptyKernel "RevFold")
          { ksOutputs = [KOutDecl "o" KI32 (kFold "i" 5 2 "a" KI32 (litI32 0) (kLocal "a"))] }
      -- reversed forall range
      expectFail "reversed forall" "reversed"
        (emptyKernel "RevForall")
          { ksMems   = [KMemDecl "m" KI32 2 (KMemFill (VI32 0)) (VI32 0)]
          , ksWrites = [kForallWrite "i" 4 1 "m" (kLocal "i") (litI32 0) (litBool True)]
          }
      -- unbound local / local in fold init
      expectFail "unbound local" "Unbound local"
        (emptyKernel "UnboundLoc")
          { ksOutputs = [KOutDecl "o" KI32 (kLocal "i")] }
      expectFail "local in fold init" "Unbound local"
        (emptyKernel "InitLoc")
          { ksOutputs = [KOutDecl "o" KI32 (kFold "i" 0 3 "a" KI32 (kLocal "i") (kLocal "a"))] }
      -- shadowing in nested fold / acc == var / fold inside forall
      expectFail "acc == var" "distinct names"
        (emptyKernel "AccEqVar")
          { ksOutputs = [KOutDecl "o" KI32 (kFold "i" 0 3 "i" KI32 (litI32 0) (kLocal "i"))] }
      expectFail "nested fold shadows loop var" "shadows"
        (emptyKernel "ShadowVar")
          { ksOutputs = [KOutDecl "o" KI32
              (kFold "i" 0 3 "a" KI32 (litI32 0)
                (kFold "i" 0 2 "b" KI32 (kLocal "a") (kLocal "b")))] }
      expectFail "nested fold shadows acc" "shadows"
        (emptyKernel "ShadowAcc")
          { ksOutputs = [KOutDecl "o" KI32
              (kFold "i" 0 3 "a" KI32 (litI32 0)
                (kFold "j" 0 2 "a" KI32 (kLocal "a") (kLocal "a")))] }
      expectFail "fold inside forall shadows forall var" "shadows"
        (emptyKernel "ShadowForall")
          { ksMems   = [KMemDecl "m" KI32 4 (KMemFill (VI32 0)) (VI32 0)]
          , ksWrites = [kForallWrite "i" 0 4 "m" (kLocal "i")
                          (kFold "i" 0 2 "a" KI32 (litI32 0) (kLocal "a")) (litBool True)]
          }

  , TestLabel "v2 state size cap & raised cap" $ TestCase $ do
      assertBool "largeMemKernel exceeds 64 KiB" (kernelStateBytes largeMemKernel > 65536)
      case validateKernel largeMemKernel of
        Right _   -> assertFailure "Expected default 64 KiB cap to reject largeMemKernel"
        Left errs -> assertBool "mentions cap" (any ("exceeding the cap" `isInfixOf`) errs)
      _ <- expectRight "validateKernelWith 1 MiB"
             (validateKernelWith (KValidateOptions (1024 * 1024)) largeMemKernel)
      -- Rust roDeriveSerde rejects arrays > 32 elements, accepts <= 32
      case emitRustWithValidation (KValidateOptions (1024 * 1024)) (defaultRustOptions { roDeriveSerde = True }) largeMemKernel of
        Right _   -> assertFailure "Expected roDeriveSerde to reject >32-element mem"
        Left errs -> assertBool "mentions 32" (any ("32" `isInfixOf`) errs)
      _ <- expectRight "roDeriveSerde accepts <=32-element mem"
             (emitRust (defaultRustOptions { roDeriveSerde = True }) ringBufferAvgKernel)
      pure ()

  , TestLabel "v2 kernelToSnapCircuit JSON snapshot/restore mid-run" $ TestCase $ do
      snapC <- expectRight "kernelToSnapCircuit v2" (kernelToSnapCircuit arrayEdgeCasesKernel)
      let psm0 = compileNamedSnapCircuit snapC
          inps = buildArrayEdgeCasesInputs
          stepN m [] = (m, [])
          stepN m (x : xs) =
            let (m', y) = runIdentity (stepNamedSnapPSM m x)
                (mF, ys) = stepN m' xs
            in (mF, y : ys)
          (psm10, _)      = stepN psm0 (take 10 inps)
          snapBytes       = checkpointNamedJSON psm10
          (psm20a, outsA) = stepN psm10 (take 10 (drop 10 inps))
      psmRestored <- expectRight "restoreNamedJSON v2" (restoreNamedJSON snapBytes psm0)
      let (psm20b, outsB) = stepN psmRestored (take 10 (drop 10 inps))
      assertEqual "replayed outputs bit-exact"
        (map (Map.map formatKVal) outsA)
        (map (Map.map formatKVal) outsB)
      assertEqual "final JSON checkpoints identical after restore+replay"
        (checkpointNamedJSON psm20a)
        (checkpointNamedJSON psm20b)

  , TestLabel "v2 composeKernels renames mems/roms/writes cleanly" $ TestCase $ do
      composed <- expectRight "composeKernels v2"
                    (composeKernels "ComposedV2" v2Stage1Kernel v2Stage2Kernel [("sum", "v")])
      assertEqual "prefixed mem names" ["s1_buf", "s2_buf"] (map kmName (ksMems composed))
      assertEqual "prefixed rom names" ["s1_lut", "s2_lut"] (map kroName (ksRoms composed))
      assertEqual "write count preserved" 2 (length (ksWrites composed))
  ]

prop_fixedMulSatMatchesInteger :: Int64 -> Int64 -> Positive Int32 -> Property
prop_fixedMulSatMatchesInteger a b (Positive sc32) =
  let sc   = fromIntegral sc32 :: Int64
      got  = fixedMulSatExact sc a b
      exact = quot (toInteger a * toInteger b) (toInteger sc)
      expected
        | exact < fromIntegral (minBound :: Int64) = minBound
        | exact > fromIntegral (maxBound :: Int64) = maxBound
        | otherwise                                = fromIntegral exact
  in got === expected

--------------------------------------------------------------------------------
-- 5. Live 4-Way Differential Verification (Haskell == C99 == Rust == Wasm+JS)
--------------------------------------------------------------------------------

buildTortureInputs :: [Map String KVal]
buildTortureInputs =
  let toxicI32 = [0, 1, -1, 2, -2, 31, 32, 33, -31, minBound, maxBound, minBound + 1, maxBound - 1, 65536, -65536 :: Int32]
      toxicI64 = [0, 1, -1, 63, 64, -1, minBound, maxBound, minBound + 1, maxBound - 1, 4294967296, -4294967296, 2147483648, 3037000500 :: Int64]
      toxicFx  = [0, 1, -1, 10000, -10000, 9999, -9999, minBound, maxBound, 30370005000000, -30370005000000, 922337203685477 :: Int64]
      toxicF64 = [0.0, castWord64ToDouble 0x8000000000000000, 1.0, -1.0, 0.1, 1e308, -1e308, 1e-308, 0.0 / 0.0, 1.0 / 0.0, -1.0 / 0.0 :: Double]
      at xs i  = xs !! (i `mod` length xs)
      -- 40 carefully crafted toxic edge-case ticks
      toxicTicks =
        [ Map.fromList
            [ ("in_b",   VBool (even i))
            , ("in_i32", VI32 (at toxicI32 i))
            , ("in_b32", VI32 (at toxicI32 (i * 3 + 2)))
            , ("in_i64", VI64 (at toxicI64 i))
            , ("in_b64", VI64 (at toxicI64 (i * 5 + 1)))
            , ("in_fx1", VFixed64 10000 (at toxicFx i))
            , ("in_fx2", VFixed64 10000 (at toxicFx (i * 3 + 4)))
            , ("in_f1",  VF64 (at toxicF64 i))
            , ("in_f2",  VF64 (at toxicF64 (i * 2 + 1)))
            , ("in_m",   VEnum "Mode" (fromIntegral (i `mod` 3)))
            ]
        | i <- [0 .. 39]
        ]
      -- Plus 120 deterministic SplitMix64 pseudo-random ticks spanning full ranges
      genRand :: Int -> SimRng -> [Map String KVal]
      genRand 0 _ = []
      genRand k rng0 =
        let (w1, rng1) = nextWord64 rng0
            (w2, rng2) = nextWord64 rng1
            (w3, rng3) = nextWord64 rng2
            (w4, rng4) = nextWord64 rng3
            (w5, rng5) = nextWord64 rng4
            (w6, rng6) = nextWord64 rng5
            f1 = fromIntegral (fromIntegral (w5 `mod` 200001) - (100000 :: Int64)) / 137.0
            f2 = fromIntegral (fromIntegral (w6 `mod` 200001) - (100000 :: Int64)) / 193.0
            m  = Map.fromList
                   [ ("in_b",   VBool (even w1))
                   , ("in_i32", VI32 (fromIntegral w1))
                   , ("in_b32", VI32 (fromIntegral w2))
                   , ("in_i64", VI64 (fromIntegral w3))
                   , ("in_b64", VI64 (fromIntegral w4))
                   , ("in_fx1", VFixed64 10000 (fromIntegral w3))
                   , ("in_fx2", VFixed64 10000 (fromIntegral w4))
                   , ("in_f1",  VF64 f1)
                   , ("in_f2",  VF64 f2)
                   , ("in_m",   VEnum "Mode" (fromIntegral (w1 `mod` 3)))
                   ]
        in m : genRand (k - 1) rng6
  in toxicTicks ++ genRand 120 (mkSimRng 0xDEADBEEF05000001)

-- | Deterministic 50-tick input stream exercising OOB reads/writes, same-index
-- write conflicts (last wins), disabled writes, shift hazards, and toxic values
-- across all 6 element types.
buildArrayEdgeCasesInputs :: [Map String KVal]
buildArrayEdgeCasesInputs =
  let idxs   = [-1, 0, 1, 2, 3, 4, 5, 6, minBound, maxBound, 2, 2, 0, 5, -100, 100 :: Int32]
      v32s   = [0, 1, -1, 42, -99, minBound, maxBound, 1000, -1000 :: Int32]
      v64s   = [0, 1, -1, minBound, maxBound, 9007199254740993, -9007199254740993 :: Int64]
      vfxs   = [0, 10000, -10000, 25000, -5000, minBound, maxBound :: Int64]
      vf64s  = [0.0, castWord64ToDouble 0x8000000000000000, 3.25, -7.5, 0.0 / 0.0, 1.0 / 0.0, -1.0 / 0.0 :: Double]
      at xs k = xs !! (k `mod` length xs)
  in [ Map.fromList
         [ ("idx1",  VI32 (at idxs i))
         , ("idx2",  VI32 (if i `mod` 3 == 0 then at idxs i else at idxs (i * 2 + 1)))
         , ("val32", VI32 (at v32s i))
         , ("val64", VI64 (at v64s i))
         , ("valFx", VFixed64 10000 (at vfxs i))
         , ("valF",  VF64 (at vf64s i))
         , ("valB",  VBool (i `mod` 2 == 0))
         , ("valE",  VEnum "Cell" (fromIntegral (i `mod` 3)))
         , ("en1",   VBool (i `mod` 4 /= 3))
         , ("en2",   VBool (i `mod` 3 /= 1))
         , ("shift", VBool (i `mod` 5 == 4))
         ]
     | i <- [0 .. 49]
     ]

buildRingBufferInputs :: [Map String KVal]
buildRingBufferInputs =
  [ Map.fromList
      [ ("sample", VFixed64 10000 (fromIntegral ((i * 37 - 500) * 100)))
      , ("push",   VBool (i `mod` 5 /= 2))
      ]
  | i <- [0 :: Int .. 49]
  ]

buildMicroStepSortInputs :: [Map String KVal]
buildMicroStepSortInputs =
  let unsorted :: [Int32]
      unsorted = [42, -7, maxBound, 0, 13, minBound, 13, -1, 99, -1000, 5, 0]
      mk en ix val st = Map.fromList
        [ ("load_en",  VBool en)
        , ("load_idx", VI32 ix)
        , ("load_val", VI32 val)
        , ("start",    VBool st)
        ]
      loadTicks = [ mk True (fromIntegral i) v False | (i, v) <- zip [0 :: Int ..] unsorted ]
      startTick = [ mk False 0 0 True ]
      sortTicks = replicate 82 (mk False 0 0 False)
  in loadTicks ++ startTick ++ sortTicks

buildLargeMemInputs :: [Map String KVal]
buildLargeMemInputs =
  [ Map.fromList
      [ ("pos",       VI32 (if i `mod` 9 == 0 then -1 else if i `mod` 9 == 8 then 225 else fromIntegral ((i * 17) `mod` 225)))
      , ("stone",     VEnum "Stone" (fromIntegral (1 + (i `mod` 2))))
      , ("node_idx",  VI32 (if i `mod` 7 == 0 then 4096 else fromIntegral ((i * 131) `mod` 4096)))
      , ("reward",    VI64 (fromIntegral (i * 1000 - 15000)))
      , ("place",     VBool (i `mod` 4 /= 3))
      , ("clear_row", VBool (i `mod` 10 == 9))
      ]
  | i <- [0 :: Int .. 44]
  ]

-- | Format the canonical expected output lines (outputs per tick + final state
-- + final memory images) produced by the Haskell reference interpreter,
-- INCLUDING mid-stream rollback replay at tick 25 (ticks 25..34 executed twice
-- from snapshot at tick 25).
runHaskellReferenceLinesWith :: KValidateOptions -> KernelSpec -> [Map String KVal] -> Either [String] [String]
runHaskellReferenceLinesWith vopts rawSpec inputs = do
  spec <- validateKernelWith vopts rawSpec
  let st0 = kernelInitState spec
  stepAll spec 0 st0 Nothing inputs []
  where
    fmtLine pfx [] = pfx
    fmtLine pfx xs = pfx ++ " " ++ unwords xs
    fmtVals fields mp = [ formatKVal (mp Map.! nm) | nm <- fields ]
    outNames spec = map koName (ksOutputs spec)
    regNames spec = map krName (ksRegs spec)

    stepAll spec _ st _ [] acc =
      let finalLine = fmtLine "FINAL" (fmtVals (regNames spec) (kstRegs st))
          memLines  = [ fmtLine ("MEM " ++ kmName m)
                          [ formatKVal v | v <- V.toList (kstMems st Map.! kmName m) ]
                      | m <- ksMems spec
                      ]
      in Right (reverse acc ++ [finalLine] ++ memLines)
    stepAll spec idx st mSnap (x : xs) acc =
      let snapNow = if idx == (25 :: Int) then Just st else mSnap
      in case evalKernelStep spec st x of
           Left err -> Left [err]
           Right (st', out) ->
             let line = fmtLine ("TICK " ++ show idx) (fmtVals (outNames spec) out)
             in if idx == 34
                  then case snapNow of
                         Nothing -> stepAll spec (idx + 1) st' Nothing xs (line : acc)
                         Just savedSt ->
                           -- Replay ticks 25..34 from savedSt and verify exact match
                           case replayCheck spec savedSt (take 10 (drop 25 inputs)) of
                             Left err -> Left [err]
                             Right stReplay
                               | kStateBitEq stReplay st' -> stepAll spec (idx + 1) st' Nothing xs (line : acc)
                               | otherwise -> Left ["Haskell rollback replay state mismatch"]
                  else stepAll spec (idx + 1) st' snapNow xs (line : acc)

    replayCheck _ st [] = Right st
    replayCheck spec st (x : xs) = do
      (st', _) <- evalKernelStep spec st x
      replayCheck spec st' xs

writeInputsFile :: FilePath -> KernelSpec -> [Map String KVal] -> IO ()
writeInputsFile fp spec inputs = do
  let fNames = map kfName (ksInputs spec)
      rows   = [ unwords [ formatInputVal (mp Map.! nm) | nm <- fNames ] | mp <- inputs ]
  writeFile fp (unlines rows)

-- | Generate a standalone C99 test harness that reads inputs.txt, runs ticks
-- with mid-stream memcpy snapshot/restore verification at tick 25, and prints
-- exact canonical output lines (including every final memory image).
renderC99Harness :: KernelSpec -> C99Output -> String
renderC99Harness spec c99 =
  let name      = ksName spec
      lowerName = map toLowerChar name
      readFields = concatMap renderCRead (ksInputs spec)
      printOuts  = concatMap (renderCPrint "out.") (outPairs spec)
      printRegs  = concatMap (renderCPrint "st.") (regPairs spec)
      printMems  = concatMap renderCMemPrint (ksMems spec)
  in unlines $
       [ "#include <inttypes.h>"
       , "#include <stdbool.h>"
       , "#include <stdint.h>"
       , "#include <stdio.h>"
       , "#include <stdlib.h>"
       , "#include <string.h>"
       , "#include \"" ++ c99HeaderName c99 ++ "\""
       , ""
       , "static inline double hex_to_f64(const char *s) {"
       , "  uint64_t bits = 0;"
       , "  double d = 0.0;"
       , "  sscanf(s, \"%\" SCNx64, &bits);"
       , "  memcpy(&d, &bits, sizeof(d));"
       , "  return d;"
       , "}"
       , ""
       , "static inline void print_f64(double d) {"
       , "  uint64_t bits = 0;"
       , "  if (d != d) { printf(\" NaN\"); return; }"
       , "  memcpy(&bits, &d, sizeof(bits));"
       , "  printf(\" %016\" PRIx64, bits);"
       , "}"
       , ""
       , "static " ++ name ++ "_State st;"
       , "static " ++ name ++ "_State saved_st;"
       , "static " ++ name ++ "_State st_after;"
       , "static " ++ name ++ "_Input inputs[512];"
       , ""
       , "int main(int argc, char **argv) {"
       , "  FILE *fp;"
       , "  int n = 0, i;"
       , "  if (argc < 2) return 2;"
       , "  fp = fopen(argv[1], \"r\");"
       , "  if (!fp) return 3;"
       , "  while (n < 512) {"
       , "    " ++ name ++ "_Input inp;"
       , "    memset(&inp, 0, sizeof(inp));"
       ]
       ++ readFields
       ++ [ "    inputs[n++] = inp;"
          , "  }"
          , "  fclose(fp);"
          , "  " ++ lowerName ++ "_init(&st);"
          , "  memset(&saved_st, 0, sizeof(saved_st));"
          , "  for (i = 0; i < n; ++i) {"
          , "    " ++ name ++ "_Output out;"
          , "    if (i == 25) memcpy(&saved_st, &st, " ++ lowerName ++ "_snapshot_size());"
          , "    " ++ lowerName ++ "_step(&st, &inputs[i], &out);"
          , "    printf(\"TICK %d\", i);"
          ]
       ++ printOuts
       ++ [ "    printf(\"\\n\");"
          , "    if (i == 34 && n >= 35) {"
          , "      int j;"
          , "      memcpy(&st_after, &st, " ++ lowerName ++ "_snapshot_size());"
          , "      memcpy(&st, &saved_st, " ++ lowerName ++ "_snapshot_size());"
          , "      for (j = 25; j <= 34; ++j) {"
          , "        " ++ name ++ "_Output out_r;"
          , "        " ++ lowerName ++ "_step(&st, &inputs[j], &out_r);"
          , "      }"
          , "      if (memcmp(&st, &st_after, " ++ lowerName ++ "_snapshot_size()) != 0) {"
          , "        fprintf(stderr, \"C99 memcpy rollback mismatch!\\n\");"
          , "        return 99;"
          , "      }"
          , "    }"
          , "  }"
          , "  printf(\"FINAL\");"
          ]
       ++ printRegs
       ++ [ "  printf(\"\\n\");" ]
       ++ printMems
       ++ [ "  return 0;"
          , "}"
          ]
  where
    toLowerChar c
      | c >= 'A' && c <= 'Z' = toEnum (fromEnum c + 32)
      | otherwise            = c

    renderCRead (KField nm KBool) =
      [ "    { int tmp = 0; if (fscanf(fp, \"%d\", &tmp) != 1) break; inp." ++ nm ++ " = (tmp != 0); }" ]
    renderCRead (KField nm KI32) =
      [ "    { int32_t tmp = 0; if (fscanf(fp, \"%\" SCNd32, &tmp) != 1) break; inp." ++ nm ++ " = tmp; }" ]
    renderCRead (KField nm (KEnum _ _)) =
      [ "    { int32_t tmp = 0; if (fscanf(fp, \"%\" SCNd32, &tmp) != 1) break; inp." ++ nm ++ " = tmp; }" ]
    renderCRead (KField nm KI64) =
      [ "    { int64_t tmp = 0; if (fscanf(fp, \"%\" SCNd64, &tmp) != 1) break; inp." ++ nm ++ " = tmp; }" ]
    renderCRead (KField nm (KFixed64 _)) =
      [ "    { int64_t tmp = 0; if (fscanf(fp, \"%\" SCNd64, &tmp) != 1) break; inp." ++ nm ++ " = tmp; }" ]
    renderCRead (KField nm KF64) =
      [ "    { char buf[32]; if (fscanf(fp, \"%31s\", buf) != 1) break; inp." ++ nm ++ " = hex_to_f64(buf); }" ]

    renderCPrint :: String -> KOutOrReg -> [String]
    renderCPrint pfx (nm, KBool)        = ["    printf(\" %d\", " ++ pfx ++ nm ++ " ? 1 : 0);"]
    renderCPrint pfx (nm, KI32)         = ["    printf(\" %\" PRId32, " ++ pfx ++ nm ++ ");"]
    renderCPrint pfx (nm, KEnum _ _)    = ["    printf(\" %\" PRId32, (int32_t)" ++ pfx ++ nm ++ ");"]
    renderCPrint pfx (nm, KI64)         = ["    printf(\" %\" PRId64, " ++ pfx ++ nm ++ ");"]
    renderCPrint pfx (nm, KFixed64 _)   = ["    printf(\" %\" PRId64, " ++ pfx ++ nm ++ ");"]
    renderCPrint pfx (nm, KF64)         = ["    print_f64(" ++ pfx ++ nm ++ ");"]

    renderCMemPrint :: KMemDecl -> [String]
    renderCMemPrint m =
      [ "  printf(\"MEM " ++ kmName m ++ "\");"
      , "  for (i = 0; i < " ++ show (kmSize m) ++ "; ++i) {"
      ]
      ++ renderCPrint ("st." ++ kmName m ++ "[i]") ("", kmType m)
      ++ [ "  }"
         , "  printf(\"\\n\");"
         ]

type KOutOrReg = (String, KType)

outPairs :: KernelSpec -> [KOutOrReg]
outPairs spec = [ (koName o, koType o) | o <- ksOutputs spec ]

regPairs :: KernelSpec -> [KOutOrReg]
regPairs spec = [ (krName r, krType r) | r <- ksRegs spec ]

-- | Generate a standalone Rust test harness importing the generated module.
renderRustHarness :: KernelSpec -> String
renderRustHarness spec =
  let name = ksName spec
      parseInFields =
        [ "            " ++ kfName f ++ ": " ++ rustParseField idx (kfType f) ++ ","
        | (idx, f) <- zip [(0 :: Int) ..] (ksInputs spec)
        ]
      fmtOuts = [ "        print!(\" {}\", " ++ rustFmtVal ("out." ++ nm) ty ++ ");" | (nm, ty) <- outPairs spec ]
      fmtRegs = [ "    print!(\" {}\", " ++ rustFmtVal ("st." ++ nm) ty ++ ");" | (nm, ty) <- regPairs spec ]
      fmtMems = concatMap renderRustMemPrint (ksMems spec)
      cmpRegs = [ rustCmpScalar ("a." ++ krName r) ("b." ++ krName r) (krType r) | r <- ksRegs spec ]
      cmpMems = [ rustCmpMem ("a." ++ kmName m) ("b." ++ kmName m) (kmType m) | m <- ksMems spec ]
  in unlines $
       [ "mod kernel;"
       , "use kernel::*;"
       , "use std::env;"
       , "use std::fs;"
       , ""
       , "#[allow(dead_code)]"
       , "fn fmt_f64(d: f64) -> String {"
       , "    if d.is_nan() {"
       , "        \"NaN\".to_string()"
       , "    } else {"
       , "        format!(\"{:016x}\", d.to_bits())"
       , "    }"
       , "}"
       , ""
       , "#[allow(dead_code)]"
       , "fn f64_bit_eq(a: f64, b: f64) -> bool {"
       , "    (a.is_nan() && b.is_nan()) || a.to_bits() == b.to_bits()"
       , "}"
       , ""
       , "fn assert_state_bit_eq(a: &State, b: &State) {"
       , "    let _ = (a, b);"
       ]
       ++ cmpRegs
       ++ cmpMems
       ++ [ "}"
          , ""
          , "fn main() {"
          , "    let path = env::args().nth(1).expect(\"missing input path\");"
          , "    let content = fs::read_to_string(path).expect(\"read inputs\");"
          , "    let mut inputs: Vec<Input> = Vec::new();"
          , "    for line in content.lines() {"
          , "        let parts: Vec<&str> = line.split_whitespace().collect();"
          , "        if parts.is_empty() { continue; }"
          , "        inputs.push(Input {"
          ]
       ++ parseInFields
       ++ [ "        });"
          , "    }"
          , "    let mut k = " ++ name ++ "::new();"
          , "    let mut saved: Option<State> = None;"
          , "    for (i, inp) in inputs.iter().enumerate() {"
          , "        if i == 25 { saved = Some(k.snapshot()); }"
          , "        let out = k.step(inp);"
          , "        print!(\"TICK {}\", i);"
          ]
       ++ fmtOuts
       ++ [ "        println!();"
          , "        if i == 34 && inputs.len() >= 35 {"
          , "            let st_after = k.snapshot();"
          , "            k.restore(saved.expect(\"saved snapshot\"));"
          , "            for j in 25..=34 {"
          , "                let _ = k.step(&inputs[j]);"
          , "            }"
          , "            assert_state_bit_eq(&k.snapshot(), &st_after);"
          , "        }"
          , "    }"
          , "    let st = k.state();"
          , "    let _ = st;"
          , "    print!(\"FINAL\");"
          ]
       ++ fmtRegs
       ++ [ "    println!();" ]
       ++ fmtMems
       ++ [ "}" ]
  where
    rustParseField idx KBool        = "parts[" ++ show idx ++ "] != \"0\""
    rustParseField idx KI32         = "parts[" ++ show idx ++ "].parse::<i32>().unwrap()"
    rustParseField idx KI64         = "parts[" ++ show idx ++ "].parse::<i64>().unwrap()"
    rustParseField idx (KFixed64 _) = "parts[" ++ show idx ++ "].parse::<i64>().unwrap()"
    rustParseField idx KF64         = "f64::from_bits(u64::from_str_radix(parts[" ++ show idx ++ "], 16).unwrap())"
    rustParseField idx (KEnum nm _) = nm ++ "::from_tag(parts[" ++ show idx ++ "].parse::<i32>().unwrap()).unwrap()"

    rustFmtVal expr KBool        = "if " ++ expr ++ " { 1 } else { 0 }"
    rustFmtVal expr KI32         = expr
    rustFmtVal expr KI64         = expr
    rustFmtVal expr (KFixed64 _) = expr
    rustFmtVal expr KF64         = "fmt_f64(" ++ expr ++ ")"
    rustFmtVal expr (KEnum _ _)  = expr ++ ".tag()"

    rustCmpScalar a b KF64 = "    assert!(f64_bit_eq(" ++ a ++ ", " ++ b ++ "), \"Rust f64 rollback mismatch\");"
    rustCmpScalar a b _    = "    assert_eq!(" ++ a ++ ", " ++ b ++ ", \"Rust rollback mismatch\");"

    rustCmpMem a b KF64 = "    for (x, y) in " ++ a ++ ".iter().zip(" ++ b ++ ".iter()) { assert!(f64_bit_eq(*x, *y), \"Rust f64 mem rollback mismatch\"); }"
    rustCmpMem a b _    = "    assert_eq!(" ++ a ++ ", " ++ b ++ ", \"Rust mem rollback mismatch\");"

    renderRustMemPrint m =
      [ "    print!(\"MEM " ++ kmName m ++ "\");"
      , "    for &v in st." ++ kmName m ++ ".iter() { print!(\" {}\", " ++ rustFmtVal "v" (kmType m) ++ "); }"
      , "    println!();"
      ]

-- | Generate a standalone Node.js ES-module harness that executes the emitted
-- WebAssembly binary through the auto-generated JS wrapper, including
-- snapshot/restore and v2 @mems@/@roms@ accessor checks.
renderNodeHarness :: KernelSpec -> String
renderNodeHarness spec =
  let name = ksName spec
      parseInFields =
        [ "    " ++ kfName f ++ ": " ++ jsParseField idx (kfType f) ++ ","
        | (idx, f) <- zip [(0 :: Int) ..] (ksInputs spec)
        ]
      fmtOuts = [ jsFmtVal ("out." ++ nm) ty | (nm, ty) <- outPairs spec ]
      fmtRegs = [ jsFmtVal ("st." ++ nm) ty  | (nm, ty) <- regPairs spec ]
      memChecks = concatMap renderJsMemChecks (ksMems spec)
      romChecks = concatMap renderJsRomChecks (ksRoms spec)
      printMems = concatMap renderJsMemPrint (ksMems spec)
  in unlines $
       [ "import fs from 'node:fs';"
       , "import { create" ++ name ++ " } from './wrapper.mjs';"
       , ""
       , "const buf = new ArrayBuffer(8);"
       , "const dv = new DataView(buf);"
       , "function hexToF64(hex) {"
       , "  dv.setBigUint64(0, BigInt('0x' + hex), false);"
       , "  return dv.getFloat64(0, false);"
       , "}"
       , "function f64ToStr(d) {"
       , "  if (Number.isNaN(d)) return 'NaN';"
       , "  dv.setFloat64(0, d, false);"
       , "  return dv.getBigUint64(0, false).toString(16).padStart(16, '0');"
       , "}"
       , ""
       , "const wasmBytes = fs.readFileSync(process.argv[2]);"
       , "const lines = fs.readFileSync(process.argv[3], 'utf8').trim().split(/\\r?\\n/).filter(Boolean);"
       , "const inputs = lines.map((line) => {"
       , "  const p = line.trim().split(/\\s+/);"
       , "  return {"
       ]
       ++ parseInFields
       ++ [ "  };"
          , "});"
          , ""
          , "const k = await create" ++ name ++ "(wasmBytes);"
          ]
       ++ memChecks
       ++ romChecks
       ++ [ "let saved = null;"
          , "for (let i = 0; i < inputs.length; i++) {"
          , "  if (i === 25) saved = k.snapshot();"
          , "  const out = k.step(inputs[i]);"
          , "  const vals = [" ++ concatWith ", " fmtOuts ++ "];"
          , "  console.log(vals.length ? `TICK ${i} ${vals.join(' ')}` : `TICK ${i}`);"
          , "  if (i === 34 && inputs.length >= 35) {"
          , "    const snapAfter = k.snapshot();"
          , "    k.restore(saved);"
          , "    for (let j = 25; j <= 34; j++) {"
          , "      k.step(inputs[j]);"
          , "    }"
          , "    const snapReplay = k.snapshot();"
          , "    for (let b = 0; b < snapAfter.length; b++) {"
          , "      if (snapAfter[b] !== snapReplay[b]) {"
          , "        throw new Error(`Wasm snapshot/restore mismatch at byte ${b}`);"
          , "      }"
          , "    }"
          , "  }"
          , "}"
          , "const st = k.getState();"
          , "const finalVals = [" ++ concatWith ", " fmtRegs ++ "];"
          , "console.log(finalVals.length ? `FINAL ${finalVals.join(' ')}` : 'FINAL');"
          ]
       ++ printMems
  where
    jsParseField idx KBool        = "(p[" ++ show idx ++ "] !== '0')"
    jsParseField idx KI32         = "Number(p[" ++ show idx ++ "])"
    jsParseField idx (KEnum _ _)  = "Number(p[" ++ show idx ++ "])"
    jsParseField idx KI64         = "BigInt(p[" ++ show idx ++ "])"
    jsParseField idx (KFixed64 _) = "BigInt(p[" ++ show idx ++ "])"
    jsParseField idx KF64         = "hexToF64(p[" ++ show idx ++ "])"

    jsFmtVal expr KBool        = "(" ++ expr ++ " ? '1' : '0')"
    jsFmtVal expr KI32         = "String(" ++ expr ++ ")"
    jsFmtVal expr (KEnum _ _)  = "String(" ++ expr ++ ")"
    jsFmtVal expr KI64         = "String(" ++ expr ++ ")"
    jsFmtVal expr (KFixed64 _) = "String(" ++ expr ++ ")"
    jsFmtVal expr KF64         = "f64ToStr(" ++ expr ++ ")"

    renderJsMemChecks m =
      let nm = kmName m
          n  = show (kmSize m)
          ty = kmType m
          dfltStr = show (formatKVal (kmDefault m))
          probeVal = case ty of
            KBool        -> "false"
            KI32         -> "7"
            KEnum _ _    -> "0"
            KI64         -> "7n"
            KFixed64 _   -> "7n"
            KF64         -> "3.5"
      in [ "{"
         , "  const acc = k.mems." ++ nm ++ ";"
         , "  if (acc.length !== " ++ n ++ ") throw new Error('mem length mismatch for " ++ nm ++ "');"
         , "  if (" ++ jsFmtVal "acc.get(-1)" ty ++ " !== " ++ dfltStr ++ ") throw new Error('mem OOB(-1) default mismatch for " ++ nm ++ "');"
         , "  if (" ++ jsFmtVal ("acc.get(" ++ n ++ ")") ty ++ " !== " ++ dfltStr ++ ") throw new Error('mem OOB(N) default mismatch for " ++ nm ++ "');"
         , "  const snap0 = k.snapshot();"
         , "  acc.set(0, " ++ probeVal ++ ");"
         , "  acc.set(-1, " ++ probeVal ++ ");"
         , "  acc.set(" ++ n ++ ", " ++ probeVal ++ ");"
         , "  if (" ++ jsFmtVal "acc.get(0)" ty ++ " !== " ++ jsFmtVal probeVal ty ++ ") throw new Error('mem set/get mismatch for " ++ nm ++ "');"
         , "  k.restore(snap0);"
         , "}"
         ]

    renderJsRomChecks r =
      let nm = kroName r
          n  = show (length (kroValues r))
          ty = kroType r
          dfltStr = show (formatKVal (kroDefault r))
          v0Str   = show (formatKVal (head (kroValues r)))
      in [ "{"
         , "  const acc = k.roms." ++ nm ++ ";"
         , "  if (acc.length !== " ++ n ++ ") throw new Error('rom length mismatch for " ++ nm ++ "');"
         , "  if (" ++ jsFmtVal "acc.get(0)" ty ++ " !== " ++ v0Str ++ ") throw new Error('rom get(0) mismatch for " ++ nm ++ "');"
         , "  if (" ++ jsFmtVal "acc.get(-1)" ty ++ " !== " ++ dfltStr ++ ") throw new Error('rom OOB(-1) default mismatch for " ++ nm ++ "');"
         , "  if (acc.toArray().length !== " ++ n ++ ") throw new Error('rom toArray length mismatch for " ++ nm ++ "');"
         , "}"
         ]

    renderJsMemPrint m =
      let nm = kmName m
          ty = kmType m
      in [ "{"
         , "  const arr = st." ++ nm ++ ";"
         , "  const formatted = arr.map((v) => " ++ jsFmtVal "v" ty ++ ");"
         , "  console.log(`MEM " ++ nm ++ " ${formatted.join(' ')}`);"
         , "}"
         ]

    concatWith _ []       = ""
    concatWith _ [x]      = x
    concatWith sep (x:xs) = x ++ sep ++ concatWith sep xs

assertLinesEqual :: String -> [String] -> [String] -> IO ()
assertLinesEqual ctxLabel expected actual = do
  when (length expected /= length actual) $
    assertFailure (ctxLabel ++ ": line count mismatch: expected " ++ show (length expected) ++ ", got " ++ show (length actual))
  forM_ (zip [(0 :: Int) ..] (zip expected actual)) $ \(idx, (e, a)) ->
    unless (e == a) $
      assertFailure (ctxLabel ++ " diverged at line " ++ show idx ++ ":\n  expected: " ++ e ++ "\n  actual:   " ++ a)

runCmdChecked :: String -> FilePath -> [String] -> IO String
runCmdChecked desc exe args = do
  (ec, out, err) <- readProcessWithExitCode exe args ""
  case ec of
    ExitSuccess   -> pure out
    ExitFailure c ->
      assertFailure (desc ++ " failed (exit " ++ show c ++ "):\nSTDOUT:\n" ++ out ++ "\nSTDERR:\n" ++ err)
      >> error "unreachable"

verifyFourBackends :: String -> KernelSpec -> [Map String KVal] -> IO ()
verifyFourBackends = verifyFourBackendsWith defaultValidateOptions

verifyFourBackendsWith :: KValidateOptions -> String -> KernelSpec -> [Map String KVal] -> IO ()
verifyFourBackendsWith vopts tag rawSpec inputs = withTempDir ("diff-" ++ tag) $ \dir -> do
  spec     <- expectRight (tag ++ " validateKernel") (validateKernelWith vopts rawSpec)
  refLines <- expectRight (tag ++ " Haskell reference") (runHaskellReferenceLinesWith vopts spec inputs)
  c99      <- expectRight (tag ++ " emitC99") (emitC99WithValidation vopts defaultC99Options spec)
  c99Free  <- expectRight (tag ++ " emitC99 freestanding") (emitC99WithValidation vopts freestandingC99Options spec)
  rustSrc  <- expectRight (tag ++ " emitRust std") (emitRustWithValidation vopts defaultRustOptions spec)
  rustNoSt <- expectRight (tag ++ " emitRust no_std") (emitRustWithValidation vopts (defaultRustOptions { roNoStd = True }) spec)
  wasmOut  <- expectRight (tag ++ " emitWasm") (emitWasmWithValidation vopts spec)

  -- Sanity check generated text artifacts
  assertBool "C99 header has STDC FP_CONTRACT OFF in source" ("#pragma STDC FP_CONTRACT OFF" `isInfixOf` c99Source c99)
  assertBool "Rust no_std has #![no_std]" ("#![no_std]" `isInfixOf` rustNoSt)
  assertBool "Wasm magic header \\0asm" (BL.take 4 (woWasmBytes wasmOut) == BL.pack [0x00, 0x61, 0x73, 0x6D])
  assertBool "WAT starts with module" ("(module" `isInfixOf` woWatText wasmOut)
  assertBool "TS decl exports create function" (("create" ++ ksName spec) `isInfixOf` woTsDecl wasmOut)
  unless (null (ksMems spec)) $
    assertBool "TS decl exposes mems accessors" ("readonly mems:" `isInfixOf` woTsDecl wasmOut)
  unless (null (ksRoms spec)) $
    assertBool "TS decl exposes roms accessors" ("readonly roms:" `isInfixOf` woTsDecl wasmOut)

  let inFile = dir </> "inputs.txt"
  writeInputsFile inFile spec inputs

  reqAll <- (== Just "1") <$> lookupEnv "AFSM_REQUIRE_ALL_BACKENDS"
  mGcc   <- findExecutable "gcc"
  mRustc <- findExecutable "rustc"
  mNode  <- findExecutable "node"

  -- 1. C99 live differential test (gcc -std=c99 -pedantic -Wall -Wextra -Werror -O2)
  case mGcc of
    Nothing -> when reqAll $ assertFailure "gcc not found while AFSM_REQUIRE_ALL_BACKENDS=1"
    Just gcc -> do
      let hPath = dir </> c99HeaderName c99
          cPath = dir </> c99SourceName c99
          mPath = dir </> "harness.c"
          bin   = dir </> "c99_runner"
      writeFile hPath (c99Header c99)
      writeFile cPath (c99Source c99)
      writeFile mPath (renderC99Harness spec c99)
      _ <- runCmdChecked (tag ++ " gcc -std=c99 -pedantic -Wall -Wextra -Werror")
             gcc ["-std=c99", "-pedantic", "-Wall", "-Wextra", "-Werror", "-O2", "-I", dir, cPath, mPath, "-o", bin]
      outC <- runCmdChecked (tag ++ " run C99 binary") bin [inFile]
      assertLinesEqual (tag ++ " [Haskell vs C99]") refLines (lines outC)

      -- 1b. Freestanding C99 profile: libc-free kernel object (checked for
      --     forbidden imports) linked against the same hosted harness.
      let fDir  = dir </> "freestanding"
          fH    = fDir </> c99HeaderName c99Free
          fC    = fDir </> c99SourceName c99Free
          fObj  = fDir </> "kernel.o"
          fMain = fDir </> "harness.c"
          fBin  = fDir </> "c99_free_runner"
      createDirectoryIfMissing True fDir
      writeFile fH (c99Header c99Free)
      writeFile fC (c99Source c99Free)
      writeFile fMain (renderC99Harness spec c99Free)
      assertBool (tag ++ " freestanding C99 must not include <string.h>")
        (not ("<string.h>" `isInfixOf` c99Source c99Free))
      _ <- runCmdChecked (tag ++ " gcc freestanding -c")
             gcc (["-std=c99", "-pedantic", "-Wall", "-Wextra", "-Werror", "-O2"] ++ freestandingCFlags
                  ++ ["-I", fDir, "-c", fC, "-o", fObj])
      checkUndefinedSymbols (tag ++ " host freestanding object") "nm" fObj
      _ <- runCmdChecked (tag ++ " gcc link freestanding kernel + hosted harness")
             gcc ["-std=c99", "-O2", "-I", fDir, fObj, fMain, "-o", fBin]
      outF <- runCmdChecked (tag ++ " run freestanding C99 binary") fBin [inFile]
      assertLinesEqual (tag ++ " [Haskell vs freestanding C99]") refLines (lines outF)

      -- 1c. Optional real ESP32 cross-compilation import checks (RISC-V
      --     ESP32-S31 / Xtensa ESP32-S3), enabled by pointing
      --     AFSM_ESP32_RISCV_GCC / AFSM_ESP32_XTENSA_GCC at the compilers.
      forM_ esp32CrossTargets $ \(envVar, archFlags, tgtLabel) -> do
        mCc <- lookupEnv envVar
        forM_ mCc $ \cc -> forM_ ["-Os", "-O2", "-O0"] $ \optLvl -> do
          let xObj = fDir </> ("kernel-" ++ tgtLabel ++ optLvl ++ ".o")
          _ <- runCmdChecked (tag ++ " " ++ tgtLabel ++ " " ++ optLvl ++ " cross-compile")
                 cc (archFlags ++ ["-std=c99", "-pedantic", "-Wall", "-Wextra", "-Werror", optLvl]
                     ++ freestandingCFlags ++ ["-fPIC", "-I", fDir, "-c", fC, "-o", xObj])
          checkUndefinedSymbols (tag ++ " " ++ tgtLabel ++ " " ++ optLvl) (nmFor cc) xObj

  -- 2. Rust live differential test (rustc -D warnings -C debug-assertions=on) + #![no_std] check
  case mRustc of
    Nothing -> when reqAll $ assertFailure "rustc not found while AFSM_REQUIRE_ALL_BACKENDS=1"
    Just rustc -> do
      let kPath     = dir </> "kernel.rs"
          mPath     = dir </> "main.rs"
          noStdPath = dir </> "kernel_nostd.rs"
          bin       = dir </> "rust_runner"
          rlib      = dir </> "libkernel_nostd.rlib"
      writeFile kPath rustSrc
      writeFile mPath (renderRustHarness spec)
      writeFile noStdPath rustNoSt
      -- Verify #![no_std] library compiles cleanly with zero warnings
      _ <- runCmdChecked (tag ++ " rustc #![no_std] -D warnings")
             rustc ["--crate-type=lib", "--edition=2021", "-D", "warnings", noStdPath, "-o", rlib]
      -- Compile and execute full differential runner with debug-assertions ON (catches any unchecked overflow panic!)
      _ <- runCmdChecked (tag ++ " rustc -D warnings -C debug-assertions=on")
             rustc ["--edition=2021", "-D", "warnings", "-C", "debug-assertions=on", mPath, "-o", bin]
      outRs <- runCmdChecked (tag ++ " run Rust binary") bin [inFile]
      assertLinesEqual (tag ++ " [Haskell vs Rust]") refLines (lines outRs)

  -- 3. WebAssembly 1.0 + JS wrapper live differential test (node)
  case mNode of
    Nothing -> when reqAll $ assertFailure "node not found while AFSM_REQUIRE_ALL_BACKENDS=1"
    Just node -> do
      let wasmPath = dir </> "kernel.wasm"
          wrapPath = dir </> "wrapper.mjs"
          mPath    = dir </> "harness.mjs"
      BL.writeFile wasmPath (woWasmBytes wasmOut)
      writeFile wrapPath (woJsWrapper wasmOut)
      writeFile mPath (renderNodeHarness spec)
      outJs <- runCmdChecked (tag ++ " run Wasm+JS on node") node [mPath, wasmPath, inFile]
      assertLinesEqual (tag ++ " [Haskell vs Wasm+JS]") refLines (lines outJs)

-- | Flags mirroring the ESP32 ELF app build (eink-firmware tools/elf_app).
freestandingCFlags :: [String]
freestandingCFlags = ["-ffreestanding", "-fno-builtin", "-nostdlib"]

-- | Compiler-runtime symbols the ESP32 ELF app loader resolves
-- (eink-firmware main/business/app_store/app_runtime_math.def).
esp32RuntimeAllowlist :: [String]
esp32RuntimeAllowlist =
  [ "__eqdf2", "__gtdf2", "__floatsidf", "__ltdf2", "__adddf3", "__umoddi3"
  , "__udivdi3", "__divdf3", "__muldf3", "__nedf2", "__fixunsdfdi", "__gedf2"
  , "__subdf3"
  ]

esp32CrossTargets :: [(String, [String], String)]
esp32CrossTargets =
  [ ("AFSM_ESP32_RISCV_GCC",  ["-mabi=ilp32f", "-march=rv32imafc_zicsr_zifencei"], "esp32s31-riscv")
  , ("AFSM_ESP32_XTENSA_GCC", ["-mlongcalls", "-mtext-section-literals"],          "esp32s3-xtensa")
  ]

-- | Matching @nm@ next to a cross compiler (@foo-gcc@ -> @foo-nm@); Xtensa
-- chip-specific drivers (@xtensa-esp32s3-elf-gcc@) share @xtensa-esp-elf-nm@.
nmFor :: FilePath -> FilePath
nmFor cc =
  let base = take (length cc - length "gcc") cc
      xtensaChip = "xtensa-esp32s3-elf-"
  in if xtensaChip `isInfixOf` base
       then replaceSuffix xtensaChip "xtensa-esp-elf-" base ++ "nm"
       else base ++ "nm"
  where
    replaceSuffix old new str =
      let n = length str - length old
      in if n >= 0 && drop n str == old then take n str ++ new else str

checkUndefinedSymbols :: String -> FilePath -> FilePath -> IO ()
checkUndefinedSymbols ctxLabel nmExe obj = do
  out <- runCmdChecked (ctxLabel ++ " nm -u") nmExe ["-u", obj]
  let syms = [ last ws | l <- lines out, let ws = words l, not (null ws) ]
      bad  = [ x | x <- syms, x `notElem` esp32RuntimeAllowlist ]
  unless (null bad) $
    assertFailure (ctxLabel ++ ": freestanding object references non-allowlisted symbols: " ++ show bad)

differentialUnitTests :: Test
differentialUnitTests = TestLabel "AFSM.Codegen (5-Way Differential Verification)" $ TestList
  [ TestCase $
      verifyFourBackends "torture" tortureKernel buildTortureInputs

  , TestCase $ do
      composed <- expectRight "composeKernels"
                    (composeKernels "TradingRiskGate" orderPricerKernel riskBreakerKernel [("notional", "notional")])
      let inputs =
            [ Map.fromList
                [ ("price", VFixed64 10000 p)
                , ("qty",   VFixed64 10000 q)
                , ("limit", VFixed64 10000 500000)
                ]
            | (p, q) <-
                [ (100000, 10000)  -- 10.0 * 1.0 = 10.0
                , (125000, 20000)  -- 12.5 * 2.0 = 25.0 (cum 35.0)
                , (50000, -10000)  -- 5.0 * -1.0 = -5.0 (cum 30.0)
                , (200000, 15000)  -- 20.0 * 1.5 = 30.0 (cum 60.0 > 50.0 -> TRIPPED!)
                , (10000, 10000)   -- remains TRIPPED permanently
                , (maxBound, maxBound) -- saturating extreme inputs while tripped
                ]
            ]
      verifyFourBackends "composed-risk" composed inputs

  , TestCase $
      verifyFourBackends "array-edge-cases" arrayEdgeCasesKernel buildArrayEdgeCasesInputs

  , TestCase $
      verifyFourBackends "ring-buffer-avg" ringBufferAvgKernel buildRingBufferInputs

  , TestCase $ do
      let inps = buildMicroStepSortInputs
      (finalSt, outs) <- expectRight "microStepSort eval" (evalKernelStream microStepSortKernel inps)
      let lastOut = last outs
      assertEqual "sort finished (busy == False)" (Just (VBool False)) (Map.lookup "busy" lastOut)
      assertEqual "sort produced sorted array" (Just (VBool True)) (Map.lookup "is_sorted" lastOut)
      assertEqual "final sorted elements"
        [VI32 minBound, VI32 (-1000), VI32 (-7), VI32 (-1), VI32 0, VI32 0, VI32 5, VI32 13, VI32 13, VI32 42, VI32 99, VI32 maxBound]
        (V.toList (kstMems finalSt Map.! "arr"))
      verifyFourBackends "micro-step-sort" microStepSortKernel inps

  , TestCase $ do
      composed <- expectRight "composeKernels v2"
                    (composeKernels "ComposedV2" v2Stage1Kernel v2Stage2Kernel [("sum", "v")])
      let inps =
            [ Map.fromList
                [ ("x",   VI32 (fromIntegral (i * 3 - 20)))
                , ("idx", VI32 (fromIntegral ((i `mod` 6) - 1)))
                , ("pos", VI32 (fromIntegral (i `mod` 5)))
                ]
            | i <- [0 :: Int .. 39]
            ]
      verifyFourBackends "composed-v2" composed inps

  , TestCase $ do
      let bigOpts = KValidateOptions (1024 * 1024)
      wasmOut <- expectRight "emitWasm largeMemKernel" (emitWasmWithValidation bigOpts largeMemKernel)
      assertBool "Wasm binary for >64KiB kernel stays compact (< 4 KiB, loop-based)"
        (BL.length (woWasmBytes wasmOut) < 4096)
      assertBool "Wasm layout uses >= 2 memory pages for >64KiB state"
        (wlMemoryPages (woLayout wasmOut) >= 2)
      verifyFourBackendsWith bigOpts "large-mem-gomoku" largeMemKernel buildLargeMemInputs
  ]

--------------------------------------------------------------------------------
-- Exported Test Suites
--------------------------------------------------------------------------------

v5UnitTests :: Test
v5UnitTests = TestLabel "AFSM v0.5" $ TestList
  [ effectUnitTests
  , dstUnitTests
  , rollbackUnitTests
  , kernelUnitTests
  , differentialUnitTests
  ]

v5QuickCheckProps :: [IO Result]
v5QuickCheckProps =
  [ quickCheckResult prop_rollbackEquivalence
  , quickCheckResult prop_fixedMulSatMatchesInteger
  ]
