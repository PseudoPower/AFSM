{-# LANGUAGE Arrows #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}

module Main (main) where

import Control.Arrow
import Control.Category (Category(..))
import Control.Concurrent (forkIO, newEmptyMVar, putMVar, takeMVar, threadDelay)
import Control.Concurrent.STM (atomically, newTVarIO, readTVar, retry, writeTVar)
import Control.Exception (ErrorCall(..), Exception, catch, throwIO, try)
import Control.Monad (forM_, unless)
import Control.Monad.Fix (MonadFix)
import Data.Aeson (FromJSON, ToJSON, Value)
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KeyMap
import Data.Binary (Binary)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Char (isAsciiLower, isDigit)
import Data.Functor.Identity (Identity(..))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, isPrefixOf, nub, sort)
import qualified Data.Map.Strict as Map
import Data.Profunctor (Choice(..), Profunctor(..), Strong(..))
import GHC.Generics (Generic)
import Prelude hiding (id, (.))
import System.Exit (exitFailure)
import System.Timeout (timeout)

import Test.HUnit
import Test.QuickCheck

import AFSM
import qualified Control.AFSM as LegacySM
import qualified Data.AFSM.SF as LegacySF
import qualified Data.AFSM.SFM as LegacySFM
import ParaArrowSpec (paraArrowQuickCheckProps, paraArrowUnitTests)
import V3Spec (v3QuickCheckProps, v3UnitTests)
import V4Spec (v4QuickCheckProps, v4UnitTests)
import V5Spec (v5QuickCheckProps, v5UnitTests)
import KernelJSONSpec (kernelJSONQuickCheckProps, kernelJSONUnitTests)

--------------------------------------------------------------------------------
-- Test Domain Types (for Mode Switching & Serialization)
--------------------------------------------------------------------------------

data ValveMode
  = ClosedValve
  | OpenValve
  deriving (Eq, Ord, Show, Read, Generic)

instance ToJSON ValveMode
instance FromJSON ValveMode
instance Binary ValveMode

data StageBoom = StageBoom
  deriving (Eq, Show)

instance Exception StageBoom

waitUntilState :: Eq s => StageHandle s -> s -> IO ()
waitUntilState h target = atomically $ do
  cur <- inspectStageStateSTM h
  if cur == target then pure () else retry

assertWithin :: String -> Int -> IO a -> IO a
assertWithin desc micros action = do
  mRes <- timeout micros action
  case mRes of
    Nothing -> assertFailure (desc ++ " timed out (possible deadlock)") >> error "unreachable"
    Just x  -> pure x

expectLeftContaining :: Show a => String -> [String] -> Either String a -> IO ()
expectLeftContaining desc needles res = case res of
  Right x  -> assertFailure (desc ++ ": expected Left, got Right " ++ show x)
  Left err ->
    forM_ needles $ \needle ->
      assertBool
        (desc ++ ": expected " ++ show needle ++ " in error " ++ show err)
        (needle `isInfixOf` err)

--------------------------------------------------------------------------------
-- 1. AFSM.Para HUnit Tests
--------------------------------------------------------------------------------

paraUnitTests :: Test
paraUnitTests = TestLabel "AFSM.Para" $ TestList
  [ TestCase $ do
      let p = arrPSM (+ 1) >>>> foldlPSM (+) (0 :: Int) >>>> arrPSM (* 2)
          (p', outs) = execPurePSM p [1, 2, 3]
      assertEqual "Para sequential pipeline outputs" [4, 10, 18] outs
      assertEqual "Para composite state tuple" ((), (9, ())) (getState p')

  , TestCase $ do
      -- Profunctor / Strong / Choice & Applicative (PSM m () a)
      let statelessApp = (+) <$> arrPSM (* 2) <*> constPSM (5 :: Int)
      assertEqual "Stateless PSM Applicative" [7, 11, 15] (evalPurePSM statelessApp [1, 3, 5])
      let mapped = dimap (+ 1) (* 10) (foldlPSM (+) (0 :: Int))
      assertEqual "Profunctor dimap" [20, 50] (evalPurePSM mapped [1, 2])
      let strongFirst = first' (foldlPSM (+) (0 :: Int))
      assertEqual "Strong first'" [(3, "a"), (7, "b")] (evalPurePSM strongFirst [(3, "a"), (4, "b")])
      let choiceLeft = left' (foldlPSM (+) (0 :: Int))
      assertEqual "Choice left'"
        [Left 5, Right "skip", Left 8]
        (evalPurePSM choiceLeft [Left 5, Right "skip", Left 3])

  , TestCase $ do
      -- Event combinators
      let evInputs = [False, True, True, False, True]
      assertEqual "edgePSM" [Nothing, Just (), Nothing, Nothing, Just ()] (evalPurePSM edgePSM evInputs)
      assertEqual "iEdgePSM True" [Nothing, Nothing, Nothing, Nothing, Just ()] (evalPurePSM (iEdgePSM True) [True, True, False, False, True])
      assertEqual "holdPSM" [0, 4, 4, 9] (evalPurePSM (holdPSM (0 :: Int)) [Nothing, Just 4, Nothing, Just 9])
      assertEqual "dropPSM" [Just 1, Nothing, Just 2, Just 1, Nothing] (evalPurePSM dropPSM [1 :: Int, 1, 2, 1, 1])
      assertEqual "filterPSM" [Nothing, Just 4, Nothing, Just 6] (evalPurePSM (filterPSM even) [1 :: Int, 4, 3, 6])
      assertEqual "accumByEventPSM"
        [Nothing, Just 10, Nothing, Just 15]
        (evalPurePSM (accumByEventPSM (+) (0 :: Int)) [Nothing, Just 10, Nothing, Just 5])
      assertEqual "gateEventPSM"
        [Nothing, Just 1, Nothing, Just 3]
        (evalPurePSM (gateEventPSM (foldlPSM (+) (0 :: Int))) [Nothing, Just 1, Nothing, Just 2])

  , TestCase $ do
      -- Feedback loopPSM in Identity and IO without <<loop>>
      -- Fibonacci generator using delayPSM in a feedback loop
      let fibLoop :: MonadFix m => PSM m (Int, Int) () Int
          fibLoop = loopPSM $
            rmapPSM
              (\(_, (a, b)) -> let !nxt = a + b in (a, (b, nxt)))
              (secondPSM (delayPSM (0, 1)))
          fibStep :: MonadFix m => PSM m Int Int Int
          fibStep = loopPSM $
            rmapPSM
              (\(x, prev) -> let !s = x + prev in (s, s))
              (secondPSM (delayPSM (0 :: Int)))
      assertEqual "Feedback running sum (Identity)"
        [1, 3, 6, 10]
        (evalPurePSM fibStep [1, 2, 3, 4])
      ioOut <- evalPSM (fibStep :: PSM IO Int Int Int) [1, 2, 3, 4]
      assertEqual "Feedback running sum (IO)" [1, 3, 6, 10] ioOut
      assertEqual "Fibonacci feedback loop"
        [0, 1, 1, 2, 3, 5, 8]
        (evalPurePSM fibLoop (replicate 7 ()))

  , TestCase $ do
      -- restatePSM isomorphism
      let p0 = foldlPSM (+) (10 :: Int)
          pIso = restatePSM show (read :: String -> Int) p0
          (pIso', outs) = execPurePSM pIso [5, 7]
      assertEqual "restatePSM outputs" [15, 22] outs
      assertEqual "restatePSM reindexed state" "22" (getState pIso')

  , TestCase $ do
      -- switchPSM (immediate) vs dSwitchPSM (delayed)
      let phase1 :: PSM Identity Int Int (Int, Maybe Int)
          phase1 = purePSM (\cnt x ->
            let !cnt' = cnt + x
                ev = if cnt' >= 10 then Just cnt' else Nothing
            in (cnt', (cnt', ev))) 0
          step2 s x = let !s' = s + x * 10 in Identity (s', s')
          swImm = switchPSM phase1 id step2
          swDel = dSwitchPSM phase1 id step2
          (swImm', outImm) = execPurePSM swImm [4, 6, 2]
          (swDel', outDel) = execPurePSM swDel [4, 6, 2]
      -- On second input (6), cnt' reaches 10 -> Just 10:
      -- switchPSM immediately runs step2 with s1=10 and x=6 -> 10 + 60 = 70, then 70 + 20 = 90
      assertEqual "switchPSM immediate switch" [4, 70, 90] outImm
      assertEqual "switchPSM final state" (InSecond 90) (getState swImm')
      -- dSwitchPSM outputs 10 on switch tick and transitions to InSecond 10 for next tick (10 + 20 = 30)
      assertEqual "dSwitchPSM delayed switch" [4, 10, 30] outDel
      assertEqual "dSwitchPSM final state" (InSecond 30) (getState swDel')

  , TestCase $ do
      -- rSwitchPSM vs drSwitchPSM & pureModePSM
      let stepValve ClosedValve acc _ = Identity (acc, acc)
          stepValve OpenValve   acc x = let !acc' = acc + x in Identity (acc', acc')
          onEvt newMode _ acc = (newMode, acc)
          rSw  = rSwitchPSM stepValve onEvt ClosedValve (0 :: Int)
          drSw = drSwitchPSM stepValve onEvt ClosedValve (0 :: Int)
          stream = [(5, Nothing), (10, Just OpenValve), (3, Just ClosedValve), (7, Nothing)]
      -- rSwitch switches BEFORE stepping current tick:
      -- tick 1: Closed -> 0; tick 2: switch Open then +10 -> 10; tick 3: switch Closed then 0 -> 10; tick 4: Closed -> 10
      assertEqual "rSwitchPSM" [0, 10, 10, 10] (evalPurePSM rSw stream)
      -- drSwitch steps current mode THEN switches for next tick:
      -- tick 1: Closed -> 0; tick 2: Closed (0) then switch Open; tick 3: Open (+3 -> 3) then switch Closed; tick 4: Closed -> 3
      assertEqual "drSwitchPSM" [0, 0, 3, 3] (evalPurePSM drSw stream)

      let modeMachine = pureModePSM
            (\m acc x -> case m of
                ClosedValve -> if x > 0 then (OpenValve, acc + x, acc + x) else (ClosedValve, acc, acc)
                OpenValve   -> if x <= 0 then (ClosedValve, acc, acc) else (OpenValve, acc + x, acc + x))
            ClosedValve
            (0 :: Int)
      assertEqual "pureModePSM" [0, 5, 8, 8] (evalPurePSM modeMachine [0, 5, 3, -1])

  , TestCase $ do
      -- TimedPSM: timePSM, integralPSM, everyPSM, liftUntimedPSM
      let timedPipeline :: TimedPSM Double Identity ((Double, Double), Double) Double (Double, Double, Maybe ())
          timedPipeline =
            rmapPSM
              (\((t, pos), tick) -> (t, pos, tick))
              (fanoutPSM (fanoutPSM timePSM (integralPSM 0.0)) (everyPSM 1.0))
      let samples = [(0.4, 2.0), (0.4, 2.0), (0.3, 5.0), (0.9, 1.0)]
          outs = runIdentity (evalTimedPSM timedPipeline samples)
      case outs of
        [(_, _, e1), (_, _, e2), (_, _, e3), (t4, p4, e4)] -> do
          assertEqual "everyPSM events at t=0.4, 0.8, 1.1, 2.0"
            [Nothing, Nothing, Just (), Just ()]
            [e1, e2, e3, e4]
          assertBool "timePSM total ~ 2.0" (abs (t4 - 2.0) < 1e-9)
          -- integral: 0.4*2 + 0.4*2 + 0.3*5 + 0.9*1 = 0.8 + 0.8 + 1.5 + 0.9 = 4.0
          assertBool "integralPSM total ~ 4.0" (abs (p4 - 4.0) < 1e-9)
        _ -> assertFailure ("Expected 4 TimedPSM outputs, got " ++ show (length outs))

      -- everyPSM handles huge dt, negative dt, IEEE-754 ulp loss, and Int without hanging
      let (evHuge, outHuge) = runIdentity (runTimedPSM (everyPSM (0.5 :: Double)) [(1e9 + 0.25, ()), (-1.0, ()), (0.3, ())])
      assertEqual "everyPSM huge dt emits once, ignores negative dt, preserves phase"
        [Just (), Nothing, Just ()]
        outHuge
      assertBool "everyPSM remaining phase ~ 0.05" (abs (getState evHuge - 0.05) < 1e-6)
      let (evUnder, outUnder) = runIdentity (runTimedPSM (everyPSM (1e-3 :: Double)) [(1e30, ())])
      assertEqual "everyPSM extreme dt terminates and emits" [Just ()] outUnder
      assertBool "everyPSM extreme dt phase in [0, period)" (getState evUnder >= 0 && getState evUnder < 1e-3)
      let (evInf, outInf) = runIdentity (runTimedPSM (everyPSM (0.5 :: Double)) [(1 / 0, ())])
      assertEqual "everyPSM Infinity dt terminates and emits" [Just ()] outInf
      assertEqual "everyPSM Infinity dt resets phase to 0" 0 (getState evInf)
      let (evInt, outInt) = runIdentity (runTimedPSM (everyPSM (10 :: Int)) [(maxBound `div` 2, ()), (3, ())])
      assertEqual "everyPSM Int large dt does not overflow" [Just (), Nothing] outInt
      assertBool "everyPSM Int phase in [0, 10)" (getState evInt >= 0 && getState evInt < 10)
  ]

--------------------------------------------------------------------------------
-- 2. AFSM.Snapshot HUnit Tests
--------------------------------------------------------------------------------

-- Complex proc-notation SnapPSM with feedback loop AND ArrowChoice branching
branchingFeedbackSnap :: SnapPSM Identity (Either Int Int) Int
branchingFeedbackSnap = proc cmd -> do
  rec prev <- snapDelay 0 -< nextTotal
      delta <- (snapFoldl (+) 0 ||| arr negate) -< cmd
      let nextTotal = prev + delta
  returnA -< nextTotal

snapshotUnitTests :: Test
snapshotUnitTests = TestLabel "AFSM.Snapshot" $ TestList
  [ TestCase $ do
      -- Direct PSM JSON & Binary serialization + SwitchState persistence
      let p0 = switchPSM
                 (purePSM (\s x -> (s + x, (s + x, if s + x >= 5 then Just OpenValve else Nothing))) (0 :: Int))
                 (\m -> (m, 100 :: Int))
                 (\(m, acc) x -> Identity ((m, acc + x), acc + x))
          (pMid, out1) = execPurePSM p0 [2, 4]
      assertEqual "Pre-snapshot switch outputs" [2, 104] out1
      let jsonBytes = saveJSON pMid
          binBytes  = saveBinary pMid
      case loadJSON jsonBytes p0 of
        Left err -> assertFailure ("loadJSON failed: " ++ err)
        Right pRestored ->
          assertEqual "JSON restored continuation"
            (evalPurePSM pMid [10, 20])
            (evalPurePSM pRestored [10, 20])
      case loadBinary binBytes p0 of
        Left err -> assertFailure ("loadBinary failed: " ++ err)
        Right pRestoredBin ->
          assertEqual "Binary restored continuation"
            (evalPurePSM pMid [10, 20])
            (evalPurePSM pRestoredBin [10, 20])
      -- Reject malformed JSON and trailing binary garbage
      case loadJSON (BLC.pack "{not-valid-json") p0 of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected loadJSON failure on invalid JSON"
      case loadBinary (binBytes <> BL.singleton 0xFF) p0 of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected loadBinary failure on trailing bytes"

  , TestCase $ do
      -- SomePSM proc notation with feedback loop
      let someMachine :: SomePSM Identity Int (Int, Int)
          someMachine = proc x -> do
            rec prev <- hidePSM (delayPSM 0) -< runningSum
                let runningSum = prev + x
            doubled <- arr (* 2) -< runningSum
            returnA -< (runningSum, doubled)
      assertEqual "SomePSM proc execution"
        [(3, 6), (7, 14), (12, 24)]
        (evalPureSomePSM someMachine [3, 4, 5])

  , TestCase $ do
      -- SnapPSM mid-stream JSON checkpoint & hot-restore into fresh arrow
      let prefix = [Left 3, Right 1, Left 4]
          suffix = [Left 2, Right 5, Left 10]
          (snapMid, _)  = execPureSnapPSM branchingFeedbackSnap prefix
          expectedCont  = evalPureSnapPSM snapMid suffix
          rawJSON       = checkpointJSON snapMid
          rawVal        = checkpointValue snapMid
      case restoreJSON rawJSON branchingFeedbackSnap of
        Left err -> assertFailure ("restoreJSON failed: " ++ err)
        Right restored ->
          assertEqual "SnapPSM restoreJSON continuation matches"
            expectedCont
            (evalPureSnapPSM restored suffix)
      case restoreValue rawVal branchingFeedbackSnap of
        Left err -> assertFailure ("restoreValue failed: " ++ err)
        Right restoredV ->
          assertEqual "SnapPSM restoreValue continuation matches"
            expectedCont
            (evalPureSnapPSM restoredV suffix)
      case restoreJSON (BLC.pack "\"wrong-schema\"") branchingFeedbackSnap of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected schema mismatch failure on restoreJSON"

  , TestCase $ do
      -- TimeTravel unbounded & bounded rewind + counterfactual forkReplay
      let tt0 = mkTimeTravel (foldlPSM (+) (0 :: Int))
          (tt4, outs) = runIdentity (execTT tt0 [10, 20, 30, 40])
      assertEqual "TimeTravel baseline outputs" [10, 30, 60, 100] outs
      assertEqual "TimeTravel step index" 4 (currentStepTT tt4)
      assertEqual "TimeTravel state" 100 (currentStateTT tt4)
      assertEqual "TimeTravel history keys" [0, 1, 2, 3, 4] (historyStepsTT tt4)
      assertEqual "lookupStepStateTT 2" (Just 30) (lookupStepStateTT 2 tt4)

      -- Fork counterfactual branch from step 2
      let mFork = runIdentity (forkReplay 2 [5, 5, 5] tt4)
      case mFork of
        Nothing -> assertFailure "Expected forkReplay at step 2 to succeed"
        Just (ttFork, forkOuts) -> do
          assertEqual "Counterfactual outputs from state=30" [35, 40, 45] forkOuts
          assertEqual "Forked step index" 5 (currentStepTT ttFork)
          -- Original tt4 remains completely untouched
          assertEqual "Original tt4 intact" 100 (currentStateTT tt4)

      -- rewindBy
      case rewindBy 3 tt4 of
        Nothing -> assertFailure "Expected rewindBy 3 to reach step 1"
        Just tt1 -> do
          assertEqual "Rewound step index" 1 (currentStepTT tt1)
          assertEqual "Rewound state" 10 (currentStateTT tt1)
          assertEqual "Pruned history" [0, 1] (historyStepsTT tt1)

      -- Bounded TimeTravel (retains max 3 checkpoints)
      let btt0 = mkBoundedTimeTravel 3 (foldlPSM (+) (0 :: Int))
          (btt5, _) = runIdentity (execTT btt0 [1, 2, 3, 4, 5])
      assertEqual "Bounded history steps" [3, 4, 5] (historyStepsTT btt5)
      case rewindTo 1 btt5 of
        Just _  -> assertFailure "Expected evicted step 1 to return Nothing"
        Nothing -> pure ()
      case rewindTo 3 btt5 of
        Nothing   -> assertFailure "Expected retained step 3 to succeed"
        Just btt3 -> assertEqual "State at retained step 3" 6 (currentStateTT btt3)
  ]

--------------------------------------------------------------------------------
-- 3. AFSM.Circuit HUnit Tests
--------------------------------------------------------------------------------

sampleSnapCircuit :: SnapCircuit Identity (Either Int Int) (Int, Int)
sampleSnapCircuit =
  namedLoop "feedback-bus" $
    proc (inp, feedbackIn) -> do
      prevSum  <- snapComponent "FeedbackDelay" (delayPSM 0) -< feedbackIn
      branched <- (snapComponent "LeftAcc" (foldlPSM (+) 0)
                     +++ snapComponent "RightDelay" (delayPSM 0)) -< inp
      delta    <- (namedArr "fromLeft" id ||| namedArr "fromRight" negate) -< branched
      let curSum = prevSum + delta
      peak     <- snapComponent "PeakTracker" (foldlPSM max 0) -< curSum
      returnA  -< ((curSum, peak), curSum)

circuitUnitTests :: Test
circuitUnitTests = TestLabel "AFSM.Circuit" $ TestList
  [ TestCase $ do
      let stats = circuitStats sampleSnapCircuit
      assertEqual "SnapCircuit primitive count" 4 (csPrimitives stats)
      assertBool "SnapCircuit has >= 2 choice branches" (csBranches stats >= 2)
      assertEqual "SnapCircuit feedback loop count" 1 (csFeedbackLoops stats)
      assertEqual "Component names in structural order"
        ["FeedbackDelay", "LeftAcc", "RightDelay", "PeakTracker"]
        (componentNames sampleSnapCircuit)

  , TestCase $ do
      -- Acyclic vs Cyclic compilation
      let acyclic :: Circuit Identity (Either Int Int) Int
          acyclic =
            (component "Add10" (arrPSM (+ 10)) +++ component "Mul2" (arrPSM (* 2)))
              >>> (namedArr "idL" id ||| namedArr "idR" id)
      case compileAcyclicCircuitF acyclic of
        Nothing -> assertFailure "Expected acyclic circuit compilation to succeed"
        Just sp ->
          assertEqual "Compiled acyclic outputs"
            [13, 10]
            (evalPureSomePSM sp [Left 3, Right 5])
      case compileAcyclicCircuitF sampleSnapCircuit of
        Just _  -> assertFailure "Expected cyclic circuit to return Nothing from compileAcyclicCircuitF"
        Nothing -> pure ()

  , TestCase $ do
      -- Compile SnapCircuit -> SnapPSM, run, checkpoint JSON mid-stream, and hot-restore!
      let compiled = compileSnapCircuit sampleSnapCircuit
          inputs1  = [Left 3, Left 2, Right 4]
          inputs2  = [Right 1, Left 5]
          (midSnap, out1) = execPureSnapPSM compiled inputs1
          -- Tick 1: Left 3 -> LeftAcc=3, delta=3, curSum=3, peak=3
          -- Tick 2: Left 2 -> LeftAcc=5, delta=5, curSum=8, peak=8
          -- Tick 3: Right 4 -> RightDelay outputs 0 (stores 4), delta=0, curSum=8, peak=8
      assertEqual "Compiled SnapCircuit ticks 1..3" [(3, 3), (8, 8), (8, 8)] out1
      let bytes = checkpointJSON midSnap
          expectedOut2 = evalPureSnapPSM midSnap inputs2
      case restoreJSON bytes (compileSnapCircuit sampleSnapCircuit) of
        Left err -> assertFailure ("Compiled SnapCircuit restoreJSON failed: " ++ err)
        Right restored ->
          assertEqual "Compiled SnapCircuit hot-restored ticks 4..5"
            expectedOut2
            (evalPureSnapPSM restored inputs2)

  , TestCase $ do
      -- Verify Mermaid, Graphviz DOT, and ASCII diagram outputs
      let cWithQuotes :: Circuit Identity Int Int
          cWithQuotes = component "Sensor \"A\" (Hz)" (delayPSM 0) >>> sampleLoop
          sampleLoop = namedLoop "pll" (first (component "Gain" (arrPSM (* 2))))
          mermaid = renderMermaid cWithQuotes
          dot     = renderDot cWithQuotes
          ascii   = renderASCII sampleLoop
      assertBool "Mermaid header" ("flowchart LR" `isPrefixOf` mermaid)
      assertBool "Mermaid escaped quotes" ("Sensor 'A' (Hz)" `isInfixOf` mermaid)
      assertBool "Mermaid dashed feedback edge" ("-.->|\"feedback\"|" `isInfixOf` mermaid)
      assertBool "DOT header" ("digraph AFSM {" `isPrefixOf` dot)
      assertBool "DOT rankdir=LR" ("rankdir=LR;" `isInfixOf` dot)
      assertBool "DOT feedback constraint=false" ("constraint=false" `isInfixOf` dot)
      assertBool "ASCII contains [in] and [out]"
        ("[in]" `isInfixOf` ascii && "[out]" `isInfixOf` ascii)
      assertBool "ASCII contains loop banner"
        ("feedback (pll)" `isInfixOf` ascii)

  , TestCase $ do
      -- Deterministic schema hash format & pure refactor invariance
      let coreA = snapComponent "AccA" (foldlPSM (+) (0 :: Int))
          coreB = snapComponent "DelayB" (delayPSM (0 :: Int))
          coreC = snapComponent "AccC" (foldlPSM (+) (1 :: Int))
          cBase    = coreA >>> coreB >>> coreC :: SnapCircuit Identity Int Int
          cRight   = coreA >>> (coreB >>> coreC) :: SnapCircuit Identity Int Int
          cArr     = (coreA >>> namedArr "plus1" (+ 1)) >>> coreB >>> (fmap (* 2) coreC)
          cId      = id >>> coreA >>> id >>> coreB >>> coreC >>> id
          hBase    = circuitSchemaHash cBase
          isHex16 s = length s == 16 && all (\ch -> isDigit ch || (isAsciiLower ch && ch <= 'f')) s
      assertBool "Schema hash is 16 lowercase hex chars" (isHex16 hBase)
      assertEqual "Schema hash is deterministic" hBase (circuitSchemaHash cBase)
      assertEqual "Associative CSeq has same schema hash" hBase (circuitSchemaHash cRight)
      assertEqual "Pure arr/fmap refactor keeps schema hash" hBase (circuitSchemaHash cArr)
      assertEqual "Identity wrappers keep schema hash" hBase (circuitSchemaHash cId)
      assertEqual "first id collapses to CId hash"
        (circuitSchemaHash (id :: SnapCircuit Identity (Int, Int) (Int, Int)))
        (circuitSchemaHash (first id :: SnapCircuit Identity (Int, Int) (Int, Int)))
      assertEqual "second arr collapses to CId hash"
        (circuitSchemaHash (id :: SnapCircuit Identity (Int, Int) (Int, Int)))
        (circuitSchemaHash (second (namedArr "inc" (+ 1)) :: SnapCircuit Identity (Int, Int) (Int, Int)))
      -- Pure-only circuit omits null entries
      let pureOnly = namedArr "inc" (+ 1) >>> id :: SnapCircuit Identity Int Int
          pureSnap = snapshotSnapCircuit pureOnly
      assertEqual "Pure-only snapshot has empty components map" Map.empty (csEntries pureSnap)
      case restoreSnapCircuitFrom (pureSnap { csEntries = Map.singleton "ghost" (Aeson.toJSON (1 :: Int)) }) pureOnly of
        res -> expectLeftContaining "Pure-only rejects extra key" ["ghost"] (fmap (const ()) res)

  , TestCase $ do
      -- Schema hash sensitivity to topology, slot, branch, and loop name changes
      let a = snapComponent "A" (foldlPSM (+) (0 :: Int)) :: SnapCircuit Identity Int Int
          b = snapComponent "B" (delayPSM (0 :: Int)) :: SnapCircuit Identity Int Int
          diffPairs =
            [ ("CSeq reorder", circuitSchemaHash (a >>> b), circuitSchemaHash (b >>> a))
            , ("CPar slot", circuitSchemaHash (a *** id :: SnapCircuit Identity (Int, Int) (Int, Int)), circuitSchemaHash (id *** a :: SnapCircuit Identity (Int, Int) (Int, Int)))
            , ("CFanout slot", circuitSchemaHash (a &&& namedArr "k" id), circuitSchemaHash (namedArr "k" id &&& a))
            , ("CFirst vs CSecond", circuitSchemaHash (first a :: SnapCircuit Identity (Int, Int) (Int, Int)), circuitSchemaHash (second a :: SnapCircuit Identity (Int, Int) (Int, Int)))
            , ("CLeft vs CRight", circuitSchemaHash (left a :: SnapCircuit Identity (Either Int Int) (Either Int Int)), circuitSchemaHash (right a :: SnapCircuit Identity (Either Int Int) (Either Int Int)))
            , ("CChoice reorder", circuitSchemaHash (a +++ b), circuitSchemaHash (b +++ a))
            , ("CFanin reorder", circuitSchemaHash (a ||| b), circuitSchemaHash (b ||| a))
            , ("CLoop rename", circuitSchemaHash (namedLoop "l1" (first a)), circuitSchemaHash (namedLoop "l2" (first a)))
            ]
      forM_ diffPairs $ \(desc, h1, h2) ->
        assertBool (desc ++ " must change schema hash") (h1 /= h2)

  , TestCase $ do
      -- Collision-free component key disambiguation
      let d1 = snapComponent "acc" (foldlPSM (+) (0 :: Int)) :: SnapCircuit Identity Int Int
          d2 = snapComponent "acc" (foldlPSM (+) (0 :: Int)) :: SnapCircuit Identity Int Int
          d3 = snapComponent "acc" (foldlPSM (+) (0 :: Int)) :: SnapCircuit Identity Int Int
          lit = snapComponent "acc#1" (foldlPSM (+) (0 :: Int)) :: SnapCircuit Identity Int Int
          lit2 = snapComponent "acc#1" (foldlPSM (+) (0 :: Int)) :: SnapCircuit Identity Int Int
      assertEqual "Unique names stay unchanged"
        ["FeedbackDelay", "LeftAcc", "RightDelay", "PeakTracker"]
        (componentKeys sampleSnapCircuit)
      assertEqual "Triple duplicate names"
        ["acc#1", "acc#2", "acc#3"]
        (componentKeys (d1 >>> d2 >>> d3))
      assertEqual "Skip literal colliding key"
        ["acc#2", "acc#3", "acc#1"]
        (componentKeys (d1 >>> d2 >>> lit))
      assertEqual "Skip colliding duplicates too"
        ["acc#2", "acc#3", "acc#1#1", "acc#1#2"]
        (componentKeys (d1 >>> d2 >>> lit >>> lit2))

  , TestCase $ do
      -- NamedSnapPSM JSON object shape, duplicate-name round-trip & cross-restore with static SnapCircuit
      let baseC = snapComponent "Acc" (foldlPSM (+) (0 :: Int))
          dupCircuit :: SnapCircuit Identity Int Int
          dupCircuit = baseC >>> snapComponent "Acc" (delayPSM (5 :: Int))
          ns0 = compileNamedSnapCircuit dupCircuit
          (nsMid, out1) = execPureNamedSnapPSM ns0 [3, 4]
          bytes = checkpointNamedJSON nsMid
      assertEqual "Duplicate compiled keys" ["Acc#1", "Acc#2"] (namedComponentKeys nsMid)
      assertEqual "Named schema hash matches circuit" (circuitSchemaHash dupCircuit) (namedSchemaHash nsMid)
      case Aeson.decode bytes :: Maybe Value of
        Just (Aeson.Object obj) ->
          assertEqual "Exact JSON snapshot top-level fields"
            ["components", "schemaHash", "version"]
            (sort (map Key.toString (KeyMap.keys obj)))
        other -> assertFailure ("Expected JSON object, got " ++ show other)
      let expectedCont = evalPureNamedSnapPSM nsMid [10, 20]
      assertEqual "Duplicate circuit outputs" [5, 3] out1
      case restoreNamedJSON bytes (compileNamedSnapCircuit dupCircuit) of
        Left err -> assertFailure ("restoreNamedJSON failed: " ++ err)
        Right restored ->
          assertEqual "NamedSnapPSM duplicate round-trip continuation"
            expectedCont
            (evalPureNamedSnapPSM restored [10, 20])
      -- Cross-interop: NamedSnapPSM checkpoint -> static SnapCircuit -> NamedSnapPSM
      case restoreSnapCircuitJSON bytes dupCircuit of
        Left err -> assertFailure ("restoreSnapCircuitJSON failed: " ++ err)
        Right restoredAst -> do
          let recompiled = compileNamedSnapCircuit restoredAst
          assertEqual "Cross-restored AST -> NamedSnapPSM continuation"
            expectedCont
            (evalPureNamedSnapPSM recompiled [10, 20])
          assertEqual "Cross-restored snapshot matches"
            (checkpointNamedSnapshot nsMid)
            (snapshotSnapCircuit restoredAst)
      -- Cross-refactor restore: m >>> id -> fmap id m (same schemaHash & keys!)
      let m1 = compileNamedSnapCircuit (snapComponent "Sum" (foldlPSM (+) (0 :: Int)) >>> id :: SnapCircuit Identity Int Int)
          m2 = compileNamedSnapCircuit (fmap (+ 100) (snapComponent "Sum" (foldlPSM (+) (0 :: Int))) :: SnapCircuit Identity Int Int)
          (m1Mid, _) = execPureNamedSnapPSM m1 [2, 3]
      case restoreNamedJSON (checkpointNamedJSON m1Mid) m2 of
        Left err -> assertFailure ("Expected pure-refactor cross-restore to succeed: " ++ err)
        Right m2Restored ->
          assertEqual "Pure-refactor cross-restore continues from state=5"
            [109]
            (evalPureNamedSnapPSM m2Restored [4])

  , TestCase $ do
      -- Strict validation errors on both restoreNamedSnapshot and restoreSnapCircuitFrom
      let ns = compileNamedSnapCircuit sampleSnapCircuit
          goodSnap = checkpointNamedSnapshot ns
          badVerSnap = goodSnap { csVersion = 2 }
          badHashSnap = goodSnap { csSchemaHash = "0000000000000000" }
          badKeysSnap = goodSnap
            { csEntries = Map.insert "ExtraNode" (Aeson.toJSON (9 :: Int)) (Map.delete "LeftAcc" (csEntries goodSnap)) }
          badValSnap = goodSnap
            { csEntries = Map.insert "LeftAcc" (Aeson.toJSON "not-an-int") (csEntries goodSnap) }
          checkBoth desc snap needles = do
            expectLeftContaining ("Named " ++ desc) needles (fmap (const ()) (restoreNamedSnapshot snap ns))
            expectLeftContaining ("Static " ++ desc) needles (fmap (const ()) (restoreSnapCircuitFrom snap sampleSnapCircuit))
      checkBoth "version mismatch" badVerSnap ["1", "2"]
      checkBoth "schema hash mismatch" badHashSnap [namedSchemaHash ns, "0000000000000000"]
      checkBoth "key mismatch" badKeysSnap ["LeftAcc", "ExtraNode"]
      checkBoth "component decode error" badValSnap ["Component 'LeftAcc':"]
  ]

--------------------------------------------------------------------------------
-- 4. AFSM.Concurrent HUnit Tests
--------------------------------------------------------------------------------

concurrentUnitTests :: Test
concurrentUnitTests = TestLabel "AFSM.Concurrent" $ TestList
  [ TestCase $ do
      -- BoundedChan backpressure & graceful close draining
      ch <- newBoundedChan 2
      assertEqual "Capacity is 2" 2 (boundedChanCapacity ch)
      ok1 <- atomically (tryWriteBoundedChan ch (10 :: Int))
      ok2 <- atomically (tryWriteBoundedChan ch 20)
      ok3 <- atomically (tryWriteBoundedChan ch 30)
      assertEqual "First two writes succeed, third sees full queue" (True, True, False) (ok1, ok2, ok3)

      -- Concurrent 3rd write blocks until one item is read
      writerDone <- newEmptyMVar
      _ <- forkIO $ do
        writeBoundedChanIO ch 30
        putMVar writerDone ()
      threadDelay 5000
      firstRead <- readBoundedChanIO ch
      assertEqual "Read item 10 unblocks writer" (Just 10) firstRead
      () <- takeMVar writerDone

      -- Close channel while 20 and 30 are still buffered: both drain before Nothing!
      closeBoundedChanIO ch
      rest <- drainBoundedChan ch
      assertEqual "Graceful close drains remaining FIFO buffer" [20, 30] rest

      -- Writing after close throws BoundedChanClosed
      resClosed <- try (writeBoundedChanIO ch 40) :: IO (Either BoundedChanClosed ())
      assertEqual "Write to closed channel throws BoundedChanClosed"
        (Left BoundedChanClosed)
        resClosed

  , TestCase $ do
      -- LatestVar versioned updates + spawnPeriodicSampler + live inspectStageState
      lv <- newLatestVar (10 :: Int)
      (v0, x0) <- atomically (readLatestVersioned lv)
      assertEqual "Initial LatestVar version & value" (0, 10) (v0, x0)
      -- Writing same value (10) still increments version and wakes waitNextLatestVar!
      _ <- forkIO $ do
        threadDelay 3000
        writeLatestVarIO lv 10
      (v1, x1) <- atomically (waitNextLatestVar lv v0)
      assertEqual "Duplicate value write still increments version" (1, 10) (v1, x1)

      -- High-rate producer + periodic sampler
      samplesRef <- newIORef ([] :: [Int])
      let accumIO = hoistPSM (pure . runIdentity) (foldlPSM (+) (0 :: Int))
      samplerH <- spawnPeriodicSampler 2000 accumIO lv $ \y ->
        modifyIORef' samplesRef (y :)
      forM_ [1 .. 50 :: Int] (writeLatestVarIO lv)
      threadDelay 12000
      liveSt <- inspectStageState samplerH
      assertBool "Live sampler state advanced (> 0)" (liveSt > 0)
      stopRes <- stopStage samplerH
      case stopRes of
        Left ex  -> assertFailure ("Sampler failed with exception: " ++ show ex)
        Right sf -> assertBool "Final sampler state >= live state" (sf >= liveSt)
      collected <- readIORef samplesRef
      assertBool "Periodic sampler recorded samples" (not (null collected))

  , TestCase $ do
      -- AccumChan lossless burst folding + spawnAccumStage
      ac <- newAccumChan (+) (0 :: Int)
      forM_ [1 .. 100 :: Int] (foldIntoAccumIO ac)
      firstBurst <- atomically (drainAccum ac)
      assertEqual "Lossless burst fold 1..100" (Just 5050) firstBurst

      burstOutputs <- newIORef ([] :: [Int])
      let runningTotalIO = hoistPSM (pure . runIdentity) (foldlPSM (+) (0 :: Int))
      stageH <- spawnAccumStage runningTotalIO ac $ \tot ->
        modifyIORef' burstOutputs (tot :)
      forM_ [1 .. 10 :: Int] (foldIntoAccumIO ac)
      threadDelay 5000
      forM_ [11 .. 20 :: Int] (foldIntoAccumIO ac)
      closeAccumChanIO ac
      finalRes <- waitStage stageH
      case finalRes of
        Left ex     -> assertFailure ("AccumStage failed: " ++ show ex)
        Right final -> assertEqual "AccumStage total sum of 1..20 is 210" 210 final

  , TestCase $ do
      -- Multi-stage backpressured pipeline (connectBoundedStages) + withBoundedStage exception safety
      inCh  <- newBoundedChan 3
      outCh <- newBoundedChan 3
      let stg1 = hoistPSM (pure . runIdentity) (foldlPSM (+) (0 :: Int))
          stg2 = hoistPSM (pure . runIdentity) (purePSM (\cnt s -> (cnt + 1, (cnt + 1, s))) (0 :: Int))
      (h1, h2) <- connectBoundedStages 2 stg1 stg2 inCh outCh
      _ <- forkIO $ do
        forM_ [1 .. 40 :: Int] (writeBoundedChanIO inCh)
        closeBoundedChanIO inCh
      results <- drainBoundedChan outCh
      assertEqual "Multi-stage pipeline processes all 40 items" 40 (length results)
      assertEqual "Final item is (40, 820)" (40, 820) (last results)
      r1 <- waitStage h1
      r2 <- waitStage h2
      assertEqual "Stage 1 final state" (Right 820) (either (Left . show) Right r1)
      assertEqual "Stage 2 final state" (Right 40)  (either (Left . show) Right r2)

      -- Exception safety of withBoundedStage
      inCh2 <- newBoundedChan 2
      caught <- (withBoundedStage stg1 inCh2 (const (pure ())) $ \_ ->
                   error "boom" >> pure False)
                `catch` (\(ErrorCall _) -> pure True)
      assertBool "withBoundedStage propagates exception after cleaning up worker" caught

  , TestCase $ do
      -- writeBoundedChanUntil unit checks
      ch <- newBoundedChan 1
      okWrite <- atomically (writeBoundedChanUntil (pure False) ch (1 :: Int))
      assertEqual "Enqueues when open and not full" True okWrite
      abortVar <- newTVarIO True
      okAbort <- atomically (writeBoundedChanUntil (readTVar abortVar) ch 2)
      assertEqual "Returns False immediately when abort is True on full queue" False okAbort
      atomically (writeTVar abortVar False)
      wDone <- newEmptyMVar
      _ <- forkIO $ do
        res <- atomically (writeBoundedChanUntil (readTVar abortVar) ch 2)
        putMVar wDone res
      threadDelay 5000
      atomically (writeTVar abortVar True)
      wRes <- assertWithin "writeBoundedChanUntil wake on abort" 1000000 (takeMVar wDone)
      assertEqual "Blocked writer woke with False on abort" False wRes

      wDone2 <- newEmptyMVar
      atomically (writeTVar abortVar False)
      _ <- forkIO $ do
        res <- atomically (writeBoundedChanUntil (readTVar abortVar) ch 3)
        putMVar wDone2 res
      threadDelay 5000
      closeBoundedChanIO ch
      wRes2 <- assertWithin "writeBoundedChanUntil wake on close" 1000000 (takeMVar wDone2)
      assertEqual "Blocked writer woke with False on close" False wRes2
      okClosed <- atomically (writeBoundedChanUntil (pure False) ch 4)
      assertEqual "Returns False immediately on closed channel" False okClosed

  , TestCase $ do
      -- Stage 2 stop unblocks Stage 1 when midChan is full
      inCh  <- newBoundedChan 4
      outCh <- newBoundedChan 4
      entered1 <- newEmptyMVar
      gate1    <- newEmptyMVar
      let stg1 = mkPSM (\s x -> let !s' = s + 1 in pure (s', x)) (0 :: Int)
          stg2 = mkPSM (\s x -> do
            if s == 0
              then putMVar entered1 () >> takeMVar gate1
              else pure ()
            let !s' = s + 1
            pure (s', x)) (0 :: Int)
      (h1, h2) <- connectBoundedStages 1 stg1 stg2 inCh outCh
      writeBoundedChanIO inCh (1 :: Int)
      assertWithin "Stage 2 entered step1" 1000000 (takeMVar entered1)
      -- 2nd item fills midChan (cap=1); 3rd item parks Stage 1 in writeBoundedChanUntil
      writeBoundedChanIO inCh 2
      writeBoundedChanIO inCh 3
      assertWithin "Stage 1 processed 3rd item and parked on midChan" 1000000 (waitUntilState h1 3)
      requestStopStage h2
      putMVar gate1 ()
      r2 <- assertWithin "Stage 2 stopStage" 1000000 (waitStage h2)
      r1 <- assertWithin "Stage 1 reverse shutdown on full midChan" 1000000 (waitStage h1)
      assertEqual "Stage 2 exited Right 1" (Right 1) (either (Left . show) Right r2)
      assertEqual "Stage 1 exited Right 3" (Right 3) (either (Left . show) Right r1)
      outClosed <- atomically (isClosedBoundedChan outCh)
      assertEqual "outChan closed after Stage 2 stop" True outClosed

  , TestCase $ do
      -- Stage 2 stop unblocks Stage 1 when inChan is open and empty
      inCh  <- newBoundedChan 2
      outCh <- newBoundedChan 2
      let stg1 = hoistPSM (pure . runIdentity) (foldlPSM (+) (0 :: Int))
          stg2 = hoistPSM (pure . runIdentity) (foldlPSM (+) (0 :: Int))
      (h1, h2) <- connectBoundedStages 2 stg1 stg2 inCh outCh
      r2 <- assertWithin "stopStage h2 with empty inChan" 1000000 (stopStage h2)
      r1 <- assertWithin "Stage 1 wakes on empty inChan" 1000000 (waitStage h1)
      assertEqual "Stage 2 exited Right 0" (Right 0) (either (Left . show) Right r2)
      assertEqual "Stage 1 exited Right 0" (Right 0) (either (Left . show) Right r1)
      outClosed <- atomically (isClosedBoundedChan outCh)
      assertEqual "outChan closed" True outClosed

  , TestCase $ do
      -- Stage 2 crash unblocks Stage 1 on both full midChan and empty inChan
      -- (a) full midChan
      inCh1  <- newBoundedChan 4
      outCh1 <- newBoundedChan 4
      entered <- newEmptyMVar
      gate    <- newEmptyMVar
      let s1 = mkPSM (\s x -> let !s' = s + 1 in pure (s', x)) (0 :: Int)
          s2Crash = mkPSM (\_ _ -> do
            putMVar entered ()
            takeMVar gate
            throwIO StageBoom) (0 :: Int)
      (h1, h2) <- connectBoundedStages 1 s1 s2Crash inCh1 outCh1
      writeBoundedChanIO inCh1 (1 :: Int)
      assertWithin "Crash Stage 2 entered" 1000000 (takeMVar entered)
      writeBoundedChanIO inCh1 2
      writeBoundedChanIO inCh1 3
      assertWithin "Stage 1 parked on full midChan before crash" 1000000 (waitUntilState h1 3)
      putMVar gate ()
      r2 <- assertWithin "Stage 2 crash observed" 1000000 (waitStage h2)
      r1 <- assertWithin "Stage 1 wakes after Stage 2 crash (full midChan)" 1000000 (waitStage h1)
      assertBool "Stage 2 returned Left StageBoom" (either (("StageBoom" `isInfixOf`) . show) (const False) r2)
      assertEqual "Stage 1 exited Right 3" (Right 3) (either (Left . show) Right r1)
      outClosed1 <- atomically (isClosedBoundedChan outCh1)
      assertEqual "outChan1 closed on Stage 2 crash" True outClosed1

      -- (b) empty inChan
      inCh2  <- newBoundedChan 2
      outCh2 <- newBoundedChan 2
      (h1b, h2b) <- connectBoundedStages 2 s1 s2Crash inCh2 outCh2
      writeBoundedChanIO inCh2 (1 :: Int)
      assertWithin "Stage 1 processed item before crash" 1000000 (waitUntilState h1b 1)
      assertWithin "Crash Stage 2b entered" 1000000 (takeMVar entered)
      putMVar gate ()
      r2b <- assertWithin "Stage 2 crash observed (empty inChan)" 1000000 (waitStage h2b)
      r1b <- assertWithin "Stage 1 wakes after Stage 2 crash (empty inChan)" 1000000 (waitStage h1b)
      assertBool "Stage 2b returned Left StageBoom" (either (("StageBoom" `isInfixOf`) . show) (const False) r2b)
      assertEqual "Stage 1b exited Right 1" (Right 1) (either (Left . show) Right r1b)
      outClosed2 <- atomically (isClosedBoundedChan outCh2)
      assertEqual "outChan2 closed on Stage 2 crash" True outClosed2

  , TestCase $ do
      -- stopStage h1 while midChan is full does not deadlock, and h2 drains buffered items
      inCh  <- newBoundedChan 4
      outCh <- newBoundedChan 4
      entered <- newEmptyMVar
      gate    <- newEmptyMVar
      let stg1 = mkPSM (\s x -> let !s' = s + 1 in pure (s', x * 10)) (0 :: Int)
          stg2 = mkPSM (\s x -> do
            if s == 0
              then putMVar entered () >> takeMVar gate
              else pure ()
            let !s' = s + 1
            pure (s', x)) (0 :: Int)
      (h1, h2) <- connectBoundedStages 1 stg1 stg2 inCh outCh
      writeBoundedChanIO inCh (1 :: Int)
      assertWithin "Stage 2 entered before stopStage h1" 1000000 (takeMVar entered)
      writeBoundedChanIO inCh 2
      writeBoundedChanIO inCh 3
      assertWithin "Stage 1 parked on full midChan" 1000000 (waitUntilState h1 3)
      r1 <- assertWithin "stopStage h1 on full midChan" 1000000 (stopStage h1)
      assertEqual "Stage 1 exited Right 3" (Right 3) (either (Left . show) Right r1)
      putMVar gate ()
      drained <- assertWithin "Drain outCh after h1 stop" 1000000 (drainBoundedChan outCh)
      r2 <- assertWithin "Stage 2 drained buffered items" 1000000 (waitStage h2)
      assertEqual "Stage 2 drained items 10 and 20" [10, 20] drained
      assertEqual "Stage 2 final state is 2" (Right 2) (either (Left . show) Right r2)

  , TestCase $ do
      -- stopStage h2 while outChan is full tears down both stages without deadlock
      inCh  <- newBoundedChan 2
      outCh <- newBoundedChan 1
      writeBoundedChanIO outCh (999 :: Int)
      let stg1 = mkPSM (\s x -> let !s' = s + 1 in pure (s', x)) (0 :: Int)
          stg2 = mkPSM (\s x -> let !s' = s + 1 in pure (s', x)) (0 :: Int)
      (h1, h2) <- connectBoundedStages 2 stg1 stg2 inCh outCh
      writeBoundedChanIO inCh 1
      assertWithin "Stage 2 parked on full outChan" 1000000 (waitUntilState h2 1)
      r2 <- assertWithin "stopStage h2 on full outChan" 1000000 (stopStage h2)
      r1 <- assertWithin "Stage 1 wakes after h2 stop" 1000000 (waitStage h1)
      assertEqual "Stage 2 exited Right 1" (Right 1) (either (Left . show) Right r2)
      assertEqual "Stage 1 exited Right 1" (Right 1) (either (Left . show) Right r1)

  , TestCase $ do
      -- External closeBoundedChan outChan tears down both stages (empty inChan and full outChan)
      inCh1  <- newBoundedChan 2
      outCh1 <- newBoundedChan 2
      let stg = mkPSM (\s x -> let !s' = s + 1 in pure (s', x :: Int)) (0 :: Int)
      (h1, h2) <- connectBoundedStages 2 stg stg inCh1 outCh1
      closeBoundedChanIO outCh1
      r2 <- assertWithin "Stage 2 exits on external outChan close (empty)" 1000000 (waitStage h2)
      r1 <- assertWithin "Stage 1 exits on external outChan close (empty)" 1000000 (waitStage h1)
      assertEqual "Stage 2a Right 0" (Right 0) (either (Left . show) Right r2)
      assertEqual "Stage 1a Right 0" (Right 0) (either (Left . show) Right r1)

      inCh2  <- newBoundedChan 2
      outCh2 <- newBoundedChan 1
      writeBoundedChanIO outCh2 (777 :: Int)
      (h1b, h2b) <- connectBoundedStages 2 stg stg inCh2 outCh2
      writeBoundedChanIO inCh2 1
      assertWithin "Stage 2b parked on full outChan" 1000000 (waitUntilState h2b 1)
      closeBoundedChanIO outCh2
      r2b <- assertWithin "Stage 2b exits on external outChan close (full)" 1000000 (waitStage h2b)
      r1b <- assertWithin "Stage 1b exits on external outChan close (full)" 1000000 (waitStage h1b)
      assertEqual "Stage 2b Right 1" (Right 1) (either (Left . show) Right r2b)
      assertEqual "Stage 1b Right 1" (Right 1) (either (Left . show) Right r1b)
  ]

--------------------------------------------------------------------------------
-- 5. AFSM.Compat HUnit Tests
--------------------------------------------------------------------------------

compatUnitTests :: Test
compatUnitTests = TestLabel "AFSM.Compat" $ TestList
  [ TestCase $ do
      -- Wrap a legacy self-switching SM (alternating +1 and *2 TF states!) into SomePSM
      let addOneTF :: LegacySM.TF Int Int Int
          addOneTF = LegacySM.TF $ \s x ->
            let !s' = s + x + 1
            in (LegacySM.SM mulTwoTF s', s')
          mulTwoTF :: LegacySM.TF Int Int Int
          mulTwoTF = LegacySM.TF $ \s x ->
            let !s' = (s + x) * 2
            in (LegacySM.SM addOneTF s', s')
          legacyAlternating = LegacySM.SM addOneTF 0
          inputs = [2, 3, 4, 1]
          expected = LegacySM.smfmap legacyAlternating inputs
          adapted  = smToSomePSM legacyAlternating :: SomePSM Identity Int Int
      assertEqual "Self-switching legacy SM -> SomePSM matches smfmap"
        expected
        (evalPureSomePSM adapted inputs)

  , TestCase $ do
      -- psmToSFM & sfmToSomePSM round-trip in IO
      let ioAccum :: PSM IO Int Int Int
          ioAccum = mkPSM (\s x -> let !s' = s + x in pure (s', s')) 0
          asSFM   = psmToSFM ioAccum
          backPSM = sfmToSomePSM asSFM
          runSFM _ [] = pure []
          runSFM m (x : xs) = do
            (m', y) <- LegacySFM.sfmstep m x
            ys <- runSFM m' xs
            pure (y : ys)
      outSFM  <- runSFM asSFM [5, 10, 15]
      outBack <- evalSomePSM backPSM [5, 10, 15]
      assertEqual "psmToSFM execution" [5, 15, 30] outSFM
      assertEqual "sfmToSomePSM round-trip" [5, 15, 30] outBack

  , TestCase $ do
      -- Event conversion helpers
      assertEqual "smEventToMaybe Event" (Just (7 :: Int)) (smEventToMaybe (LegacySM.Event 7))
      assertEqual "smEventToMaybe ErrEvent" (Nothing :: Maybe Int) (smEventToMaybe (LegacySM.ErrEvent "e"))
      assertEqual "maybeToSMEvent Just" (LegacySM.Event (3 :: Int)) (maybeToSMEvent (Just 3))
      assertEqual "sfEventToMaybe / maybeToSFEvent"
        (Just True, LegacySF.NoEvent :: LegacySF.Event Bool)
        (sfEventToMaybe (LegacySF.Event True), maybeToSFEvent Nothing)
  ]

--------------------------------------------------------------------------------
-- 6. QuickCheck Property Suite
--------------------------------------------------------------------------------

prop_paraAssociativity :: [Int] -> Property
prop_paraAssociativity xs =
  let m1 = foldlPSM (+) (1 :: Int)
      m2 = delayPSM (0 :: Int)
      m3 = foldlPSM (\acc x -> acc * 2 + x) (0 :: Int)
      leftAssoc  = (m1 >>>> m2) >>>> m3
      rightAssoc = m1 >>>> (m2 >>>> m3)
  in evalPurePSM leftAssoc xs === evalPurePSM rightAssoc xs

prop_paraIdentityLaws :: [Int] -> Property
prop_paraIdentityLaws xs =
  let m = foldlPSM (+) (0 :: Int) >>>> delayPSM 5
  in (evalPurePSM (idPSM >>>> m) xs === evalPurePSM m xs)
       .&&. (evalPurePSM (m >>>> idPSM) xs === evalPurePSM m xs)

prop_delayShiftsStream :: Int -> [Int] -> Property
prop_delayShiftsStream x0 xs =
  evalPurePSM (delayPSM x0) xs === take (length xs) (x0 : xs)

prop_sumPSMBranchIsolation :: [Either Int Int] -> Property
prop_sumPSMBranchIsolation xs =
  let mSum = sumPSM (foldlPSM (+) (0 :: Int)) (foldlPSM (+) (0 :: Int))
      (mEnd, _) = execPurePSM mSum xs
      expectedL = sum [a | Left a  <- xs]
      expectedR = sum [b | Right b <- xs]
  in getState mEnd === (expectedL, expectedR)

prop_snapPSMCheckpointMidStream :: [Either Int Int] -> [Either Int Int] -> Property
prop_snapPSMCheckpointMidStream xs1 xs2 =
  let (_, fullOut)   = execPureSnapPSM branchingFeedbackSnap (xs1 ++ xs2)
      (mid, out1)    = execPureSnapPSM branchingFeedbackSnap xs1
      bytes          = checkpointJSON mid
  in case restoreJSON bytes branchingFeedbackSnap of
       Left _         -> property False
       Right restored ->
         let (_, out2) = execPureSnapPSM restored xs2
         in (out1 ++ out2) === fullOut

prop_circuitCompilationEquivalence :: [Either Int Int] -> Property
prop_circuitCompilationEquivalence xs =
  let compiledSnap = compileSnapCircuit sampleSnapCircuit
      directSnap :: SnapPSM Identity (Either Int Int) (Int, Int)
      directSnap = proc inp -> do
        rec prevSum  <- snapDelay 0 -< curSum
            branched <- (snapFoldl (+) 0 +++ snapDelay 0) -< inp
            let delta  = either id negate branched
                curSum = prevSum + delta
            peak     <- snapFoldl max 0 -< curSum
        returnA -< (curSum, peak)
      asSomeCircuit :: Circuit Identity (Either Int Int) (Int, Int)
      asSomeCircuit =
        namedLoop "feedback-bus" $
          proc (inp, feedbackIn) -> do
            prevSum  <- component "FeedbackDelay" (delayPSM 0) -< feedbackIn
            branched <- (component "LeftAcc" (foldlPSM (+) 0)
                           +++ component "RightDelay" (delayPSM 0)) -< inp
            delta    <- (namedArr "fromLeft" id ||| namedArr "fromRight" negate) -< branched
            let curSum = prevSum + delta
            peak     <- component "PeakTracker" (foldlPSM max 0) -< curSum
            returnA  -< ((curSum, peak), curSum)
      outSnap   = evalPureSnapPSM compiledSnap xs
      outDirect = evalPureSnapPSM directSnap xs
      outSome   = evalPureSomePSM (compileCircuit asSomeCircuit) xs
  in (outSnap === outDirect) .&&. (outSnap === outSome)

prop_namedSnapCircuitCheckpointMidStream :: [Either Int Int] -> [Either Int Int] -> Property
prop_namedSnapCircuitCheckpointMidStream xs1 xs2 =
  let base = compileNamedSnapCircuit sampleSnapCircuit
      (_, fullOut) = execPureNamedSnapPSM base (xs1 ++ xs2)
      (mid, out1)  = execPureNamedSnapPSM base xs1
      bytes        = checkpointNamedJSON mid
  in case restoreNamedJSON bytes (compileNamedSnapCircuit sampleSnapCircuit) of
       Left _         -> property False
       Right restored ->
         let (_, out2) = execPureNamedSnapPSM restored xs2
         in (out1 ++ out2) === fullOut

prop_componentKeysUnique :: [String] -> Property
prop_componentKeysUnique names =
  let circuit = foldr
        (\nm acc -> snapComponent nm (delayPSM (0 :: Int)) >>> acc)
        id
        names :: SnapCircuit Identity Int Int
      keys = componentKeys circuit
  in (length keys === length (componentNames circuit))
       .&&. (nub keys === keys)

prop_compatRoundTrips :: [Int] -> Property
prop_compatRoundTrips xs =
  let p = foldlPSM (+) (0 :: Int) >>>> delayPSM 0
      viaSM = smToSomePSM (psmToSM p) :: SomePSM Identity Int Int
      viaSF = sfToSomePSM (psmToSF p) :: SomePSM Identity Int Int
      expected = evalPurePSM p xs
  in (evalPureSomePSM viaSM xs === expected)
       .&&. (evalPureSomePSM viaSF xs === expected)

runQuickCheckSuite :: IO Bool
runQuickCheckSuite = do
  putStrLn "\n--- Running AFSM v0.2 QuickCheck Property Suite ---"
  results <- sequence $
    [ quickCheckResult prop_paraAssociativity
    , quickCheckResult prop_paraIdentityLaws
    , quickCheckResult prop_delayShiftsStream
    , quickCheckResult prop_sumPSMBranchIsolation
    , quickCheckResult prop_snapPSMCheckpointMidStream
    , quickCheckResult prop_circuitCompilationEquivalence
    , quickCheckResult prop_namedSnapCircuitCheckpointMidStream
    , quickCheckResult prop_componentKeysUnique
    , quickCheckResult prop_compatRoundTrips
    ] ++ paraArrowQuickCheckProps ++ v3QuickCheckProps ++ v4QuickCheckProps ++ v5QuickCheckProps ++ kernelJSONQuickCheckProps
  pure (all isSuccessResult results)
  where
    isSuccessResult Success{} = True
    isSuccessResult _         = False

--------------------------------------------------------------------------------
-- Main Runner
--------------------------------------------------------------------------------

allUnitTests :: Test
allUnitTests = TestList
  [ paraUnitTests
  , paraArrowUnitTests
  , snapshotUnitTests
  , circuitUnitTests
  , concurrentUnitTests
  , compatUnitTests
  , v3UnitTests
  , v4UnitTests
  , v5UnitTests
  , kernelJSONUnitTests
  ]

main :: IO ()
main = do
  putStrLn "=== Running AFSM v0.2/v0.3/v0.4/v0.5 HUnit Suite ==="
  testCounts <- runTestTT allUnitTests
  qcOk       <- runQuickCheckSuite
  let unitOk = errors testCounts == 0 && failures testCounts == 0
  unless (unitOk && qcOk) exitFailure
