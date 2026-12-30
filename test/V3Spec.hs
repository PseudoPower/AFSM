{-# LANGUAGE DeriveGeneric #-}

module V3Spec
  ( v3UnitTests
  , v3QuickCheckProps
  ) where

import Control.Arrow (Arrow(..), ArrowChoice(..), (>>>))
import qualified Control.Category as C
import Data.Aeson (FromJSON, ToJSON, Value)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as BL8
import Data.Functor.Identity (Identity)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import GHC.Generics (Generic)

import Test.HUnit
import Test.QuickCheck

import AFSM

--------------------------------------------------------------------------------
-- Domain Fixtures for Verification & Migration Tests
--------------------------------------------------------------------------------

data DoorCmd = Open | Close | Move | Stop
  deriving (Eq, Ord, Show, Generic)

instance ToJSON DoorCmd
instance FromJSON DoorCmd

data DoorState = DoorState
  { dsOpen   :: !Bool
  , dsMoving :: !Bool
  , dsFloor  :: !Int
  } deriving (Eq, Ord, Show, Generic)

instance ToJSON DoorState
instance FromJSON DoorState

buggyDoorPSM :: PSM Identity DoorState DoorCmd DoorState
buggyDoorPSM = mkPSM step (DoorState False False 0)
  where
    step st cmd = pure (st', st')
      where
        st' = case cmd of
          Open  -> st { dsOpen = True, dsMoving = False }
          Close -> st { dsOpen = False }
          Move  -> st { dsMoving = True, dsFloor = min 2 (dsFloor st + 1) } -- BUG: ignores dsOpen!
          Stop  -> st { dsMoving = False }

safeDoorPSM :: PSM Identity DoorState DoorCmd DoorState
safeDoorPSM = mkPSM step (DoorState False False 0)
  where
    step st cmd = pure (st', st')
      where
        st' = case cmd of
          Open
            | not (dsMoving st) -> st { dsOpen = True }
            | otherwise         -> st
          Close -> st { dsOpen = False }
          Move
            | not (dsOpen st) -> st { dsMoving = True, dsFloor = min 2 (dsFloor st + 1) }
            | otherwise       -> st { dsMoving = False }
          Stop  -> st { dsMoving = False }

-- Request/Ack protocol fixture for EventuallyWithin bounded response tests
data ReqCmd = Req | Tick
  deriving (Eq, Ord, Show, Generic)

-- | Wait @latency@ ticks before emitting True (Ack) on Req.
mkAckPSM :: Int -> PSM Identity Int ReqCmd Bool
mkAckPSM latency = mkPSM step 0
  where
    step pending cmd
      | pending > 1 = pure (pending - 1, False)
      | pending == 1 = pure (0, True)
      | otherwise = case cmd of
          Req  -> if latency <= 0 then pure (0, True) else pure (latency, False)
          Tick -> pure (0, False)

--------------------------------------------------------------------------------
-- Helper: Extract Embedded JSON Payload from Generated HTML Debugger
--------------------------------------------------------------------------------

extractPayloadJSON :: String -> Maybe String
extractPayloadJSON html =
  let marker = "<script id=\"afsm-payload\" type=\"application/json\">"
      endTag = "</script>"
  in case findAfter marker html of
       Nothing   -> Nothing
       Just rest -> takeBefore endTag rest
  where
    findAfter pat s
      | pat `List.isPrefixOf` s = Just (drop (length pat) s)
      | otherwise = case s of
          []     -> Nothing
          (_:xs) -> findAfter pat xs

    takeBefore pat = go []
      where
        go acc s
          | pat `List.isPrefixOf` s = Just (reverse acc)
          | otherwise = case s of
              []     -> Nothing
              (c:cs) -> go (c : acc) cs

--------------------------------------------------------------------------------
-- Unit Tests: MVP-1 (Causality & Optimize), MVP-2 (Verify), MVP-3 (Migrate),
-- MVP-4 (Trace & Offline HTML Debugger)
--------------------------------------------------------------------------------

causalityTests :: Test
causalityTests = TestLabel "AFSM.Circuit.Causality" $ TestList
  [ TestCase $ do
      -- Positive cases: statically proved causal
      let c1 :: SnapCircuit Identity Int Int
          c1 = namedLoop "acc-before" $
            second (snapDelayCircuit "reg" (0 :: Int))
              >>> namedArr "sum" (\(x, prev) -> let s = x + prev in (s, s))

          c2 :: SnapCircuit Identity Int Int
          c2 = namedLoop "acc-after" $
            namedArr "sum" (\(x, prev) -> let s = x + prev in (s, s))
              >>> second (snapDelayCircuit "reg" (0 :: Int))

          c3 :: SnapCircuit Identity Int Int
          c3 = namedLoop "fanout-delay" $
            namedArr "add" (uncurry (+))
              >>> (C.id &&& snapDelayCircuit "reg" (0 :: Int))

          c4 :: SnapCircuit Identity Int Int
          c4 = namedLoop "swap-first-swap" $
            wireSwap
              >>> first (snapDelayCircuit "reg" (0 :: Int))
              >>> wireSwap
              >>> namedArr "sum" (\(x, prev) -> let s = x + prev in (s, s))

          c5 :: SnapCircuit Identity (Either Int Int) (Either Int Int)
          c5 = snapDelayCircuit "leftReg" (0 :: Int) +++ snapDelayCircuit "rightReg" (0 :: Int)

      assertBool "second delay >>> arr is causal" (isCausal c1)
      assertBool "arr >>> second delay is causal" (isCausal c2)
      assertBool "arr >>> (id &&& delay) is causal" (isCausal c3)
      assertBool "wireSwap >>> first delay >>> wireSwap is causal" (isCausal c4)
      assertEqual "both-Moore choice has Delayed minDelay" Delayed (crMinDelay (analyzeCausality c5))

      case compileVerifiedCircuit c1 of
        Left err -> assertFailure ("Expected safe circuit to compile, got: " ++ show err)
        Right m  -> assertEqual "compiled verified feedback outputs" [1, 3, 6, 10] (evalPureNamedSnapPSM m [1, 2, 3, 4])

      case compileVerifiedCircuit c4 of
        Left err -> assertFailure ("Expected wireSwap circuit to compile, got: " ++ show err)
        Right m  -> assertEqual "wireSwap lazy feedback outputs" [1, 3, 6, 10] (evalPureNamedSnapPSM m [1, 2, 3, 4])

  , TestCase $ do
      -- Negative cases: statically rejected combinational cycles
      let badId :: SnapCircuit Identity Int Int
          badId = namedLoop "bad-id" C.id

          badMealy :: SnapCircuit Identity Int Int
          badMealy = namedLoop "bad-mealy" $
            second (snapComponent "sum" (foldlPSM (+) (0 :: Int)))
              >>> namedArr "dup" (\(x, y) -> (x + y, x + y))

          -- Delaying wire 1 (via first or swap >>> second >>> swap) leaves
          -- feedback wire 2 instantaneous (c_in -> c_out = Instant) -> unsafe!
          badDelayWrongWire :: SnapCircuit Identity Int Int
          badDelayWrongWire = namedLoop "bad-wrong-wire" $
            wireSwap
              >>> second (snapDelayCircuit "reg" (0 :: Int))
              >>> wireSwap

          -- Conversely, second delay >>> wireSwap routes external input `a`
          -- to feedback `c_out`, so c_in -> c_out = Independent (truly causal!)
          safeIndependentFeedback :: SnapCircuit Identity Int Int
          safeIndependentFeedback = namedLoop "independent-fb" $
            second (snapDelayCircuit "reg" (0 :: Int))
              >>> wireSwap

      assertBool "loop id rejected" (not (isCausal badId))
      assertBool "loop with Mealy component rejected" (not (isCausal badMealy))
      assertBool "loop delaying wrong wire rejected" (not (isCausal badDelayWrongWire))
      assertBool "independent feedback wire proved causal" (isCausal safeIndependentFeedback)
      case compileVerifiedCircuit safeIndependentFeedback of
        Left err -> assertFailure ("Expected independent feedback to compile: " ++ show err)
        Right m  -> assertEqual "independent feedback outputs delayed input" [0, 10, 20, 30] (evalPureNamedSnapPSM m [10, 20, 30, 40])

      case compileVerifiedCircuit badMealy of
        Right _ -> assertFailure "Expected compileVerifiedCircuit to reject Mealy loop"
        Left issues -> do
          assertEqual "exactly 1 causality issue" 1 (length issues)
          assertEqual "offending loop name" "bad-mealy" (ciLoopName (case issues of (i:_) -> i; [] -> error "impossible"))
  ]

optimizeTests :: Test
optimizeTests = TestLabel "AFSM.Circuit.Optimize" $ TestList
  [ TestCase $ do
      let messy :: SnapCircuit Identity Int (Int, Int)
          messy =
            C.id
              >>> namedArr "a" (+ 1)
              >>> namedArr "b" (* 2)
              >>> C.id
              >>> ((wireDup >>> (snapComponent "sum" (foldlPSM (+) (0 :: Int)) *** C.id) >>> namedArr "extract" fst)
                    &&& (namedArr "c" (+ 5) >>> namedArr "d" negate))
              >>> C.id

          (optC, stats) = optimizeCircuitWithStats messy
          mBasic = compileNamedSnapCircuit messy
          mOpt   = compileOptimizedNamedSnapCircuit messy
          xs     = [1, -3, 7, 2, 10]
          (mBasic', outBasic) = execPureNamedSnapPSM mBasic xs
          (mOpt', outOpt)     = execPureNamedSnapPSM mOpt xs

      assertBool "eliminated identities > 0" (osEliminatedIds stats > 0)
      assertBool "fused pure arrows > 0" (osFusedPureArrows stats > 0)
      assertEqual "schema hash preserved exactly" (circuitSchemaHash messy) (circuitSchemaHash optC)
      assertEqual "component keys preserved exactly" (componentKeys messy) (componentKeys optC)
      assertEqual "outputs match basic compiler" outBasic outOpt
      assertEqual "named snapshots match basic compiler"
        (checkpointNamedSnapshot mBasic')
        (checkpointNamedSnapshot mOpt')

      -- Choice / Fanin / Par mixed pure+stateful compact compilation parity
      let mixedChoice :: SnapCircuit Identity (Either Int Int) Int
          mixedChoice =
            (namedArr "pureLeft" (* 10) ||| snapComponent "rightSum" (foldlPSM (+) (0 :: Int)))
              >>> namedArr "post" (+ 1)
          eInputs = [Left 3, Right 4, Right 6, Left 2]
      assertEqual "compact mixed fanin parity"
        (evalPureNamedSnapPSM (compileNamedSnapCircuit mixedChoice) eInputs)
        (evalPureNamedSnapPSM (compileOptimizedNamedSnapCircuit mixedChoice) eInputs)
      assertEqual "compact choice schema hash parity"
        (circuitSchemaHash mixedChoice)
        (circuitSchemaHash (optimizeCircuit mixedChoice))
  ]

verifyTests :: Test
verifyTests = TestLabel "AFSM.Verify" $ TestList
  [ TestCase $ do
      -- Elevator safety invariant: BFS catches buggy controller in minimum 2 steps, verifies fixed controller
      let alphabet = [Open, Close, Move, Stop]
          buggyC   = snapComponent "door" buggyDoorPSM
          safeC    = snapComponent "door" safeDoorPSM
          spec     = stateInvariant "door-interlock" $ \snap ->
            case Map.lookup "door" (csEntries snap) >>= decodeDoor of
              Nothing -> False
              Just st -> not (dsOpen st && dsMoving st)
          decodeDoor v = case Aeson.fromJSON v of
            Aeson.Success s -> Just s
            Aeson.Error _   -> Nothing

      case checkNamedSnapCircuit defaultCheckConfig alphabet spec buggyC of
        Violated ce -> do
          assertEqual "BFS finds minimal 2-step counterexample" [Open, Move] (ceInputs ce)
          let mermaid = renderCounterexampleMermaid ce
              trace   = counterexampleToTrace "Door Bug" ce
          assertBool "Mermaid counterexample contains VIOLATION" ("VIOLATION:" `List.isInfixOf` mermaid)
          assertEqual "Counterexample trace has 1 branch" 1 (length (ctBranches trace))
          case ctBranches trace of
            (br : _) -> do
              assertEqual "Counterexample branch has 2 frames" 2 (length (btFrames br))
              assertBool "Final frame annotated with violation note" (any (\f -> tfNote f /= Nothing) (btFrames br))
            [] -> assertFailure "Expected branch"
        other -> assertFailure ("Expected Violated, got: " ++ show other)

      let safeRes = checkNamedSnapCircuit defaultCheckConfig alphabet spec safeC
      assertBool "Safe door controller exhaustively verified" (isVerified safeRes)

  , TestCase $ do
      -- Bounded response (EventuallyWithin) via product monitor automaton
      let ackSpec = eventuallyWithin "ack-within-2" 2
            (\_ inp _ _ -> inp == Req)
            (\_ _ out _ -> out)
          goodAck = mkAckPSM 2 -- acks 2 steps after Req -> satisfies k=2!
          slowAck = mkAckPSM 3 -- acks 3 steps after Req -> violates k=2!

      assertBool "latency=2 verified against k=2" $
        isVerified (checkPSM defaultCheckConfig id [Req, Tick] ackSpec goodAck)

      case checkPSM defaultCheckConfig id [Req, Tick] ackSpec slowAck of
        Violated ce ->
          assertEqual "slowAck fails at step 3 (Req + 2 Ticks)" 3 (length (ceSteps ce))
        other ->
          assertFailure ("Expected Violated for slowAck, got: " ++ show other)

  , TestCase $ do
      -- Initial state violation & Truncated config bounds
      let badInitSpec = stateInvariant "positive-init" (> (0 :: Int))
      case checkPSM defaultCheckConfig id [1 :: Int] badInitSpec (foldlPSM (+) 0) of
        Violated ce -> assertEqual "initial violation has 0 steps" 0 (length (ceSteps ce))
        other       -> assertFailure ("Expected initial Violated, got: " ++ show other)

      let tinyCfg = CheckConfig { ccMaxDepth = 2, ccMaxStates = 5 }
          unboundedAcc = foldlPSM (+) (0 :: Int)
      case checkPSM tinyCfg id [1 :: Int] (always "non-neg" (\_ _ out _ -> out >= 0)) unboundedAcc of
        Truncated{} -> pure ()
        other       -> assertFailure ("Expected Truncated on unbounded machine, got: " ++ show other)
  ]

migrateTests :: Test
migrateTests = TestLabel "AFSM.Migrate" $ TestList
  [ TestCase $ do
      -- Full v1 -> v2 schema migration (rename, typed transform, insert, drop, split, merge)
      let cV1 :: SnapCircuit Identity Int ((Int, Int), Int)
          cV1 =
            (snapComponent "sum" (foldlPSM (+) (0 :: Int))
              &&& snapComponent "old_peak" (foldlPSM max (0 :: Int)))
              &&& snapComponent "legacy_drop" (foldlPSM (\a _ -> a + 1) (0 :: Int))

          cV2 :: SnapCircuit Identity Int ((Int, Int), Int)
          cV2 =
            (snapComponent "total" (foldlPSM (+) (0 :: Int))
              &&& snapComponent "scaled_peak" (foldlPSM max (0 :: Int)))
              &&& snapComponent "new_flag" (foldlPSM (+) (0 :: Int))

          mV1 = compileOptimizedNamedSnapCircuit cV1
          (mV1', _) = execPureNamedSnapPSM mV1 [10, 25, -5]
          snapV1 = checkpointNamedSnapshot mV1'

          plan =
            assertSourceHash (circuitSchemaHash cV1)
              <> renameKey "sum" "total"
              <> renameKey "old_peak" "scaled_peak"
              <> transformKeyTyped "scaled_peak" (\p -> Right ((p :: Int) * 10))
              <> dropKey "legacy_drop"
              <> insertDefault "new_flag" (7 :: Int)

          mV2Template = compileOptimizedNamedSnapCircuit cV2

      case migrateAndRestoreNamed plan snapV1 mV2Template of
        Left err -> assertFailure ("Migration failed: " ++ err)
        Right mV2 -> do
          -- sum was 30, peak was 25 -> scaled_peak = 250, new_flag = 7
          -- stepping input 5 yields total=35, scaled_peak=250, new_flag=12
          let (_, out) = stepPureNamedSnapPSM mV2 5
          assertEqual "migrated v2 output" ((35, 250), 12) out

      -- SplitKey and MergeKeys round-trip
      let splitPlan =
            splitKey "sum"
              [ ("sum_hi", \v -> case Aeson.fromJSON v of
                    Aeson.Success n -> Right (Aeson.toJSON ((n :: Int) `div` 2))
                    Aeson.Error e   -> Left e)
              , ("sum_lo", \v -> case Aeson.fromJSON v of
                    Aeson.Success n -> Right (Aeson.toJSON ((n :: Int) - (n `div` 2)))
                    Aeson.Error e   -> Left e)
              ]
          mergePlan =
            mergeKeys ["sum_hi", "sum_lo"] "sum" $ \vals ->
              case traverse Aeson.fromJSON vals of
                Aeson.Success [a, b] -> Right (Aeson.toJSON ((a :: Int) + b))
                _                    -> Left "expected 2 ints"
      case applyMigration (splitPlan <> mergePlan) snapV1 of
        Left err     -> assertFailure ("split+merge failed: " ++ err)
        Right snapRT -> assertEqual "split followed by merge preserves snapshot" snapV1 snapRT

      -- Wrong source hash rejected atomically
      case applyMigration (assertSourceHash "0000000000000000") snapV1 of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected mismatched AssertSourceHash to fail"

      -- Stale precondition diff rejected
      let snap0 = checkpointNamedSnapshot mV1
          d01   = diffSnapshots snap0 snapV1
      case applySnapshotDiff d01 snapV1 of
        Left _  -> pure ()
        Right _ -> assertFailure "Expected applying diff against wrong base state to fail"
  ]

traceAndHtmlTests :: Test
traceAndHtmlTests = TestLabel "AFSM.Trace & AFSM.Debug.HTML" $ TestList
  [ TestCase $ do
      -- Duplicate raw names verify exact componentKey <-> SVG graph mapping
      let circuit :: SnapCircuit Identity Int (Int, Int)
          circuit =
            snapComponent "acc" (foldlPSM (+) (0 :: Int))
              &&& snapDelayCircuit "acc" (0 :: Int)

          compiled = compileOptimizedNamedSnapCircuit circuit
          rec0 = mkCircuitRecorder "DupKey Demo" compiled
          (rec1, mainOuts) = execPureRecorder rec0 [2, 5, 3, 4]

      assertEqual "main outputs" [(2, 0), (7, 2), (10, 5), (14, 3)] mainOuts

      -- Counterfactual fork at step 2
      case forkPureRecorderBranch "alt" "main" 2 [100, -10] rec1 of
        Left err -> assertFailure ("Fork failed: " ++ err)
        Right (rec2, altOuts) -> do
          -- At step 2, state is acc#1=7, acc#2=5 -> input 100 yields (107, 5), then -10 yields (97, 100)
          assertEqual "fork outputs" [(107, 5), (97, 100)] altOuts
          assertEqual "branches in order" ["main", "alt"] (listRecorderBranches rec2)

          -- Verify rewind does not corrupt forked branch and reconstructs exact snapshot
          let trace = exportCircuitTrace rec2
          case Aeson.eitherDecode (Aeson.encode trace) of
            Left err      -> assertFailure ("CircuitTrace JSON round-trip failed: " ++ err)
            Right traceRT -> assertEqual "CircuitTrace JSON round-trip" trace traceRT

          case ctBranches trace of
            (mainBr : _) -> do
              case reconstructSnapshotAt mainBr 2 of
                Left err -> assertFailure ("reconstructSnapshotAt failed: " ++ err)
                Right s2 ->
                  assertEqual "reconstructed step 2 matches exact component keys"
                    (Map.fromList [("acc#1", Aeson.toJSON (7 :: Int)), ("acc#2", Aeson.toJSON (5 :: Int))])
                    (csEntries s2)
            [] -> assertFailure "Expected main branch"

          -- Extract positioned graph & verify duplicate component keys match 1-to-1
          let graph = extractCircuitGraph circuit
              graphKeys = mapMaybe gnComponentKey (cgNodes graph)
          assertEqual "SVG graph keys match circuit componentKeys" (componentKeys circuit) graphKeys
          assertBool "graph marks causalSafe" (cgCausalSafe graph)

          -- Generate offline HTML and validate embedded JSON payload round-trips cleanly
          let html = renderDebugHTML "DupKey <Demo>" circuit trace
          assertBool "HTML5 doctype present" ("<!DOCTYPE html>" `List.isPrefixOf` html)
          assertBool "Title escaped safely" ("DupKey &lt;Demo&gt;" `List.isInfixOf` html)
          case extractPayloadJSON html of
            Nothing -> assertFailure "Missing embedded afsm-payload JSON script"
            Just rawJson ->
              case Aeson.eitherDecode (BL8.pack rawJson) :: Either String Value of
                Left err -> assertFailure ("Embedded payload invalid JSON: " ++ err)
                Right _  -> pure ()

  , TestCase $ do
      -- XSS / </script> breakout safety when state contains literal "</script>"
      let xssCircuit :: SnapCircuit Identity String String
          xssCircuit = snapComponent "msg" (delayPSM "</script><script>alert(1)</script>")
          rec0 = mkCircuitRecorder "XSS Safety" (compileOptimizedNamedSnapCircuit xssCircuit)
          (rec1, _) = stepPureRecorder rec0 "<!-- comment --></script>"
          html = renderDebugHTML "XSS Test" xssCircuit (exportCircuitTrace rec1)
      case extractPayloadJSON html of
        Nothing -> assertFailure "Payload script broken by </script> in state!"
        Just rawJson ->
          case Aeson.eitherDecode (BL8.pack rawJson) :: Either String Value of
            Left err -> assertFailure ("Escaped payload JSON failed decode: " ++ err)
            Right _  -> pure ()
  ]

v3UnitTests :: Test
v3UnitTests = TestLabel "AFSM v0.3 PL Compiler & Engineering Stack" $ TestList
  [ causalityTests
  , optimizeTests
  , verifyTests
  , migrateTests
  , traceAndHtmlTests
  ]

--------------------------------------------------------------------------------
-- QuickCheck Properties
--------------------------------------------------------------------------------

-- | Verify AST optimization + compact compilation preserves outputs,
-- checkpoints, schema hash, and component keys across arbitrary input streams.
prop_optimizeAndCompactEquivalence :: [Int] -> [Either Int Int] -> Property
prop_optimizeAndCompactEquivalence xs eXs =
  let cNum :: SnapCircuit Identity Int (Int, Int)
      cNum =
        C.id
          >>> namedArr "p1" (+ 3)
          >>> namedArr "p2" (* 2)
          >>> (snapComponent "sum" (foldlPSM (+) (0 :: Int))
                &&& (C.id >>> snapDelayCircuit "prev" (0 :: Int) >>> namedArr "neg" negate))
          >>> C.id

      cChoice :: SnapCircuit Identity (Either Int Int) Int
      cChoice =
        (namedArr "l1" (+ 1) >>> namedArr "l2" (* 2))
          ||| (snapComponent "rSum" (foldlPSM (+) (0 :: Int)) >>> C.id)

      optNum    = optimizeCircuit cNum
      optChoice = optimizeCircuit cChoice
      (nBasic, outBasic) = execPureNamedSnapPSM (compileNamedSnapCircuit cNum) xs
      (nOpt,   outOpt)   = execPureNamedSnapPSM (compileOptimizedNamedSnapCircuit cNum) xs
      cBasicOut = evalPureNamedSnapPSM (compileNamedSnapCircuit cChoice) eXs
      cOptOut   = evalPureNamedSnapPSM (compileOptimizedNamedSnapCircuit cChoice) eXs
  in (outBasic === outOpt)
       .&&. (checkpointNamedSnapshot nBasic === checkpointNamedSnapshot nOpt)
       .&&. (circuitSchemaHash cNum === circuitSchemaHash optNum)
       .&&. (componentKeys cNum === componentKeys optNum)
       .&&. (cBasicOut === cOptOut)
       .&&. (circuitSchemaHash cChoice === circuitSchemaHash optChoice)

-- | Verify SnapshotDiff forward application, inversion rollback, and JSON
-- round-trip laws over arbitrary key-value snapshots.
prop_snapshotDiffInvertible :: [(String, Int)] -> [(String, Int)] -> Property
prop_snapshotDiffInvertible kvs1 kvs2 =
  let mkSnap h pairs = CircuitSnapshot
        { csVersion    = circuitSnapshotVersion
        , csSchemaHash = h
        , csEntries    = Map.fromList [ (k, Aeson.toJSON v) | (k, v) <- pairs ]
        }
      s1   = mkSnap "hash-a" kvs1
      s2   = mkSnap "hash-b" kvs2
      diff = diffSnapshots s1 s2
      inv  = invertSnapshotDiff diff
  in (applySnapshotDiff diff s1 === Right s2)
       .&&. (applySnapshotDiff inv s2 === Right s1)
       .&&. (Aeson.eitherDecode (Aeson.encode diff) === Right diff)

-- | Verify checkTraceAgainstSpec catches violations and passes valid traces on
-- an unbounded integer accumulator.
prop_verifyUnboundedTrace :: [NonNegative Int] -> Property
prop_verifyUnboundedTrace nonNegs =
  let xs   = map getNonNegative nonNegs
      acc  = foldlPSM (+) (0 :: Int)
      spec = always "monotone-non-decreasing" (\sBefore _ out sAfter -> out >= sBefore && sAfter >= sBefore)
  in case checkTraceAgainstSpec spec acc xs of
       Right outs -> outs === drop 1 (scanl (+) 0 xs)
       Left ce    -> counterexample (ceReason ce) False

v3QuickCheckProps :: [IO Result]
v3QuickCheckProps =
  [ quickCheckResult prop_optimizeAndCompactEquivalence
  , quickCheckResult prop_snapshotDiffInvertible
  , quickCheckResult prop_verifyUnboundedTrace
  ]
