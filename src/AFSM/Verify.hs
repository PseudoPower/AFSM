{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Verify
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Explicit-state formal verification for 'PSM' and 'SnapCircuit' machines:
--
-- * __Bounded BFS Model Checking__ ('checkPSM', 'checkNamedSnapCircuit'):
--   Explores reachable states across a finite input alphabet using product
--   monitor automata for both safety invariants ('always', 'stateInvariant',
--   'never') and bounded temporal response ('eventuallyWithin'). When a
--   property fails, BFS guarantees a __minimum-length counterexample__.
-- * __Diagnostic Bridge__: Render any counterexample directly to a Mermaid
--   flowchart ('renderCounterexampleMermaid') or convert it into a
--   'CircuitTrace' ('counterexampleToTrace') for visual inspection in
--   "AFSM.Debug.HTML".
-- * __Unbounded Trace Verification__ ('checkTraceAgainstSpec'): Check the exact
--   same 'Spec' over arbitrary QuickCheck-generated input streams for unbounded
--   or continuous state spaces without adding a @QuickCheck@ library dependency.
-----------------------------------------------------------------------------

module AFSM.Verify
  ( -- * Temporal Specifications
    Spec
  , stateInvariant
  , always
  , never
  , eventuallyWithin
  , andSpec
  , allSpecs

    -- * Verification Configuration & Results
  , CheckConfig(..)
  , defaultCheckConfig
  , VerifyStep(..)
  , Counterexample(..)
  , VerifyResult(..)
  , isVerified

    -- * Bounded BFS Model Checking
  , checkPSM
  , checkNamedSnapCircuit
  , canonicalSnapshotKey

    -- * Trace Evaluation (for QuickCheck & Unbounded State Spaces)
  , checkTraceAgainstSpec

    -- * Counterexample Diagnostics
  , renderCounterexampleMermaid
  , counterexampleToTrace
  ) where

import Data.Aeson (ToJSON, Value(..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import qualified Data.Foldable as Foldable
import Data.Functor.Identity (Identity(..))
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Sequence (Seq(..), (|>))
import qualified Data.Sequence as Seq
import qualified Data.Set as Set

import AFSM.Circuit
import AFSM.Migrate (changedKeys, diffSnapshots)
import AFSM.Para
import AFSM.Snapshot (getState)
import AFSM.Trace

--------------------------------------------------------------------------------
-- Temporal Specifications & Product Monitor Automaton
--------------------------------------------------------------------------------

-- | Composable safety and bounded-response specification over state @s@,
-- input @a@, and output @b@.
data Spec s a b
  = StateInv !String !(s -> Bool)
  | TransInv !String !(s -> a -> b -> s -> Bool)
  | BoundResp !String !Int !(s -> a -> b -> s -> Bool) !(s -> a -> b -> s -> Bool)
  | SpecAnd !(Spec s a b) !(Spec s a b)

-- | State safety invariant that must hold on the initial state and after every
-- transition.
stateInvariant :: String -> (s -> Bool) -> Spec s a b
stateInvariant = StateInv

-- | Transition safety invariant @p beforeState input output afterState@ that
-- must hold on every reachable step.
always :: String -> (s -> a -> b -> s -> Bool) -> Spec s a b
always = TransInv

-- | Forbidden-state invariant: @never name badPred@ fails whenever @badPred s@
-- becomes 'True'.
never :: String -> (s -> Bool) -> Spec s a b
never name bad = StateInv name (not . bad)

-- | Bounded response (LeadsTo): whenever @trigger@ holds on a step, @response@
-- must hold on that step (if @maxSteps == 0@) or within @maxSteps@ subsequent
-- steps.
eventuallyWithin
  :: String
  -> Int
  -> (s -> a -> b -> s -> Bool)
  -> (s -> a -> b -> s -> Bool)
  -> Spec s a b
eventuallyWithin name k = BoundResp name (max 0 k)

-- | Conjunction of two specifications.
andSpec :: Spec s a b -> Spec s a b -> Spec s a b
andSpec = SpecAnd

-- | Conjunction of a list of specifications.
allSpecs :: [Spec s a b] -> Spec s a b
allSpecs []     = StateInv "trivial" (const True)
allSpecs (x:xs) = List.foldl' SpecAnd x xs

-- Internal flattened monitor representation for BFS product automaton.
data CompiledSpec s a b = CompiledSpec
  { csStateInvs  :: ![(String, s -> Bool)]
  , csTransInvs  :: ![(String, s -> a -> b -> s -> Bool)]
  , csBoundResps :: ![(String, Int, s -> a -> b -> s -> Bool, s -> a -> b -> s -> Bool)]
  }

compileSpec :: Spec s a b -> CompiledSpec s a b
compileSpec spec = go spec (CompiledSpec [] [] [])
  where
    go (StateInv nm p) acc      = acc { csStateInvs = csStateInvs acc ++ [(nm, p)] }
    go (TransInv nm p) acc      = acc { csTransInvs = csTransInvs acc ++ [(nm, p)] }
    go (BoundResp nm k t r) acc = acc { csBoundResps = csBoundResps acc ++ [(nm, k, t, r)] }
    go (SpecAnd s1 s2) acc      = go s2 (go s1 acc)

-- One optional remaining-step countdown per BoundResp obligation.
type MonitorState = [Maybe Int]

initMonitor :: CompiledSpec s a b -> MonitorState
initMonitor cs = replicate (length (csBoundResps cs)) Nothing

checkInitState :: CompiledSpec s a b -> s -> Maybe String
checkInitState cs s0 =
  firstFailure [ (nm, p s0) | (nm, p) <- csStateInvs cs ]
  where
    firstFailure [] = Nothing
    firstFailure ((nm, ok) : rest)
      | ok        = firstFailure rest
      | otherwise = Just ("Initial state violates '" ++ nm ++ "'")

stepMonitor
  :: CompiledSpec s a b
  -> MonitorState
  -> s
  -> a
  -> b
  -> s
  -> Either String MonitorState
stepMonitor cs mon sBefore inp out sAfter = do
  checkList
    [ (nm, p sAfter, "State invariant '" ++ nm ++ "' violated")
    | (nm, p) <- csStateInvs cs
    ]
  checkList
    [ (nm, p sBefore inp out sAfter, "Transition invariant '" ++ nm ++ "' violated")
    | (nm, p) <- csTransInvs cs
    ]
  stepTimers (csBoundResps cs) mon
  where
    checkList [] = Right ()
    checkList ((_, ok, msg) : rest)
      | ok        = checkList rest
      | otherwise = Left msg

    stepTimers [] [] = Right []
    stepTimers ((nm, k, trig, resp) : rs) (mTimer : ts) = do
      let !triggered = trig sBefore inp out sAfter
          !responded = resp sBefore inp out sAfter
      timer' <-
        if responded
          then Right Nothing
          else do
            decTimer <- case mTimer of
              Nothing -> Right Nothing
              Just remSteps
                | remSteps <= 1 ->
                    Left ("Bounded response '" ++ nm ++ "' expired without response")
                | otherwise ->
                    Right (Just (remSteps - 1))
            if triggered
              then if k <= 0
                     then Left ("Bounded response '" ++ nm ++ "' triggered with 0-step deadline and no immediate response")
                     else case decTimer of
                       Nothing -> Right (Just k)
                       Just r  -> Right (Just (min r k))
              else Right decTimer
      rest <- stepTimers rs ts
      Right (timer' : rest)
    stepTimers _ _ = Left "AFSM.Verify internal error: monitor arity mismatch"

--------------------------------------------------------------------------------
-- Verification Configuration & Counterexample Data Types
--------------------------------------------------------------------------------

-- | Exploration bounds for BFS model checking.
data CheckConfig = CheckConfig
  { ccMaxDepth  :: !Int -- ^ Maximum transition depth explored from initial state
  , ccMaxStates :: !Int -- ^ Maximum distinct @(stateKey, monitorState)@ nodes explored
  } deriving (Eq, Show)

-- | Sensible default exploration limits (depth 32, 10,000 states).
defaultCheckConfig :: CheckConfig
defaultCheckConfig = CheckConfig
  { ccMaxDepth  = 32
  , ccMaxStates = 10000
  }

-- | One concrete transition step inside a 'Counterexample'.
data VerifyStep s a b = VerifyStep
  { vsStep   :: !Int
  , vsInput  :: !a
  , vsOutput :: !b
  , vsBefore :: !s
  , vsAfter  :: !s
  } deriving (Eq, Show)

-- | Minimum-length counterexample witness proving a specification violation.
data Counterexample s a b = Counterexample
  { ceReason     :: !String
  , ceInitState  :: !s
  , ceSteps      :: ![VerifyStep s a b]
  , ceInputs     :: ![a]
  } deriving (Eq, Show)

-- | Outcome of bounded BFS model checking.
data VerifyResult s a b
  = Verified
      { vrExploredStates      :: !Int
      , vrExploredTransitions :: !Int
      }
    -- ^ Exhaustively verified all reachable states within the search bounds.
  | Violated !(Counterexample s a b)
    -- ^ Found a concrete (BFS-minimal) counterexample violating the spec.
  | Truncated
      { vrExploredStates      :: !Int
      , vrExploredTransitions :: !Int
      , vrMaxDepthReached     :: !Int
      }
    -- ^ No violation found, but the search hit 'ccMaxDepth' or 'ccMaxStates'
    -- before exhausting all reachable states.
  deriving (Eq, Show)

-- | Return 'True' iff the model checker proved the property with no violations
-- and no truncation.
isVerified :: VerifyResult s a b -> Bool
isVerified Verified{} = True
isVerified _          = False

--------------------------------------------------------------------------------
-- Bounded BFS Model Checking Engine
--------------------------------------------------------------------------------

data BFSNode m s a b = BFSNode
  { bnMachine :: !m
  , bnState   :: !s
  , bnMonitor :: !MonitorState
  , bnDepth   :: !Int
  , bnRevPath :: ![VerifyStep s a b]
  }

-- | Generic BFS model checker shared by 'checkPSM' and 'checkNamedSnapCircuit'.
bfsVerify
  :: Ord k
  => CheckConfig
  -> (m -> s)
  -> (m -> a -> (m, b))
  -> (s -> k)
  -> [a]
  -> Spec s a b
  -> m
  -> VerifyResult s a b
bfsVerify cfg extractState stepFn stateKey alphabet spec initMachine =
  let cSpec = compileSpec spec
      s0    = extractState initMachine
      mon0  = initMonitor cSpec
  in case checkInitState cSpec s0 of
       Just err ->
         Violated Counterexample
           { ceReason    = err
           , ceInitState = s0
           , ceSteps     = []
           , ceInputs    = []
           }
       Nothing ->
         let initNode = BFSNode initMachine s0 mon0 0 []
             initVisited = Set.singleton (stateKey s0, mon0)
         in loop cSpec (Seq.singleton initNode) initVisited 1 0 0 False
  where
    maxDepth  = max 0 (ccMaxDepth cfg)
    maxStates = max 1 (ccMaxStates cfg)

    loop _ Empty _ !visitedCount !transCount !deepest !wasTrunc =
      if wasTrunc
        then Truncated visitedCount transCount deepest
        else Verified visitedCount transCount
    loop cSpec (node :<| restQueue) visited !visitedCount !transCount !deepest !wasTrunc
      | bnDepth node >= maxDepth =
          loop cSpec restQueue visited visitedCount transCount (max deepest (bnDepth node)) True
      | otherwise =
          expandInputs cSpec node alphabet restQueue visited visitedCount transCount (max deepest (bnDepth node)) wasTrunc

    expandInputs cSpec _ [] queue visited !vCount !tCount !deepest !wasTrunc =
      loop cSpec queue visited vCount tCount deepest wasTrunc
    expandInputs cSpec node (inp : inps) queue visited !vCount !tCount !deepest !wasTrunc =
      let (m', out) = stepFn (bnMachine node) inp
          s'        = extractState m'
          !depth'   = bnDepth node + 1
          !stepRec  = VerifyStep
            { vsStep   = depth'
            , vsInput  = inp
            , vsOutput = out
            , vsBefore = bnState node
            , vsAfter  = s'
            }
          !path'    = stepRec : bnRevPath node
          !tCount'  = tCount + 1
      in case stepMonitor cSpec (bnMonitor node) (bnState node) inp out s' of
           Left reason ->
             let ordered = reverse path'
             in Violated Counterexample
                  { ceReason    = reason
                  , ceInitState = extractState initMachine
                  , ceSteps     = ordered
                  , ceInputs    = map vsInput ordered
                  }
           Right mon' ->
             let key = (stateKey s', mon')
             in if Set.member key visited
                  then expandInputs cSpec node inps queue visited vCount tCount' deepest wasTrunc
                  else if vCount >= maxStates
                    then expandInputs cSpec node inps queue visited vCount tCount' (max deepest depth') True
                    else
                      let !visited' = Set.insert key visited
                          !nextNode = BFSNode m' s' mon' depth' path'
                          !queue'   = queue |> nextNode
                      in expandInputs cSpec node inps queue' visited' (vCount + 1) tCount' (max deepest depth') wasTrunc

-- | Run bounded BFS model checking on a pure explicit-state 'PSM'.
--
-- For finite state spaces pass @id@ as the state projection; for large or
-- infinite state spaces pass an abstraction function @s -> k@.
checkPSM
  :: Ord k
  => CheckConfig
  -> (s -> k)
  -> [a]
  -> Spec s a b
  -> PSM Identity s a b
  -> VerifyResult s a b
checkPSM cfg = bfsVerify cfg getState stepPurePSM

-- | Deterministic, key-sorted canonical JSON serialization of a
-- 'CircuitSnapshot''s entries, safe to use as an 'Ord' deduplication key
-- across all @aeson@ versions.
canonicalSnapshotKey :: CircuitSnapshot -> BL.ByteString
canonicalSnapshotKey snap =
  Aeson.encode (canonicalizeMap (csEntries snap))
  where
    canonicalizeMap m =
      List.map (\(k, v) -> (k, canonicalizeVal v)) (Map.toAscList m)

    canonicalizeVal :: Value -> Value
    canonicalizeVal (Object km) =
      Aeson.toJSON
        [ Aeson.toJSON (Key.toString k, canonicalizeVal v)
        | (k, v) <- List.sortOn (Key.toString . fst) (KM.toList km)
        ]
    canonicalizeVal (Array arr) =
      Aeson.toJSON (map canonicalizeVal (Foldable.toList arr))
    canonicalizeVal v = v

-- | Run bounded BFS model checking directly on a 'SnapCircuit', writing
-- specifications over named 'CircuitSnapshot's!
checkNamedSnapCircuit
  :: CheckConfig
  -> [a]
  -> Spec CircuitSnapshot a b
  -> SnapCircuit Identity a b
  -> VerifyResult CircuitSnapshot a b
checkNamedSnapCircuit cfg alphabet spec circuit =
  let compiled = compileCompactNamedSnapCircuit circuit
  in bfsVerify cfg checkpointNamedSnapshot stepPureNamedSnapPSM canonicalSnapshotKey alphabet spec compiled

--------------------------------------------------------------------------------
-- Trace Evaluation (for QuickCheck & Unbounded State Spaces)
--------------------------------------------------------------------------------

-- | Evaluate a single concrete input trace against a 'Spec' on a pure 'PSM',
-- returning @Left counterexample@ on the first step that violates the spec.
--
-- Pair directly with QuickCheck in test suites to verify unbounded or
-- continuous state spaces without adding a @QuickCheck@ dependency to the core
-- library.
checkTraceAgainstSpec
  :: Spec s a b
  -> PSM Identity s a b
  -> [a]
  -> Either (Counterexample s a b) [b]
checkTraceAgainstSpec spec psm0 inputs =
  let cSpec = compileSpec spec
      s0    = getState psm0
      mon0  = initMonitor cSpec
  in case checkInitState cSpec s0 of
       Just reason ->
         Left Counterexample
           { ceReason    = reason
           , ceInitState = s0
           , ceSteps     = []
           , ceInputs    = []
           }
       Nothing -> go cSpec psm0 mon0 0 inputs [] []
  where
    go _ _ _ _ [] _ outs = Right (reverse outs)
    go cSpec psm mon !stepIdx (x : xs) revSteps outs =
      let sBefore   = getState psm
          (psm', y) = stepPurePSM psm x
          sAfter    = getState psm'
          !stepIdx' = stepIdx + 1
          !vStep    = VerifyStep stepIdx' x y sBefore sAfter
          !steps'   = vStep : revSteps
      in case stepMonitor cSpec mon sBefore x y sAfter of
           Left reason ->
             let ordered = reverse steps'
             in Left Counterexample
                  { ceReason    = reason
                  , ceInitState = getState psm0
                  , ceSteps     = ordered
                  , ceInputs    = map vsInput ordered
                  }
           Right mon' -> go cSpec psm' mon' stepIdx' xs steps' (y : outs)

--------------------------------------------------------------------------------
-- Counterexample Diagnostics (Mermaid & AFSM.Trace Bridge)
--------------------------------------------------------------------------------

sanitizeMermaid :: String -> String
sanitizeMermaid = concatMap esc
  where
    esc '"'  = "'"
    esc '\n' = " "
    esc c    = [c]

-- | Render a 'Counterexample' over 'CircuitSnapshot's as a Mermaid
-- @flowchart TD@ diagnostic trace highlighting each transition and the failing
-- invariant.
renderCounterexampleMermaid
  :: (Show a, Show b)
  => Counterexample CircuitSnapshot a b
  -> String
renderCounterexampleMermaid ce =
  unlines (header ++ stepLines ++ [failNode, failEdge])
  where
    header =
      [ "flowchart TD"
      , "  s0[\"Step 0 (init)\"]"
      ]
    stepLines = concatMap formatStep (ceSteps ce)
    formatStep vs =
      let prevId = "s" ++ show (vsStep vs - 1)
          curId  = "s" ++ show (vsStep vs)
          chgs   = changedKeys (diffSnapshots (vsBefore vs) (vsAfter vs))
          chgTxt = if null chgs then "no state change" else "changed: " ++ List.intercalate ", " chgs
          lbl    = "Step " ++ show (vsStep vs) ++ " (" ++ chgTxt ++ ")"
          edgeL  = "in=" ++ show (vsInput vs) ++ " / out=" ++ show (vsOutput vs)
      in [ "  " ++ curId ++ "[\"" ++ sanitizeMermaid lbl ++ "\"]"
         , "  " ++ prevId ++ " -->|\"" ++ sanitizeMermaid edgeL ++ "\"| " ++ curId
         ]
    lastId   = "s" ++ show (length (ceSteps ce))
    failNode = "  violation([\"VIOLATION: " ++ sanitizeMermaid (ceReason ce) ++ "\"])"
    failEdge = "  " ++ lastId ++ " -.-> violation"

-- | Convert a 'Counterexample' over 'CircuitSnapshot's directly into a
-- 'CircuitTrace' whose failing step is annotated with the violation reason,
-- ready to be opened in the offline interactive debugger ("AFSM.Debug.HTML").
counterexampleToTrace
  :: (ToJSON a, ToJSON b)
  => String
  -> Counterexample CircuitSnapshot a b
  -> CircuitTrace
counterexampleToTrace title ce =
  let baseSnap = ceInitState ce
      total    = length (ceSteps ce)
      frames   = map (mkFrame total) (ceSteps ce)
      branch   = BranchTrace
        { btName         = "counterexample"
        , btParent       = Nothing
        , btBaseStep     = 0
        , btBaseSnapshot = baseSnap
        , btFrames       = frames
        , btNote         = Just ("VIOLATION: " ++ ceReason ce)
        }
  in CircuitTrace
       { ctTitle         = title
       , ctSchemaHash    = csSchemaHash baseSnap
       , ctComponentKeys = Map.keys (csEntries baseSnap)
       , ctBranches      = [branch]
       }
  where
    mkFrame total vs =
      let delta = diffSnapshots (vsBefore vs) (vsAfter vs)
          mNote = if vsStep vs == total then Just ("VIOLATION: " ++ ceReason ce) else Nothing
      in TraceFrame
           { tfStep        = vsStep vs
           , tfInput       = Aeson.toJSON (vsInput vs)
           , tfOutput      = Aeson.toJSON (vsOutput vs)
           , tfDelta       = delta
           , tfChangedKeys = changedKeys delta
           , tfNote        = mNote
           }
