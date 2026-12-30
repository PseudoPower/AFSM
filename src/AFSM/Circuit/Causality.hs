{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Circuit.Causality
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (GADTs, BangPatterns)
--
-- Static causality analysis for 'CircuitF' feedback loops using abstract
-- interpretation over a tropical (min-plus) port-dependency semiring.
--
-- === Why This Matters
--
-- In standard Haskell 'Control.Arrow.ArrowLoop', forgetting a 1-step delay
-- register inside a @loop@ / @rec@ block compiles cleanly and deadlocks at
-- runtime with @<<loop>>@. Because 'CircuitF' reifies the wiring topology as
-- an inspectable GADT and distinguishes strictly causal Moore registers
-- ('CMoore', 'mooreSnapComponent', 'snapDelayCircuit') from instantaneous
-- Mealy primitives ('CPrim'), AFSM can prove feedback loops well-founded
-- /before/ stepping the circuit.
--
-- === Tropical Port-Dependency Semiring
--
-- Delays form the ordered semiring @'Instant' < 'Delayed' < 'Independent'@:
--
-- * Parallel paths take the shortest path ('parDelay' = @min@).
-- * Sequential paths accumulate delay ('seqDelay' = @+@ with 'Independent'
--   as absorbing @+∞@).
--
-- Pair-shaped combinators ('CFirst', 'CSecond', 'CPar', 'CFanout', 'CWire')
-- propagate exact 2×2 'WireMatrix' / fanout / projection summaries, allowing
-- patterns like:
--
-- @
-- namedLoop "acc" (second (snapDelayCircuit "reg" 0) >>> namedArr "sum" (\\(x, prev) -> let s = x + prev in (s, s)))
-- @
--
-- to be statically proved causal even though the pure lambda inside 'CArr' is
-- opaque to Haskell.
-----------------------------------------------------------------------------

module AFSM.Circuit.Causality
  ( -- * Tropical Delay Semiring & Port Dependencies
    Delay(..)
  , parDelay
  , seqDelay
  , WireMatrix(..)
  , mulWireMatrix
  , PortDep(..)
  , minPortDelay

    -- * Static Causality Analysis
  , CausalityIssue(..)
  , CausalityReport(..)
  , analyzeCausality
  , isCausal

    -- * Causality-Checked Compilation
  , compileCausalCircuitF
  , compileCausalSnapCircuit
  ) where

import Control.Arrow (ArrowChoice, ArrowLoop)
import Control.Monad.Fix (MonadFix)

import AFSM.Circuit

--------------------------------------------------------------------------------
-- Tropical (Min-Plus) Delay Semiring
--------------------------------------------------------------------------------

-- | Abstract minimum tick delay along a signal path.
--
-- Ordered from most dangerous (zero delay) to disconnected:
-- @'Instant' < 'Delayed' < 'Independent'@.
data Delay
  = Instant     -- ^ 0-tick combinational dependency (output depends on current input)
  | Delayed     -- ^ >= 1-tick strictly causal dependency (broken by a Moore register)
  | Independent -- ^ No dataflow path between the two ports (@+∞@)
  deriving (Eq, Ord, Show)

-- | Semiring addition (@⊕@): parallel paths take the minimum delay.
parDelay :: Delay -> Delay -> Delay
parDelay = min
{-# INLINE parDelay #-}

-- | Semiring multiplication (@⊗@): sequential paths sum delays with
-- 'Independent' acting as absorbing @+∞@.
seqDelay :: Delay -> Delay -> Delay
seqDelay Independent _ = Independent
seqDelay _ Independent = Independent
seqDelay Instant d     = d
seqDelay Delayed _     = Delayed
{-# INLINE seqDelay #-}

-- | 2×2 port-to-port delay matrix for a pair-shaped circuit @(in1, in2) -> (out1, out2)@.
data WireMatrix = WireMatrix
  { wmAA :: !Delay -- ^ @in1 -> out1@
  , wmAC :: !Delay -- ^ @in2 -> out1@
  , wmCA :: !Delay -- ^ @in1 -> out2@
  , wmCC :: !Delay -- ^ @in2 -> out2@ (checked by 'CLoop' for feedback safety)
  } deriving (Eq, Show)

-- | Matrix multiplication @m2 ⊗ m1@ in the tropical semiring, representing
-- sequential composition @c1 >>> c2@ where @m1@ is @c1@ and @m2@ is @c2@.
mulWireMatrix :: WireMatrix -> WireMatrix -> WireMatrix
mulWireMatrix m2 m1 = WireMatrix
  { wmAA = parDelay (seqDelay (wmAA m1) (wmAA m2)) (seqDelay (wmCA m1) (wmAC m2))
  , wmAC = parDelay (seqDelay (wmAC m1) (wmAA m2)) (seqDelay (wmCC m1) (wmAC m2))
  , wmCA = parDelay (seqDelay (wmAA m1) (wmCA m2)) (seqDelay (wmCA m1) (wmCC m2))
  , wmCC = parDelay (seqDelay (wmAC m1) (wmCA m2)) (seqDelay (wmCC m1) (wmCC m2))
  }

-- | Shape-tagged abstract port dependency summary for a 'CircuitF' node.
data PortDep
  = DId                   -- ^ Exact identity morphism
  | DScalar !Delay        -- ^ Uniform minimum delay from every input to every output
  | DPair   !WireMatrix   -- ^ Pair-to-pair @(in1, in2) -> (out1, out2)@ matrix
  | DFan    !Delay !Delay -- ^ 1-to-2 fanout @in -> (out1, out2)@
  | DProj   !Delay !Delay -- ^ 2-to-1 projection @(in1, in2) -> out@
  deriving (Eq, Show)

-- | Conservative scalar lower bound across all input-to-output paths of a
-- 'PortDep'.
minPortDelay :: PortDep -> Delay
minPortDelay DId                        = Instant
minPortDelay (DScalar d)                = d
minPortDelay (DPair (WireMatrix a b c d)) = parDelay (parDelay a b) (parDelay c d)
minPortDelay (DFan d1 d2)               = parDelay d1 d2
minPortDelay (DProj d1 d2)              = parDelay d1 d2

-- | Sequential composition of abstract port dependencies (@c1 >>> c2@),
-- preserving soundness across every shape combination.
seqPortDep :: PortDep -> PortDep -> PortDep
seqPortDep DId p2 = p2
seqPortDep p1 DId = p1
seqPortDep (DScalar d1) (DScalar d2) =
  DScalar (seqDelay d1 d2)
seqPortDep (DScalar d1) (DPair m2) =
  DFan
    (seqDelay d1 (parDelay (wmAA m2) (wmAC m2)))
    (seqDelay d1 (parDelay (wmCA m2) (wmCC m2)))
seqPortDep (DScalar d1) (DFan f1 f2) =
  DFan (seqDelay d1 f1) (seqDelay d1 f2)
seqPortDep (DScalar d1) (DProj p1 p2) =
  DScalar (seqDelay d1 (parDelay p1 p2))
seqPortDep (DPair m1) (DScalar d2) =
  DProj
    (seqDelay (parDelay (wmAA m1) (wmCA m1)) d2)
    (seqDelay (parDelay (wmAC m1) (wmCC m1)) d2)
seqPortDep (DPair m1) (DPair m2) =
  DPair (mulWireMatrix m2 m1)
seqPortDep (DPair m1) (DFan f1 f2) =
  let d1 = parDelay (wmAA m1) (wmCA m1)
      d2 = parDelay (wmAC m1) (wmCC m1)
  in DPair (WireMatrix (seqDelay d1 f1) (seqDelay d2 f1) (seqDelay d1 f2) (seqDelay d2 f2))
seqPortDep (DPair m1) (DProj p1 p2) =
  DProj
    (parDelay (seqDelay (wmAA m1) p1) (seqDelay (wmCA m1) p2))
    (parDelay (seqDelay (wmAC m1) p1) (seqDelay (wmCC m1) p2))
seqPortDep (DFan f1 f2) (DScalar d2) =
  DScalar (seqDelay (parDelay f1 f2) d2)
seqPortDep (DFan f1 f2) (DPair m2) =
  DFan
    (parDelay (seqDelay f1 (wmAA m2)) (seqDelay f2 (wmAC m2)))
    (parDelay (seqDelay f1 (wmCA m2)) (seqDelay f2 (wmCC m2)))
seqPortDep (DFan f1 f2) (DFan g1 g2) =
  let d = parDelay f1 f2
  in DFan (seqDelay d g1) (seqDelay d g2)
seqPortDep (DFan f1 f2) (DProj p1 p2) =
  DScalar (parDelay (seqDelay f1 p1) (seqDelay f2 p2))
seqPortDep (DProj p1 p2) (DScalar d2) =
  DProj (seqDelay p1 d2) (seqDelay p2 d2)
seqPortDep (DProj p1 p2) (DPair m2) =
  let out1 = parDelay (wmAA m2) (wmAC m2)
      out2 = parDelay (wmCA m2) (wmCC m2)
  in DPair (WireMatrix (seqDelay p1 out1) (seqDelay p2 out1) (seqDelay p1 out2) (seqDelay p2 out2))
seqPortDep (DProj p1 p2) (DFan f1 f2) =
  DPair (WireMatrix (seqDelay p1 f1) (seqDelay p2 f1) (seqDelay p1 f2) (seqDelay p2 f2))
seqPortDep (DProj p1 p2) (DProj q1 q2) =
  let q = parDelay q1 q2
  in DProj (seqDelay p1 q) (seqDelay p2 q)

-- | Extract the conservative feedback-path delay @c_in -> c_out@ from a loop
-- body's 'PortDep'.
feedbackPathDelay :: PortDep -> Delay
feedbackPathDelay DId          = Instant
feedbackPathDelay (DScalar d)  = d
feedbackPathDelay (DPair m)    = wmCC m
feedbackPathDelay (DFan _ d2)  = d2
feedbackPathDelay (DProj _ d2) = d2

-- | Compute the external @a -> b@ dependency after closing a feedback loop on
-- wire 2.
closeLoopDep :: PortDep -> PortDep
closeLoopDep DId          = DScalar Instant
closeLoopDep (DScalar d)  = DScalar d
closeLoopDep (DPair m)    = DScalar (parDelay (wmAA m) (seqDelay (wmCA m) (wmAC m)))
closeLoopDep (DFan f1 _)  = DScalar f1
closeLoopDep (DProj p1 _) = DScalar p1

wireOpDep :: WireOp a b -> PortDep
wireOpDep WSwap   = DPair (WireMatrix Independent Instant Instant Independent)
wireOpDep WDup    = DFan Instant Instant
wireOpDep WFst    = DProj Instant Independent
wireOpDep WSnd    = DProj Independent Instant
wireOpDep WAssocL = DScalar Instant
wireOpDep WAssocR = DScalar Instant

--------------------------------------------------------------------------------
-- Static Causality Diagnostics & Report
--------------------------------------------------------------------------------

-- | A static causality violation detected on a 'CLoop' feedback boundary.
data CausalityIssue = CausalityIssue
  { ciLoopName      :: !String
    -- ^ Label of the offending 'CLoop' node.
  , ciFeedbackDelay :: !Delay
    -- ^ Computed conservative delay on the feedback wire (@'Instant'@ means unsafe).
  , ciHasOpaqueArr  :: !Bool
    -- ^ 'True' if an opaque 'CArr' inside the loop body may have caused a
    -- conservative over-approximation (consider inserting 'CWire' or placing
    -- a 'CMoore' register directly on the feedback wire).
  , ciMessage       :: !String
    -- ^ Human-readable diagnostic explanation.
  } deriving (Eq, Show)

-- | Complete static causality analysis report for a 'CircuitF'.
data CausalityReport = CausalityReport
  { crSafe     :: !Bool
    -- ^ 'True' iff every 'CLoop' in the circuit is statically proved strictly causal.
  , crPortDep  :: !PortDep
    -- ^ Inferred top-level port dependency summary of the circuit.
  , crMinDelay :: !Delay
    -- ^ Conservative scalar minimum delay of the circuit.
  , crIssues   :: ![CausalityIssue]
    -- ^ All causality issues discovered across all nested feedback loops.
  } deriving (Eq, Show)

data AnalysisRes = AnalysisRes
  { arDep       :: !PortDep
  , arHasOpaque :: !Bool
  , arIssues    :: ![CausalityIssue]
  }

analyzeNode :: CircuitF f a b -> AnalysisRes
analyzeNode CId =
  AnalysisRes DId False []
analyzeNode (CArr _ _) =
  AnalysisRes (DScalar Instant) True []
analyzeNode (CWire op) =
  AnalysisRes (wireOpDep op) False []
analyzeNode (CPrim _ _) =
  AnalysisRes (DScalar Instant) False []
analyzeNode (CMoore _ _) =
  AnalysisRes (DScalar Delayed) False []
analyzeNode (CSeq c1 c2) =
  let r1 = analyzeNode c1
      r2 = analyzeNode c2
  in AnalysisRes
       { arDep       = seqPortDep (arDep r1) (arDep r2)
       , arHasOpaque = arHasOpaque r1 || arHasOpaque r2
       , arIssues    = arIssues r1 ++ arIssues r2
       }
analyzeNode (CFirst c) =
  let r = analyzeNode c
      d = minPortDelay (arDep r)
  in AnalysisRes
       { arDep       = DPair (WireMatrix d Independent Independent Instant)
       , arHasOpaque = arHasOpaque r
       , arIssues    = arIssues r
       }
analyzeNode (CSecond c) =
  let r = analyzeNode c
      d = minPortDelay (arDep r)
  in AnalysisRes
       { arDep       = DPair (WireMatrix Instant Independent Independent d)
       , arHasOpaque = arHasOpaque r
       , arIssues    = arIssues r
       }
analyzeNode (CPar c1 c2) =
  let r1 = analyzeNode c1
      r2 = analyzeNode c2
  in AnalysisRes
       { arDep       = DPair (WireMatrix (minPortDelay (arDep r1)) Independent Independent (minPortDelay (arDep r2)))
       , arHasOpaque = arHasOpaque r1 || arHasOpaque r2
       , arIssues    = arIssues r1 ++ arIssues r2
       }
analyzeNode (CFanout c1 c2) =
  let r1 = analyzeNode c1
      r2 = analyzeNode c2
  in AnalysisRes
       { arDep       = DFan (minPortDelay (arDep r1)) (minPortDelay (arDep r2))
       , arHasOpaque = arHasOpaque r1 || arHasOpaque r2
       , arIssues    = arIssues r1 ++ arIssues r2
       }
analyzeNode (CLeft c) =
  let r = analyzeNode c
  in AnalysisRes
       { arDep       = DScalar (parDelay (minPortDelay (arDep r)) Instant)
       , arHasOpaque = arHasOpaque r
       , arIssues    = arIssues r
       }
analyzeNode (CRight c) =
  let r = analyzeNode c
  in AnalysisRes
       { arDep       = DScalar (parDelay Instant (minPortDelay (arDep r)))
       , arHasOpaque = arHasOpaque r
       , arIssues    = arIssues r
       }
analyzeNode (CChoice c1 c2) =
  let r1 = analyzeNode c1
      r2 = analyzeNode c2
  in AnalysisRes
       { arDep       = DScalar (parDelay (minPortDelay (arDep r1)) (minPortDelay (arDep r2)))
       , arHasOpaque = arHasOpaque r1 || arHasOpaque r2
       , arIssues    = arIssues r1 ++ arIssues r2
       }
analyzeNode (CFanin c1 c2) =
  let r1 = analyzeNode c1
      r2 = analyzeNode c2
  in AnalysisRes
       { arDep       = DScalar (parDelay (minPortDelay (arDep r1)) (minPortDelay (arDep r2)))
       , arHasOpaque = arHasOpaque r1 || arHasOpaque r2
       , arIssues    = arIssues r1 ++ arIssues r2
       }
analyzeNode (CLoop name body) =
  let r       = analyzeNode body
      fbDelay = feedbackPathDelay (arDep r)
      loopIssues =
        if fbDelay >= Delayed
          then []
          else
            [ CausalityIssue
                { ciLoopName      = name
                , ciFeedbackDelay = fbDelay
                , ciHasOpaqueArr  = arHasOpaque r
                , ciMessage       =
                    "Feedback loop '" ++ name ++ "' is not statically proved strictly causal "
                      ++ "(feedback delay = " ++ show fbDelay ++ "). "
                      ++ if arHasOpaque r
                           then "Insert a Moore/delay component (snapDelayCircuit / mooreSnapComponent) directly on the feedback wire or replace opaque tuple-shuffling CArr nodes with CWire combinators."
                           else "Insert a Moore/delay component (snapDelayCircuit / mooreSnapComponent) on the feedback wire to prevent runtime <<loop>> deadlocks."
                }
            ]
  in AnalysisRes
       { arDep       = closeLoopDep (arDep r)
       , arHasOpaque = arHasOpaque r
       , arIssues    = arIssues r ++ loopIssues
       }

-- | Run static tropical-semiring causality analysis on a 'CircuitF' AST.
analyzeCausality :: CircuitF f a b -> CausalityReport
analyzeCausality circuit =
  let res = analyzeNode circuit
  in CausalityReport
       { crSafe     = null (arIssues res)
       , crPortDep  = arDep res
       , crMinDelay = minPortDelay (arDep res)
       , crIssues   = arIssues res
       }

-- | Quick predicate returning 'True' iff all feedback loops in the circuit are
-- statically proved strictly causal.
isCausal :: CircuitF f a b -> Bool
isCausal = crSafe . analyzeCausality

--------------------------------------------------------------------------------
-- Causality-Checked Compilation
--------------------------------------------------------------------------------

-- | Verify static causality before compiling a 'CircuitF' into any target
-- 'ArrowChoice'/'ArrowLoop'.
compileCausalCircuitF
  :: (ArrowChoice f, ArrowLoop f)
  => CircuitF f a b
  -> Either [CausalityIssue] (f a b)
compileCausalCircuitF circuit =
  case crIssues (analyzeCausality circuit) of
    []     -> Right (compileCircuitF circuit)
    issues -> Left issues

-- | Verify static causality before compiling a 'SnapCircuit' into a
-- 'NamedSnapPSM'.
compileCausalSnapCircuit
  :: MonadFix m
  => SnapCircuit m a b
  -> Either [CausalityIssue] (NamedSnapPSM m a b)
compileCausalSnapCircuit circuit =
  case crIssues (analyzeCausality circuit) of
    []     -> Right (compileCompactNamedSnapCircuit circuit)
    issues -> Left issues
