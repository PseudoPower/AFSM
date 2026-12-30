{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Circuit.Optimize
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (GADTs, BangPatterns)
--
-- Semantics- and schema-preserving optimization passes for 'CircuitF' ASTs,
-- paired with compact unit-state-free compilation into 'NamedSnapPSM'.
--
-- === Invariants Guaranteed by Every Pass
--
-- 1. __Observational equivalence__: Optimized circuits produce identical
--    outputs and component states on every input stream (including lazy
--    feedback tuples inside 'CLoop').
-- 2. __Schema hash preservation__: @'circuitSchemaHash' ('optimizeCircuit' c) == 'circuitSchemaHash' c@
--    and @'componentKeys' ('optimizeCircuit' c) == 'componentKeys' c@.
--    Existing checkpoints remain 100% compatible across optimization!
-- 3. __Recommended pipeline order__: Run 'AFSM.Circuit.Causality.analyzeCausality'
--    /before/ optimization (automated by 'compileVerifiedCircuit'), then
--    optimize and lower via 'compileCompactNamedSnapCircuit'.
-----------------------------------------------------------------------------

module AFSM.Circuit.Optimize
  ( -- * Optimization Metrics & AST Rewriting
    OptStats(..)
  , optimizeCircuit
  , optimizeCircuitWithStats

    -- * Optimized & Verified Compilation Pipelines
  , compileOptimizedNamedSnapCircuit
  , compileVerifiedCircuit
  ) where

import Control.Monad.Fix (MonadFix)
import Control.Monad.Trans.State.Strict (State, modify', runState)

import AFSM.Circuit
import AFSM.Circuit.Causality (CausalityIssue, analyzeCausality, crIssues)

--------------------------------------------------------------------------------
-- Optimization Metrics
--------------------------------------------------------------------------------

-- | Summary of rewrites performed by 'optimizeCircuitWithStats'.
data OptStats = OptStats
  { osEliminatedIds          :: !Int
  , osFusedPureArrows        :: !Int
  , osLoweredPureCombinators :: !Int
  , osBeforeStats            :: !CircuitStats
  , osAfterStats             :: !CircuitStats
  } deriving (Eq, Show)

data OptCounters = OptCounters
  { ocIds   :: !Int
  , ocFused :: !Int
  , ocLower :: !Int
  }

bumpIds :: State OptCounters ()
bumpIds = modify' $ \c -> c { ocIds = ocIds c + 1 }

bumpFused :: State OptCounters ()
bumpFused = modify' $ \c -> c { ocFused = ocFused c + 1 }

bumpLower :: State OptCounters ()
bumpLower = modify' $ \c -> c { ocLower = ocLower c + 1 }

--------------------------------------------------------------------------------
-- Feedback-Safe Pure Pair Helpers
--------------------------------------------------------------------------------

lazyFirstO :: (a -> b) -> (a, c) -> (b, c)
lazyFirstO f ~(a, c) = (f a, c)
{-# INLINE lazyFirstO #-}

lazySecondO :: (a -> b) -> (c, a) -> (c, b)
lazySecondO f ~(c, a) = (c, f a)
{-# INLINE lazySecondO #-}

lazyParO :: (a -> b) -> (c -> d) -> (a, c) -> (b, d)
lazyParO f g ~(a, c) = (f a, g c)
{-# INLINE lazyParO #-}

--------------------------------------------------------------------------------
-- Schema-Preserving AST Optimization Pass
--------------------------------------------------------------------------------

-- | Bottom-up AST rewrite pass fusing pure arrows, eliminating redundant
-- identities, and lowering pure product/fanout combinators while strictly
-- preserving branch/loop schema structure and 'circuitSchemaHash'.
optNode :: CircuitF f a b -> State OptCounters (CircuitF f a b)
optNode CId             = pure CId
optNode n@(CArr _ _)    = pure n
optNode n@(CWire _)     = pure n
optNode n@(CPrim _ _)   = pure n
optNode n@(CMoore _ _)  = pure n
optNode (CSeq c1 c2)    = do
  o1 <- optNode c1
  o2 <- optNode c2
  optSeq o1 o2
optNode (CFirst c) = do
  o <- optNode c
  case o of
    CId        -> bumpIds >> pure CId
    CArr l f   -> bumpLower >> pure (CArr ("first " ++ l) (lazyFirstO f))
    _          -> pure (CFirst o)
optNode (CSecond c) = do
  o <- optNode c
  case o of
    CId        -> bumpIds >> pure CId
    CArr l f   -> bumpLower >> pure (CArr ("second " ++ l) (lazySecondO f))
    _          -> pure (CSecond o)
optNode (CPar c1 c2) = do
  o1 <- optNode c1
  o2 <- optNode c2
  case (o1, o2) of
    (CId, CId)             -> bumpIds >> pure CId
    (CArr l1 f, CArr l2 g) -> bumpLower >> pure (CArr (l1 ++ " *** " ++ l2) (lazyParO f g))
    (CArr l1 f, CId)       -> bumpLower >> pure (CArr ("first " ++ l1) (lazyFirstO f))
    (CId, CArr l2 g)       -> bumpLower >> pure (CArr ("second " ++ l2) (lazySecondO g))
    _                      -> pure (CPar o1 o2)
optNode (CFanout c1 c2) = do
  o1 <- optNode c1
  o2 <- optNode c2
  case (o1, o2) of
    (CArr l1 f, CArr l2 g) -> bumpLower >> pure (CArr (l1 ++ " &&& " ++ l2) (\a -> (f a, g a)))
    (CId, CArr l2 g)       -> bumpLower >> pure (CArr ("id &&& " ++ l2) (\a -> (a, g a)))
    (CArr l1 f, CId)       -> bumpLower >> pure (CArr (l1 ++ " &&& id") (\a -> (f a, a)))
    (CId, CId)             -> bumpLower >> pure (CArr "dup" (\a -> (a, a)))
    _                      -> pure (CFanout o1 o2)
-- Choice and Loop wrappers are always schema-significant in circuitSchemaHash,
-- so we optimize strictly inside their bodies without stripping the wrapper.
optNode (CLeft c)       = CLeft <$> optNode c
optNode (CRight c)      = CRight <$> optNode c
optNode (CChoice c1 c2) = CChoice <$> optNode c1 <*> optNode c2
optNode (CFanin c1 c2)  = CFanin <$> optNode c1 <*> optNode c2
optNode (CLoop nm body) = CLoop nm <$> optNode body

optSeq :: CircuitF f a b -> CircuitF f b c -> State OptCounters (CircuitF f a c)
optSeq CId o2 = bumpIds >> pure o2
optSeq o1 CId = bumpIds >> pure o1
optSeq (CArr l1 f) (CArr l2 g) = do
  bumpFused
  pure (CArr (l1 ++ " >>> " ++ l2) (g . f))
optSeq (CSeq a (CArr l1 f)) (CArr l2 g) = do
  bumpFused
  pure (CSeq a (CArr (l1 ++ " >>> " ++ l2) (g . f)))
optSeq (CArr l1 f) (CSeq (CArr l2 g) b) = do
  bumpFused
  pure (CSeq (CArr (l1 ++ " >>> " ++ l2) (g . f)) b)
optSeq o1 o2 =
  pure (CSeq o1 o2)

-- | Optimize a 'CircuitF' AST while preserving exact semantics,
-- 'circuitSchemaHash', and 'componentKeys'.
optimizeCircuit :: CircuitF f a b -> CircuitF f a b
optimizeCircuit = fst . optimizeCircuitWithStats

-- | Optimize a 'CircuitF' AST and return detailed rewrite statistics.
optimizeCircuitWithStats :: CircuitF f a b -> (CircuitF f a b, OptStats)
optimizeCircuitWithStats circuit =
  let before = circuitStats circuit
      (optC, counters) = runState (optNode circuit) (OptCounters 0 0 0)
      after = circuitStats optC
      stats = OptStats
        { osEliminatedIds          = ocIds counters
        , osFusedPureArrows        = ocFused counters
        , osLoweredPureCombinators = ocLower counters
        , osBeforeStats            = before
        , osAfterStats             = after
        }
  in (optC, stats)

--------------------------------------------------------------------------------
-- Optimized & Verified Compilation Pipelines
--------------------------------------------------------------------------------

-- | Optimize a 'SnapCircuit' AST and compile it into a compact 'NamedSnapPSM'
-- with zero @()@ state-tuple overhead for pure subgraphs.
compileOptimizedNamedSnapCircuit :: MonadFix m => SnapCircuit m a b -> NamedSnapPSM m a b
compileOptimizedNamedSnapCircuit = compileCompactNamedSnapCircuit . optimizeCircuit
{-# INLINABLE compileOptimizedNamedSnapCircuit #-}

-- | Full compiler pipeline:
--
-- 1. Run 'analyzeCausality' on the original AST (preserving transparent 'CWire'
--    information) and reject any non-causal 'CLoop'.
-- 2. Apply 'optimizeCircuit' (pure fusion + identity/combinator elimination).
-- 3. Compile via 'compileCompactNamedSnapCircuit' (unit-state elimination).
compileVerifiedCircuit
  :: MonadFix m
  => SnapCircuit m a b
  -> Either [CausalityIssue] (NamedSnapPSM m a b)
compileVerifiedCircuit circuit =
  case crIssues (analyzeCausality circuit) of
    []     -> Right (compileOptimizedNamedSnapCircuit circuit)
    issues -> Left issues
{-# INLINABLE compileVerifiedCircuit #-}
