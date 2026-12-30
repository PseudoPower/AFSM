-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (GHC extensions)
--
-- Modernized umbrella API for AFSM v0.4 (/Arrowized Functional State Machines/):
--
-- * "AFSM.Para": Closure-free parameterized monadic Mealy machines ('PSM')
--   forming a @Para@ bicategory with explicit-state mode switching ('modePSM',
--   'switchPSM', 'dSwitchPSM', 'rSwitchPSM') and optional 'TimedPSM'.
-- * "AFSM.Para.Arrow" (opt-in, not re-exported here to avoid clashing with
--   "Control.Arrow"): Standard 3-character arrow operators ('>>>', '<<<',
--   '***', '&&&', '+++', '|||', '^>>', '>>^') overloaded for explicit-state
--   'PSM' and legacy 'Control.AFSM.CoreType.SM' machines via 'ParaCategory',
--   'ParaArrow', 'ParaArrowChoice', and 'ParaArrowLoop'.
-- * "AFSM.Snapshot": Direct JSON/Binary state serialization, fast existential
--   'SomePSM' arrows, whole-network JSON-serializable 'SnapPSM' @proc@ arrows,
--   and 'TimeTravel' counterfactual branch replay.
-- * "AFSM.Circuit": Typed GADT circuit reification ('Circuit', 'SnapCircuit'),
--   named schema-hashed 'NamedSnapPSM' checkpoints, transparent wiring ('CWire'),
--   Moore registers ('CMoore'), netlist extraction, and Mermaid / Graphviz DOT /
--   ASCII rendering.
-- * "AFSM.Circuit.Causality": Static tropical-semiring causality verification
--   proving feedback loops free of @<<loop>>@ combinational cycles before runtime.
-- * "AFSM.Circuit.Optimize": Schema-preserving pure arrow fusion, identity
--   elimination, and compact zero-unit-state compilation ('compileVerifiedCircuit').
-- * "AFSM.Verify": Bounded BFS formal model checking with product monitor
--   automata ('always', 'stateInvariant', 'never', 'eventuallyWithin') and
--   minimal-length counterexample export to Mermaid and 'CircuitTrace'.
-- * "AFSM.Migrate": Invertible component-level 'SnapshotDiff' and composable
--   atomic schema hot upgrades ('MigrationPlan', 'migrateAndRestoreNamed').
-- * "AFSM.Durable": Crash-safe atomic base checkpoints, JSONL delta WAL with
--   torn-tail recovery, idempotent compaction, and automatic startup migration.
-- * "AFSM.Trace": Delta-compressed circuit execution recording and branching
--   counterfactual timeline trees ('CircuitRecorder', 'forkRecorderBranch').
-- * "AFSM.Debug.HTML": Zero-dependency offline single-file interactive SVG
--   time-travel circuit debugger ('renderDebugHTML', 'writeDebugHTML').
-- * "AFSM.Concurrent": Backpressured 'BoundedChan', multi-rate 'LatestVar',
--   burst-folding 'AccumChan', and structured 'StageHandle' pipelines.
-- * "AFSM.Circuit.Concurrent": Single-source 'StagedCircuit' concurrent
--   partitioning with atomic diamond alignment and Chandy-Lamport Epoch Barrier
--   consistent global snapshots ('triggerBarrierCheckpoint').
-- * "AFSM.Compat": Zero-friction bidirectional bridges with 2016 @Control.AFSM@
--   and @Data.AFSM@.
-----------------------------------------------------------------------------

module AFSM
  ( module AFSM.Para
  , module AFSM.Snapshot
  , module AFSM.Circuit
  , module AFSM.Circuit.Causality
  , module AFSM.Circuit.Optimize
  , module AFSM.Circuit.Concurrent
  , module AFSM.Verify
  , module AFSM.Migrate
  , module AFSM.Durable
  , module AFSM.Trace
  , module AFSM.Debug.HTML
  , module AFSM.Concurrent
  , module AFSM.Compat
  ) where

import AFSM.Circuit
import AFSM.Circuit.Causality
import AFSM.Circuit.Concurrent
import AFSM.Circuit.Optimize
import AFSM.Compat
import AFSM.Concurrent
import AFSM.Debug.HTML
import AFSM.Durable
import AFSM.Migrate
import AFSM.Para
import AFSM.Snapshot
import AFSM.Trace
import AFSM.Verify
