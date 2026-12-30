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
-- Modernized umbrella API for AFSM v0.5 (/Arrowized Functional State Machines/):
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
-- * "AFSM.Effect": Pure Outbox effect protocol ('EffectIntent', 'KernelEvent'),
--   crash-safe idempotent 'EffectJournal', and 2-phase 'DurableEffectRunner'
--   with crash reconciliation ('ehReconcile').
-- * "AFSM.DST": Seeded deterministic simulation testing ('SimRng', 'FaultConfig',
--   'runDST', 'fuzzDST') with latency/drop/duplicate/crash injection and direct
--   'CircuitTrace' export.
-- * "AFSM.Rollback": GGPO-style speculative rollback netcode ('RollbackEngine')
--   with out-of-order confirmation and confirmed-frame 'IrreversibleEffect'
--   commit fences.
-- * "AFSM.Kernel": Two-level zero-UB synchronous circuit IR ('KernelSpec')
--   with canonical wrapping/saturating arithmetic, exact 64-bit fixed-point
--   ('KFixed64'), static typechecking & acyclicity proofs, host composition
--   ('composeKernels'), and 'kernelToSnapCircuit' bridge.
-- * "AFSM.Codegen.C99": Zero-UB, zero-allocation ISO C99 code generator
--   (@#pragma STDC FP_CONTRACT OFF@, flat @memcpy@-snapshottable structs).
-- * "AFSM.Codegen.Rust": Zero-panic, optionally @#![no_std]@ Rust code generator.
-- * "AFSM.Codegen.Wasm": Direct zero-toolchain WebAssembly 1.0 binary compiler,
--   WAT emitter, TypeScript @.d.ts@, and zero-dependency ES-module wrapper.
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
  , module AFSM.Effect
  , module AFSM.DST
  , module AFSM.Rollback
  , module AFSM.Kernel
  , module AFSM.Kernel.JSON
  , module AFSM.Codegen.C99
  , module AFSM.Codegen.Rust
  , module AFSM.Codegen.Wasm
  , module AFSM.Trace
  , module AFSM.Debug.HTML
  , module AFSM.Concurrent
  , module AFSM.Compat
  ) where

import AFSM.Circuit
import AFSM.Circuit.Causality
import AFSM.Circuit.Concurrent
import AFSM.Circuit.Optimize
import AFSM.Codegen.C99
import AFSM.Codegen.Rust
import AFSM.Codegen.Wasm
import AFSM.Compat
import AFSM.Concurrent
import AFSM.DST
import AFSM.Debug.HTML
import AFSM.Durable
import AFSM.Effect
import AFSM.Kernel
import AFSM.Kernel.JSON
import AFSM.Migrate
import AFSM.Para
import AFSM.Rollback
import AFSM.Snapshot
import AFSM.Trace
import AFSM.Verify
