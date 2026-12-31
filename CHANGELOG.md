## Unreleased
  * Extend `AFSM.Kernel` with Kernel IR v2 arrays, memories, and bounded loops: stateful memories (`KMemDecl`, `KMemInit`, `EMemRead`, `kMem`), static constant tables (`KRomDecl`, `ERomRead`, `kRom`), declaration-order memory write ports (`KWritePort`, `kWrite`, `kForallWrite`, `KRange`, `KWriteMode`, `kernelWriteModes`), and bounded combinational folds (`EFold`, `ELocal`, `kFold`, `kLocal`). Adds configurable state size caps (`KValidateOptions`, `defaultValidateOptions` at 64 KiB, `validateKernelWith`, `composeKernelsWith`, `evalKernelStreamWith`, `kernelToPSMWith`, `kernelToSnapCircuitWith`, `kernelStateBytes`), `KState` / `kStateBitEq` with backward-compatible JSON snapshots covering memories, and collision-free `composeKernels` renaming for memories, ROMs, and write ports.
  * Extend `AFSM.Kernel.JSON` to `"kernel/2"` (`kernelIRVersion`, `kernelIRVersions`, `kernelIRVersionFor`, `kElemToValue`, `kElemFromValue`): emits `"kernel/1"` unchanged for v1 kernels and `"kernel/2"` when v2 features are used; decodes both and rejects v2 sections/expressions in `"kernel/1"` documents. Ships a Draft 2020-12 JSON Schema (`schema/afsm-kernel-2.schema.json`).
  * Extend all three native codegen backends (`AFSM.Codegen.C99`, `AFSM.Codegen.Rust`, `AFSM.Codegen.Wasm`) with `*WithValidation` entrypoints and loop-based v2 compilation (keeping v1 generated output byte-identical):
    * `AFSM.Codegen.C99`: inline arrays in `<Name>_State`, `static const` ROM/init tables, static fold helpers, and volatile loop stores in freestanding mode preventing GCC `memcpy`/`memset` synthesis across ESP32 RISC-V and Xtensa at `-Os`/`-O2`/`-O0`.
    * `AFSM.Codegen.Rust`: `[T; N]` `Copy` state arrays (`#![no_std]` compatible), panic-free `.get()`/`.get_mut()` access helpers, and `roDeriveSerde` 32-element guard.
    * `AFSM.Codegen.Wasm`: 8-byte-aligned `[State | Input | Output | Scratch | Data]` layout, active data segments, `block`/`loop`/`br`/`br_if` loop lowering (compact, non-unrolled), typed `mems`/`roms` accessors (`length`, `get`, `set`, `toArray`) in `.d.ts` and JS wrapper, and `snapshot()`/`restore()` covering memories.
  * Introduce `AFSM.Kernel.JSON`: versioned (`"afsm": "kernel/1"`), language-neutral Kernel JSON IR for `KernelSpec` (`kernelSpecToValue`, `kernelSpecFromValue`, `encodeKernelJSON`, `encodeKernelJSONPretty`, `decodeKernelJSON`, `ToJSON`/`FromJSON KernelSpec`) with strict typo-rejecting decoding, path-annotated error messages, enum literals by constructor name, JS-safe 64-bit integers (decimal strings beyond ±2^53), and bit-exact `f64` specials (`{"bits": …}` for NaN payloads, infinities and `-0.0`). Ships a Draft 2020-12 JSON Schema (`schema/afsm-kernel-1.schema.json`).
  * Add `AFSM.Codegen.C99` freestanding profile (`C99Options`, `emitC99With`, `freestandingC99Options`) for `-ffreestanding -nostdlib` targets such as ESP32 ELF apps: no `<string.h>`/`memcpy`/`memset`, signed 64-bit division via unsigned magnitudes, 32-bit half-word variable shifts, exact `int64 → double` conversion, and integer bit-pattern `f64` comparisons — leaving only `__udivdi3`/`__umoddi3` and the soft-float arithmetic helpers as possible imports. Hosted `emitC99` output is unchanged.
  * Extend the live differential suite with a freestanding C99 leg (bit-exact vs the Haskell reference) plus import allowlist checks, optional real ESP32 cross-compilation checks (`AFSM_ESP32_RISCV_GCC`, `AFSM_ESP32_XTENSA_GCC`) at `-Os`/`-O2`/`-O0`, and Kernel IR v2 fixtures (edge cases across all 6 element types, ring-buffer moving average, micro-step insertion sort, composed v2 kernels, and a >64 KiB Gomoku board+tree kernel with raised state cap).

## 0.5.0.0
  * Introduce `AFSM.Effect`: pure Outbox effect protocol (`EffectTag`, `EffectKey`, `mkEffectKey`, `EffectIntent`, `speculativeIntent`, `irreversibleIntent`, `KernelEvent`), crash-safe JSONL `EffectJournal` (`newMemoryEffectJournal`, `fileEffectJournal`, `fileEffectJournalWith`), and 2-phase `DurableEffectRunner` (`openDurableEffect`, `stepDurableEffect`, `recoverPendingEffects`) with `EffectPending` crash reconciliation (`ehReconcile`, `ReconcileOutcome`) and zero-duplicate cached replay.
  * Introduce `AFSM.DST`: seeded deterministic simulation testing engine (`SimRng` SplitMix64, `SimTime`, `FaultConfig`, `defaultFaultConfig`, `chaosFaultConfig`, `runDST`, `fuzzDST`) injecting reproducible message latency, reordering, drops, duplicate replies, and mid-run checkpoint crashes with direct `CircuitTrace` export to `AFSM.Debug.HTML`.
  * Introduce `AFSM.Rollback`: GGPO-style speculative rollback netcode engine (`RollbackEngine`, `mkRollbackEngine`, `advancePredictedFrame`, `confirmFrameInput`, `RollbackReport`) with out-of-order frame confirmation, deterministic misprediction re-simulation, speculative effect filtering, and confirmed-frame `IrreversibleEffect` commit fences.
  * Introduce `AFSM.Kernel`: two-level deeply embedded synchronous circuit IR (`KType`, `KVal`, `KExpr`, `KernelSpec`, `KFixed64`, `KEnum`) with zero-UB canonical semantics across wrapping/saturating integers, total safe division/remainder, masked shifts, exact 64-bit fixed-point multiplication (`fixedMulSatExact`), canonical branch `f64` min/max, static typechecking & topological wire acyclicity validation (`validateKernel`), host-level composition (`composeKernels`), reference interpreter (`evalKernelStep`, `evalKernelStream`), and `kernelToSnapCircuit` bridge into `AFSM.Verify` / `AFSM.Durable` / `AFSM.Trace`.
  * Introduce three native code generation backends with live 4-way bit-exact differential verification (`Haskell Reference ≡ C99 ≡ Rust ≡ WebAssembly+JS`):
    * `AFSM.Codegen.C99`: zero-UB, zero-allocation ISO C99 (`.h` + `.c`) compiling cleanly under `gcc -std=c99 -pedantic -Wall -Wextra -Werror` with flat `memcpy`-snapshottable structs.
    * `AFSM.Codegen.Rust`: zero-panic, optionally `#![no_std]` Rust (`emitRust`, `RustOptions`) compiling cleanly under `rustc -D warnings`.
    * `AFSM.Codegen.Wasm`: direct zero-external-toolchain WebAssembly 1.0 binary compiler (`woWasmBytes`), readable WAT (`woWatText`), TypeScript declarations (`woTsDecl`), and zero-dependency ES-module `DataView` wrapper (`woJsWrapper`) with O(1) `snapshot()`/`restore()`.
  * Add `afsm-v5-trading-kernel` showcase executable (`examples/V5/VerifiedTradingKernel.hs`) and comprehensive `V5Spec` suite including live 4-way differential testing across toxic boundary inputs (`INT32/64_MIN/MAX`, div-by-0, `INT_MIN / -1`, `Fixed64`, `NaN`/`-0.0`, enums, cross-coupled registers, and mid-stream rollback).

## 0.4.0.0
  * Introduce `AFSM.Durable`: crash-safe durable execution runner (`DurableRunner`, `DurableConfig`, `CheckpointStore`, `newMemoryStore`, `fileJournalStore`, `fileJournalStoreWith`) combining atomic temp-file-rename base snapshots (`snapshot.json`), JSONL delta WAL (`wal.jsonl`) with configurable torn-tail crash recovery (`TruncateTornTail` vs `StrictWal`), crash-consistent write-base-before-truncate compaction (`compactDurable`), and automatic startup schema migration with immediate idempotent re-compaction (`openDurable`, `RecoveryInfo`).
  * Introduce `AFSM.Circuit.Concurrent`: single-source staged circuit partitioning (`StagedCircuit`, `stage`, `pipeBounded`, `parStages`, `fanoutStages`, `hoistSnapCircuit`, `hoistStagedCircuit`) that compiles deterministically to single-threaded `NamedSnapPSM` (`flattenStagedCircuit`, `compilePureStaged`, `compileVerifiedPureStaged`) and runs concurrently across GHC threads (`startConcurrentStaged`, `startConcurrentStagedFromSnapshot`, `withConcurrentStaged`) with atomic diamond barrier alignment and Chandy-Lamport / Flink-style non-blocking Epoch Barrier consistent global snapshots (`triggerBarrierCheckpoint`, `triggerBarrierCheckpointTimeout`) whose schema hash and component keys match pure execution bit-for-bit.
  * Add `afsm-v4-durable-pipeline` reference executable (`examples/V4/DurablePipeline.hs`) and comprehensive `V4Spec` crash-recovery & concurrent Epoch-Barrier test suite.

## 0.3.0.0
  * Extend `AFSM.Circuit` with strictly causal Moore registers (`CMoore`, `mooreComponent`, `mooreSnapComponent`, `snapDelayCircuit`), transparent feedback-lazy wiring combinators (`WireOp`, `CWire`, `wireSwap`, `wireDup`, `wireFst`, `wireSnd`, `wireAssocL`, `wireAssocR`), collision-free component-keyed netlist extraction (`extractNetlist`), and zero-unit-state compact compilation (`compileCompactNamedSnapCircuit`).
  * Introduce `AFSM.Circuit.Causality`: static tropical (min-plus) port-dependency semiring analysis (`Delay`, `WireMatrix`, `PortDep`, `analyzeCausality`, `isCausal`, `compileCausalSnapCircuit`) proving feedback loops free of runtime `<<loop>>` combinational cycles.
  * Introduce `AFSM.Circuit.Optimize`: semantics- and schema-hash-preserving AST rewrite passes (identity elimination, pure arrow fusion, lazy combinator lowering) and the verified compilation pipeline (`optimizeCircuit`, `optimizeCircuitWithStats`, `compileOptimizedNamedSnapCircuit`, `compileVerifiedCircuit`).
  * Introduce `AFSM.Verify`: bounded BFS formal model checking with product monitor automata (`always`, `stateInvariant`, `never`, `eventuallyWithin`, `checkPSM`, `checkNamedSnapCircuit`, `checkTraceAgainstSpec`), guaranteed minimum-length counterexamples, and Mermaid/trace diagnostic export (`renderCounterexampleMermaid`, `counterexampleToTrace`).
  * Introduce `AFSM.Migrate`: invertible component-level structured diffs (`SnapshotDiff`, `diffSnapshots`, `applySnapshotDiff`, `invertSnapshotDiff`) and composable atomic schema hot upgrades (`MigrationPlan`, `renameKey`, `transformKeyTyped`, `insertDefault`, `dropKey`, `splitKey`, `mergeKeys`, `assertSourceHash`, `migrateAndRestoreNamed`).
  * Introduce `AFSM.Trace` and `AFSM.Debug.HTML`: delta-compressed branching counterfactual execution recorder (`CircuitRecorder`, `forkRecorderBranch`, `reconstructSnapshotAt`) and a zero-dependency, completely offline single-file interactive SVG HTML time-travel circuit debugger (`extractCircuitGraph`, `renderDebugHTML`, `writeDebugHTML`).
  * Add `afsm-v3-showcase` example executable (`examples/V3/Showcase.hs`) and zero-dependency `afsm-bench` benchmark suite (`bench/Bench.hs`).

## 0.2.1.0
  * Introduce opt-in `AFSM.Para.Arrow`: `ParaCategory`, `ParaArrow`, `ParaArrowChoice`, and `ParaArrowLoop` typeclasses overloading standard 3-character arrow operators (`>>>`, `<<<`, `***`, `&&&`, `+++`, `|||`, `^>>`, `>>^`, `^<<`, `<<^`, `loop`) with full instances for `PSM m`, legacy 2016 `Control.AFSM.CoreType.SM`, and `StatelessArrow` adapters for standard `Control.Arrow` values (`SnapPSM`, `SomePSM`, `SnapCircuit`, `SF`, `(->)`).

## 0.2.0.0
  * Introduce `AFSM.Para`: closure-free parameterized monadic Mealy machines (`PSM m s a b`) forming a `Para` bicategory (`>>>>`, `<<<<`, `****`, `&&&&`, `++++`, `||||`, `loopPSM`, `hoistPSM`, `restatePSM`), explicit-state closure-free mode switching (`modePSM`, `SwitchState`, `switchPSM`, `dSwitchPSM` with explicit feedback-cycle docs, `rSwitchPSM`, `drSwitchPSM`), `Maybe`-based event combinators, and optional `ReaderT`-based `TimedPSM` (`timePSM`, `integralPSM`, `everyPSM` with O(log(dt/period)) phase wrapping).
  * Introduce `AFSM.Snapshot`: direct JSON/Binary state persistence (`saveJSON`, `loadJSON`, `saveBinary`, `loadBinary`), zero-per-tick-closure-allocation existential `SomePSM` (`Arrow`, `ArrowChoice`, `ArrowLoop`), whole-network JSON-serializable `SnapPSM` `proc` arrows (`checkpointJSON`, `restoreJSON`), and `TimeTravel` step-indexed rewind and counterfactual `forkReplay`.
  * Introduce `AFSM.Circuit`: typed GADT circuit reification (`CircuitF`, `Circuit`, `SnapCircuit`) with `compileCircuit`, `compileSnapCircuit`, `compileAcyclicCircuitF`, `circuitStats`, collision-free `componentKeys`, canonical refactor-invariant `circuitSchemaHash` (64-bit FNV-1a), versioned `CircuitSnapshot` static helpers (`snapshotSnapCircuit`, `checkpointSnapCircuitJSON`, `restoreSnapCircuitFrom`, `restoreSnapCircuitJSON`), runtime-steppable `NamedSnapPSM` (`compileNamedSnapCircuit`, `checkpointNamedJSON`, `restoreNamedJSON`) with strict validation, and topology rendering to Mermaid (`renderMermaid`), Graphviz DOT (`renderDot`), and ASCII (`renderASCII`).
  * Introduce `AFSM.Concurrent`: backpressured `BoundedChan` (`TBQueue` with graceful EOF draining and `writeBoundedChanUntil`), lock-free versioned `LatestVar` multi-rate sampler, O(1)-space lossless `AccumChan`, and structured `StageHandle` pipelines (`spawnBoundedStage`, `withBoundedStage`, `spawnAccumStage`, `connectBoundedStages` with masked cleanup and bidirectional reverse shutdown propagation, fixed-rate `spawnPeriodicSampler` via `getMonotonicTimeNSec`, and `inspectStageState`).
  * Introduce `AFSM.Compat` and umbrella module `AFSM` for bidirectional interoperability with legacy 2016 `Control.AFSM.SM`, `Data.AFSM.SF`, and `Data.AFSM.SFM` (removing the redundant `fmap id` / `Functor m` constraint on `sfmToPSM` and `sfmToSomePSM`), plus `afsm-v2-demo` and `afsm-v2-tests`.

## 0.1.4.0
  * Modernize Cabal configuration (`cabal-version: 2.4`) and compatibility for GHC 9.4 (`Semigroup (SF a b)`, `Monad Event`, safe `SFA` coercions, `-Wall` clean).
  * Expose complete `Control.AFSM.*` and `Data.AFSM.*` module trees, example executables, `-fsdl-examples` flag, and `afsm-legacy-tests` test suite.
  * Fix `ArrowLoop` state loss in `loopTF` and `loopSTF`, and ensure lazy tuple matching across `SM`, `SMH`, `TF`, `SF`, `STF`, and `SFM`.
  * Complete `Event` combinators in `Control.AFSM` and `Data.AFSM.SF.Event`.
  * Fix `SMMonoid` / `SMP` / `Pretty` state consistency and partial pattern hazards, and add `MVar` thread safety to `IOSFM`.

## 0.1.3.1
  * add SF data type. It is the type of stateful functions, and it is the same with SMH type without empty storage.

## 0.1.3.0
  * remove GADTs extension, `SM a b` becomes `SM s a b`.
  * change `type SMState s a b = (s -> a -> (SM s a b, b))` to `newtype TF s a b = TF (s -> a -> (SM s a b, b))`. The reason is that TF is a SM without initial storage, and it is the instance of several class type.
  * change `data SM s a b = SM (SMState s a b) s` to `data SM s a b = SM (TF s a b) s`.
  * `SM s a b` is no longer an instance of Arrow, but `SM () a b` is still an instance of Arrow. `type SMH a b = SM () a b`.
  * the `SMFunctor` class, and `smfmap` helps you to use `SM s a b` as a normal function.
  * more examples.

Now, the GADTs extension has been removed, and a lot of things should been cleared up. For now, I just keep them right there.

`SM a b` has became to `SM s a b`, so it is not an instance of the Arrow class anymore. Instead, we are able to keep the information about each machine's storage. Also, we provide the same Arrow functions, such as `<<<<`, `>>>>`, `****` and `&&&&`.

`type SMH a b = SM () a b` is still an Arrow instance, and `hideStorage :: SM s a b -> SM () a b` can help you transform `SM s a b` to `SM () a b`, if you want to use the Arrow notation. The cost is that the information about storage is gone.

`type SMState s a b = (s -> a -> (SM a b, b))` becomes `data TF = TF (s -> a -> (SM a b, b))`. The reason about this changing is that `type SMState` is just defining an alias of an existing type, So it is not possible to define a instance for `SMState`. We observed that  `(s -> a -> (SM a b, b))` is similiar with `ST monad`, and its behavior is also similiar with `ST monad`. I think it is a good chance to do something around.

Although our original idea is removing `Time` concept and adding `Storage` concept, now it is much closer with `Circuit` model or `State` model than `AFRP`. More precisely, it is a mixture of `Circuit` and `State`.


## 0.1.2.0

  * switch `SM :: s -> (SMState s a b) -> SM a b` to `SM :: (SMState s a b) -> s -> SM a b`.
  * the ArrowApp instance
  * new functions: foldlSM, foldlDelaySM, delaySM, concatSM.
  * working on Event, several undefined functions about Event.
  * It's always hard to pick a name! 'Event', 'Evnt', 'Ev' or 'E'?