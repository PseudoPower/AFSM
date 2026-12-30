{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.DST
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Deterministic Simulation Testing (DST) engine inspired by FoundationDB and
-- TigerBeetle.
--
-- Driven by a single 64-bit seed ('SimRng', zero external RNG dependencies)
-- and a virtual monotonic clock ('SimTime'), 'runDST' executes a pure
-- 'SnapCircuit' alongside a simulated world model while deterministically
-- injecting:
--
-- * Message latency and out-of-order delivery ('fcMinDelay' .. 'fcMaxDelay')
-- * Message drops ('fcDropProb')
-- * Duplicate reply delivery ('fcDuplicateProb', testing idempotency!)
-- * Sudden mid-run node crash + checkpoint restart ('fcCrashProb')
--
-- Any invariant failure is 100% reproducible from its single 64-bit 'dfSeed'
-- and exports directly to a 'CircuitTrace' ready for visual inspection in
-- "AFSM.Debug.HTML".
-----------------------------------------------------------------------------

module AFSM.DST
  ( -- * Deterministic SplitMix64 PRNG
    SimRng
  , mkSimRng
  , nextWord64
  , nextDouble01
  , nextRangeWord64

    -- * Virtual Clock & Fault-Injection Configuration
  , SimTime
  , FaultConfig(..)
  , defaultFaultConfig
  , chaosFaultConfig

    -- * Simulation Execution & Multi-Seed Fuzzing
  , DSTFailure(..)
  , DSTStats(..)
  , DSTResult(..)
  , runDST
  , fuzzDST
  ) where

import Data.Aeson (ToJSON)
import qualified Data.Aeson as Aeson
import Data.Bits (shiftR, xor)
import Data.Functor.Identity (Identity)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Word (Word64)

import AFSM.Circuit
import AFSM.Circuit.Optimize (compileOptimizedNamedSnapCircuit)
import AFSM.Effect
import AFSM.Migrate (changedKeys, diffSnapshots)
import AFSM.Trace

--------------------------------------------------------------------------------
-- Pure Deterministic SplitMix64 PRNG (Zero External Dependencies)
--------------------------------------------------------------------------------

-- | Pure deterministic 64-bit SplitMix64 generator.
newtype SimRng = SimRng Word64
  deriving (Eq, Show)

-- | Initialize a 'SimRng' from a 64-bit seed.
mkSimRng :: Word64 -> SimRng
mkSimRng = SimRng

-- | Generate the next pseudo-random 'Word64' and updated generator.
nextWord64 :: SimRng -> (Word64, SimRng)
nextWord64 (SimRng s) =
  let !s' = s + 0x9e3779b97f4a7c15
      !z1 = (s' `xor` (s' `shiftR` 30)) * 0xbf58476d1ce4e5b9
      !z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb
      !z3 = z2 `xor` (z2 `shiftR` 31)
  in (z3, SimRng s')

-- | Generate a uniform 'Double' in @[0, 1)@.
nextDouble01 :: SimRng -> (Double, SimRng)
nextDouble01 rng =
  let (w, rng') = nextWord64 rng
      !shifted  = w `shiftR` 11
      !d        = fromIntegral shifted * (1.0 / 9007199254740992.0) -- 2^-53
  in (d, rng')

-- | Generate a uniform 'Word64' in @[lo, hi]@ (inclusive).
nextRangeWord64 :: Word64 -> Word64 -> SimRng -> (Word64, SimRng)
nextRangeWord64 lo hi rng
  | hi <= lo  = (lo, rng)
  | otherwise =
      let (w, rng') = nextWord64 rng
          !spanW    = hi - lo + 1
      in (lo + (w `mod` spanW), rng')

--------------------------------------------------------------------------------
-- Virtual Time & Fault Injection Configuration
--------------------------------------------------------------------------------

-- | Virtual monotonic simulation timestamp (ticks or microseconds).
type SimTime = Word64

-- | Fault-injection probabilities and scheduling parameters for 'runDST'.
data FaultConfig = FaultConfig
  { fcDropProb      :: !Double -- ^ Probability @[0,1]@ of dropping an effect reply
  , fcDuplicateProb :: !Double -- ^ Probability @[0,1]@ of duplicating an effect reply
  , fcMinDelay      :: !Word64 -- ^ Minimum virtual delivery latency for replies
  , fcMaxDelay      :: !Word64 -- ^ Maximum virtual delivery latency (enables reordering)
  , fcCrashProb     :: !Double -- ^ Probability @[0,1]@ of simulated crash & checkpoint restore
  , fcMaxEvents     :: !Int    -- ^ Upper bound on processed events per seed
  } deriving (Eq, Show)

-- | Deterministic zero-fault baseline configuration.
defaultFaultConfig :: FaultConfig
defaultFaultConfig = FaultConfig
  { fcDropProb      = 0.0
  , fcDuplicateProb = 0.0
  , fcMinDelay      = 1
  , fcMaxDelay      = 1
  , fcCrashProb     = 0.0
  , fcMaxEvents     = 500
  }

-- | Aggressive chaos fault configuration injecting delays, drops, duplicates,
-- and mid-run checkpoint crashes.
chaosFaultConfig :: FaultConfig
chaosFaultConfig = FaultConfig
  { fcDropProb      = 0.10
  , fcDuplicateProb = 0.15
  , fcMinDelay      = 1
  , fcMaxDelay      = 10
  , fcCrashProb     = 0.10
  , fcMaxEvents     = 500
  }

--------------------------------------------------------------------------------
-- DST Results & Execution Engine
--------------------------------------------------------------------------------

-- | Reproducible failure witness produced when an invariant fails during DST.
data DSTFailure = DSTFailure
  { dfSeed   :: !Word64
  , dfStep   :: !Int
  , dfTime   :: !SimTime
  , dfReason :: !String
  , dfTrace  :: !CircuitTrace
  } deriving (Eq, Show)

-- | Telemetry summary from a passing DST run.
data DSTStats = DSTStats
  { dsSeed            :: !Word64
  , dsEventsProcessed :: !Int
  , dsEffectsEmitted  :: !Int
  , dsDroppedReplies  :: !Int
  , dsDuplicatedCount :: !Int
  , dsInjectedCrashes :: !Int
  , dsFinalTime       :: !SimTime
  , dsFinalSnapshot   :: !CircuitSnapshot
  } deriving (Eq, Show)

-- | Outcome of a single-seed 'runDST' simulation.
data DSTResult
  = DSTPassed !DSTStats !CircuitTrace
  | DSTFailed !DSTFailure
  deriving (Eq, Show)

-- | Run a deterministic fault-injecting simulation over a pure 'SnapCircuit'.
--
-- The user supplies:
--
-- * @title@: label embedded in the resulting 'CircuitTrace'
-- * @seed@: single 64-bit seed making the entire fault schedule 100% reproducible
-- * @faultCfg@: latency, drop, duplicate, and crash probabilities
-- * @initialInputs@: timestamped external inputs @[(SimTime, a)]@
-- * @initEnv@ and @worldStep@: pure simulated environment handling emitted commands
-- * @checkInv@: invariant checked after every processed event
-- * @circuit@: the pure 'SnapCircuit' under test
runDST
  :: (ToJSON a, ToJSON b, ToJSON res)
  => String
  -> Word64
  -> FaultConfig
  -> [(SimTime, a)]
  -> env
  -> (env -> SimRng -> EffectKey -> cmd -> (env, SimRng, Maybe res))
  -> (env -> CircuitSnapshot -> Either String ())
  -> SnapCircuit Identity (KernelEvent a res) (b, [EffectIntent cmd])
  -> DSTResult
runDST title seed cfg initialInputs initEnv worldStep checkInv circuit =
  let template  = compileOptimizedNamedSnapCircuit circuit
      snap0     = checkpointNamedSnapshot template
      initQueue = Map.fromList
        [ ((t, idx), UserInput a)
        | (idx, (t, a)) <- zip [0 :: Word64 ..] initialInputs
        ]
      nextQSeq0 = fromIntegral (length initialInputs) :: Word64
  in case checkInv initEnv snap0 of
       Left reason ->
         DSTFailed DSTFailure
           { dfSeed   = seed
           , dfStep   = 0
           , dfTime   = 0
           , dfReason = "Initial invariant failed: " ++ reason
           , dfTrace  = mkTrace snap0 [] (Just ("DST VIOLATION (seed=" ++ show seed ++ "): " ++ reason))
           }
       Right () ->
         loop template template snap0 snap0 initEnv (mkSimRng seed) initQueue nextQSeq0 0 0 0 0 0 0 []
  where
    mkTrace baseSnap revFrames mNote =
      CircuitTrace
        { ctTitle         = title ++ " [seed=" ++ show seed ++ "]"
        , ctSchemaHash    = csSchemaHash baseSnap
        , ctComponentKeys = componentKeys circuit
        , ctBranches      =
            [ BranchTrace
                { btName         = "dst-seed-" ++ show seed
                , btParent       = Nothing
                , btBaseStep     = 0
                , btBaseSnapshot = baseSnap
                , btFrames       = reverse revFrames
                , btNote         = mNote
                }
            ]
        }

    loop template !m !baseSnap !prevSnap !env !rng !queue !qSeq !stepIdx !lastT !effCnt !dropCnt !dupCnt !crashCnt revFrames
      | stepIdx >= fcMaxEvents cfg || Map.null queue =
          DSTPassed
            DSTStats
              { dsSeed            = seed
              , dsEventsProcessed = stepIdx
              , dsEffectsEmitted  = effCnt
              , dsDroppedReplies  = dropCnt
              , dsDuplicatedCount = dupCnt
              , dsInjectedCrashes = crashCnt
              , dsFinalTime       = lastT
              , dsFinalSnapshot   = prevSnap
              }
            (mkTrace baseSnap revFrames Nothing)
      | otherwise =
          let (((evTime, _), ev), queueRest) = Map.deleteFindMin queue
              -- Optionally simulate sudden crash + hot-restore from last snapshot
              (crashRoll, rng1) = nextDouble01 rng
              (mActive, crashCnt', crashNote) =
                if fcCrashProb cfg > 0 && crashRoll < fcCrashProb cfg
                  then case restoreNamedSnapshot prevSnap template of
                    Right mRestored -> (mRestored, crashCnt + 1, Just "injected-crash-restart")
                    Left _          -> (m, crashCnt, Nothing)
                  else (m, crashCnt, Nothing)
              (m', (out, intents)) = stepPureNamedSnapPSM mActive ev
              !stepIdx' = stepIdx + 1
              !nextSnap = checkpointNamedSnapshot m'
              !delta    = diffSnapshots prevSnap nextSnap
              !frame    = TraceFrame
                { tfStep        = stepIdx'
                , tfInput       = Aeson.toJSON ev
                , tfOutput      = Aeson.toJSON out
                , tfDelta       = delta
                , tfChangedKeys = changedKeys delta
                , tfNote        = crashNote
                }
              -- Dispatch emitted intents into simulated world + fault injector
              (env', rng2, queue', qSeq', effCnt', dropCnt', dupCnt') =
                List.foldl'
                  (scheduleIntent evTime (fromIntegral stepIdx :: Word64))
                  (env, rng1, queueRest, qSeq, effCnt, dropCnt, dupCnt)
                  (zip [0 ..] intents)
          in case checkInv env' nextSnap of
               Left reason ->
                 let failFrame = frame { tfNote = Just ("DST VIOLATION: " ++ reason) }
                 in DSTFailed DSTFailure
                      { dfSeed   = seed
                      , dfStep   = stepIdx'
                      , dfTime   = evTime
                      , dfReason = reason
                      , dfTrace  = mkTrace baseSnap (failFrame : revFrames) (Just ("DST VIOLATION (seed=" ++ show seed ++ "): " ++ reason))
                      }
               Right () ->
                 loop template m' baseSnap nextSnap env' rng2 queue' qSeq' stepIdx' evTime effCnt' dropCnt' dupCnt' crashCnt' (frame : revFrames)

    scheduleIntent !nowT !stepSeq (!env, !rng, !q, !qSeq, !eCnt, !dCnt, !uCnt) (idx, intent) =
      let key = mkEffectKey stepSeq (eiComponent intent) idx
          (env1, rng1, mRes) = worldStep env rng key (eiCommand intent)
      in case mRes of
           Nothing -> (env1, rng1, q, qSeq, eCnt + 1, dCnt, uCnt)
           Just res ->
             let (dropRoll, rng2) = nextDouble01 rng1
             in if fcDropProb cfg > 0 && dropRoll < fcDropProb cfg
                  then (env1, rng2, q, qSeq, eCnt + 1, dCnt + 1, uCnt)
                  else
                    let (delay1, rng3) = nextRangeWord64 (fcMinDelay cfg) (fcMaxDelay cfg) rng2
                        !t1 = nowT + delay1
                        !q1 = Map.insert (t1, qSeq) (EffectReply key res) q
                        !qSeq1 = qSeq + 1
                        (dupRoll, rng4) = nextDouble01 rng3
                    in if fcDuplicateProb cfg > 0 && dupRoll < fcDuplicateProb cfg
                         then
                           let (delay2, rng5) = nextRangeWord64 (fcMinDelay cfg) (fcMaxDelay cfg) rng4
                               !t2 = nowT + delay2
                               !q2 = Map.insert (t2, qSeq1) (EffectReply key res) q1
                           in (env1, rng5, q2, qSeq1 + 1, eCnt + 1, dCnt, uCnt + 1)
                         else
                           (env1, rng4, q1, qSeq1, eCnt + 1, dCnt, uCnt)

-- | Sweep multiple deterministic seeds through 'runDST', returning either the
-- first reproducible 'DSTFailure' or all passing 'DSTStats'.
fuzzDST
  :: (ToJSON a, ToJSON b, ToJSON res)
  => String
  -> [Word64]
  -> FaultConfig
  -> [(SimTime, a)]
  -> env
  -> (env -> SimRng -> EffectKey -> cmd -> (env, SimRng, Maybe res))
  -> (env -> CircuitSnapshot -> Either String ())
  -> SnapCircuit Identity (KernelEvent a res) (b, [EffectIntent cmd])
  -> Either DSTFailure [DSTStats]
fuzzDST title seeds cfg inputs initEnv worldStep checkInv circuit =
  go seeds []
  where
    go [] acc = Right (reverse acc)
    go (sd : rest) acc =
      case runDST title sd cfg inputs initEnv worldStep checkInv circuit of
        DSTFailed f        -> Left f
        DSTPassed stats _  -> go rest (stats : acc)
