{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Rollback
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- GGPO-style deterministic Rollback Netcode engine built directly on
-- explicit-state 'PSM' machines and 'EffectIntent' commit fences.
--
-- === How It Works
--
-- 1. Clients advance speculatively via 'advancePredictedFrame' using predicted
--    remote inputs, saving the exact pre-frame state @s@ for each unconfirmed
--    frame.
-- 2. 'SpeculativeEffect' intents (rendering, local SFX) are emitted
--    immediately; 'IrreversibleEffect' intents (scoring ledger, network commit,
--    analytics) are __held behind the confirmation fence__ until the frame is
--    authoritatively confirmed.
-- 3. When authoritative inputs arrive (even out of order) via
--    'confirmFrameInput':
--
--    * If the prediction matched -> __zero rollback__, advance confirmation
--      fence and commit buffered irreversible effects.
--    * If the prediction missed -> __rewind__ to the saved pre-frame state @s@,
--      replace the input, deterministically __re-simulate__ up to the current
--      frame (replacing stale buffered effects), and commit only authoritative
--      irreversible effects as the confirmation fence advances!
-----------------------------------------------------------------------------

module AFSM.Rollback
  ( RollbackReport(..)
  , RollbackEngine
  , mkRollbackEngine
  , rollbackCurrentFrame
  , rollbackConfirmedFrame
  , rollbackState
  , rollbackMachine
  , rollbackTotalCount
  , rollbackCommittedEffects
  , advancePredictedFrame
  , confirmFrameInput
  ) where

import Data.Functor.Identity (Identity)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

import AFSM.Effect (EffectIntent(..), EffectTag(..))
import AFSM.Para
import AFSM.Snapshot (getState, setState)

--------------------------------------------------------------------------------
-- Rollback Netcode Engine
--------------------------------------------------------------------------------

-- | Summary returned by 'confirmFrameInput'.
data RollbackReport out cmd = RollbackReport
  { rrDidRollback      :: !Bool
    -- ^ 'True' iff an authoritative input disagreed with our local prediction.
  , rrRollbackDepth    :: !Int
    -- ^ Number of frames re-simulated during rollback (@0@ on exact prediction).
  , rrNewlyCommitted   :: ![(Int, EffectIntent cmd)]
    -- ^ 'IrreversibleEffect's released as 'rollbackConfirmedFrame' advanced.
  , rrLatestOutput     :: !(Maybe out)
    -- ^ Recomputed output of the latest predicted frame after rollback.
  } deriving (Eq, Show)

-- | Deterministic GGPO-style rollback state machine wrapper.
--
-- Frame indices start at @0@:
--
-- * 'reCurrentFrame' is the next frame index to simulate (initially @0@).
-- * 'reConfirmedFrame' is the next frame index awaiting authoritative
--   confirmation (initially @0@; frames @[0 .. reConfirmedFrame - 1]@ are
--   permanently finalized and committed).
data RollbackEngine s inp out cmd = RollbackEngine
  { reMachine        :: !(PSM Identity s inp (out, [EffectIntent cmd]))
  , reMaxWindow      :: !Int
  , reConfirmedFrame :: !Int
  , reCurrentFrame   :: !Int
  , reFrameStates    :: !(Map Int s)
  , reFrameInputs    :: !(Map Int inp)
  , reConfirmedSet   :: !(Set Int)
  , reFrameOutputs   :: !(Map Int out)
  , rePendingIrrev   :: !(Map Int [EffectIntent cmd])
  , reCommitted      :: ![(Int, EffectIntent cmd)]
  , reTotalRollbacks :: !Int
  }

-- | Construct a 'RollbackEngine' with maximum unconfirmed lookahead window
-- @max 1 maxWindow@.
mkRollbackEngine
  :: Int
  -> PSM Identity s inp (out, [EffectIntent cmd])
  -> RollbackEngine s inp out cmd
mkRollbackEngine maxWin psm = RollbackEngine
  { reMachine        = psm
  , reMaxWindow      = max 1 maxWin
  , reConfirmedFrame = 0
  , reCurrentFrame   = 0
  , reFrameStates    = Map.empty
  , reFrameInputs    = Map.empty
  , reConfirmedSet   = Set.empty
  , reFrameOutputs   = Map.empty
  , rePendingIrrev   = Map.empty
  , reCommitted      = []
  , reTotalRollbacks = 0
  }

-- | Next frame index to be predicted (number of simulated frames so far).
rollbackCurrentFrame :: RollbackEngine s inp out cmd -> Int
rollbackCurrentFrame = reCurrentFrame

-- | Next frame index awaiting authoritative confirmation (frames strictly below
-- this index are finalized).
rollbackConfirmedFrame :: RollbackEngine s inp out cmd -> Int
rollbackConfirmedFrame = reConfirmedFrame

-- | Current (possibly speculative) state @s@ of the simulation kernel.
rollbackState :: RollbackEngine s inp out cmd -> s
rollbackState = getState . reMachine

-- | Underlying 'PSM' at the current frame.
rollbackMachine :: RollbackEngine s inp out cmd -> PSM Identity s inp (out, [EffectIntent cmd])
rollbackMachine = reMachine

-- | Total number of misprediction rollbacks executed so far.
rollbackTotalCount :: RollbackEngine s inp out cmd -> Int
rollbackTotalCount = reTotalRollbacks

-- | Authoritative irreversible effects committed so far in strict frame order.
rollbackCommittedEffects :: RollbackEngine s inp out cmd -> [(Int, EffectIntent cmd)]
rollbackCommittedEffects = reCommitted

partitionIntents :: [EffectIntent cmd] -> ([EffectIntent cmd], [EffectIntent cmd])
partitionIntents = List.partition (\i -> eiTag i == SpeculativeEffect)

-- | Advance the simulation by one predicted frame using @predInput@.
--
-- Returns the updated engine, the predicted frame output, and only the
-- 'SpeculativeEffect' intents (holding back 'IrreversibleEffect' intents
-- behind the confirmation fence).
advancePredictedFrame
  :: inp
  -> RollbackEngine s inp out cmd
  -> (RollbackEngine s inp out cmd, out, [EffectIntent cmd])
advancePredictedFrame predInput eng =
  let !f        = reCurrentFrame eng
      !preState = getState (reMachine eng)
      (m', (out, intents)) = stepPurePSM (reMachine eng) predInput
      (specEffs, irrevEffs) = partitionIntents intents
      !eng' = eng
        { reMachine      = m'
        , reCurrentFrame = f + 1
        , reFrameStates  = Map.insert f preState (reFrameStates eng)
        , reFrameInputs  = Map.insert f predInput (reFrameInputs eng)
        , reFrameOutputs = Map.insert f out (reFrameOutputs eng)
        , rePendingIrrev = Map.insert f irrevEffs (rePendingIrrev eng)
        }
  in (eng', out, specEffs)

-- | Supply the authoritative input @actualInput@ for @frame@ (supports
-- out-of-order arrival within @[rollbackConfirmedFrame .. rollbackCurrentFrame]@).
--
-- * If @frame == rollbackCurrentFrame@, advances that frame immediately as confirmed.
-- * If @actualInput@ matches our predicted input at @frame@, zero rollback occurs.
-- * If @actualInput@ differs from our prediction, rewinds to @frame@, replaces
--   the input, deterministically re-simulates @[frame .. currentFrame - 1]@,
--   and releases buffered 'IrreversibleEffect's only as 'rollbackConfirmedFrame'
--   advances contiguously.
confirmFrameInput
  :: Eq inp
  => Int
  -> inp
  -> RollbackEngine s inp out cmd
  -> Either String (RollbackEngine s inp out cmd, RollbackReport out cmd)
confirmFrameInput frame actualInput eng
  | frame < reConfirmedFrame eng =
      Left ("confirmFrameInput: frame " ++ show frame ++ " already finalized (confirmedFrame=" ++ show (reConfirmedFrame eng) ++ ")")
  | frame > reCurrentFrame eng =
      Left ("confirmFrameInput: frame " ++ show frame ++ " is beyond currentFrame " ++ show (reCurrentFrame eng))
  | frame - reConfirmedFrame eng > reMaxWindow eng =
      Left ("confirmFrameInput: frame " ++ show frame ++ " exceeds max rollback window " ++ show (reMaxWindow eng))
  | frame == reCurrentFrame eng =
      let (eng1, out, _) = advancePredictedFrame actualInput eng
          eng2 = eng1 { reConfirmedSet = Set.insert frame (reConfirmedSet eng1) }
          (eng3, newlyCommitted) = advanceConfirmationFence eng2
      in Right
           ( eng3
           , RollbackReport
               { rrDidRollback    = False
               , rrRollbackDepth  = 0
               , rrNewlyCommitted = newlyCommitted
               , rrLatestOutput   = Just out
               }
           )
  | otherwise =
      case Map.lookup frame (reFrameInputs eng) of
        Nothing ->
          Left ("confirmFrameInput: missing predicted input for frame " ++ show frame)
        Just predicted
          | predicted == actualInput ->
              let latestOut = Map.lookup (reCurrentFrame eng - 1) (reFrameOutputs eng)
                  eng1 = eng { reConfirmedSet = Set.insert frame (reConfirmedSet eng) }
                  (eng2, newlyCommitted) = advanceConfirmationFence eng1
              in Right
                   ( eng2
                   , RollbackReport
                       { rrDidRollback    = False
                       , rrRollbackDepth  = 0
                       , rrNewlyCommitted = newlyCommitted
                       , rrLatestOutput   = latestOut
                       }
                   )
          | otherwise ->
              case Map.lookup frame (reFrameStates eng) of
                Nothing ->
                  Left ("confirmFrameInput: missing saved state for rollback frame " ++ show frame)
                Just savedState ->
                  let inputs' = Map.insert frame actualInput (reFrameInputs eng)
                      resimFrames = [frame .. reCurrentFrame eng - 1]
                      mRewound = setState savedState (reMachine eng)
                      (mFinal, stMap', outMap', irrevMap') =
                        resimulate resimFrames mRewound inputs' (reFrameStates eng) (reFrameOutputs eng) (rePendingIrrev eng)
                      latestOut = Map.lookup (reCurrentFrame eng - 1) outMap'
                      eng1 = eng
                        { reMachine        = mFinal
                        , reFrameStates    = stMap'
                        , reFrameInputs    = inputs'
                        , reConfirmedSet   = Set.insert frame (reConfirmedSet eng)
                        , reFrameOutputs   = outMap'
                        , rePendingIrrev   = irrevMap'
                        , reTotalRollbacks = reTotalRollbacks eng + 1
                        }
                      (eng2, newlyCommitted) = advanceConfirmationFence eng1
                  in Right
                       ( eng2
                       , RollbackReport
                           { rrDidRollback    = True
                           , rrRollbackDepth  = length resimFrames
                           , rrNewlyCommitted = newlyCommitted
                           , rrLatestOutput   = latestOut
                           }
                       )

resimulate
  :: [Int]
  -> PSM Identity s inp (out, [EffectIntent cmd])
  -> Map Int inp
  -> Map Int s
  -> Map Int out
  -> Map Int [EffectIntent cmd]
  -> (PSM Identity s inp (out, [EffectIntent cmd]), Map Int s, Map Int out, Map Int [EffectIntent cmd])
resimulate [] !m _ !stM !outM !irrM = (m, stM, outM, irrM)
resimulate (f : fs) !m inputsMap !stM !outM !irrM =
  case Map.lookup f inputsMap of
    Nothing -> (m, stM, outM, irrM)
    Just inp ->
      let !preS = getState m
          (m', (out, intents)) = stepPurePSM m inp
          (_, irrev) = partitionIntents intents
      in resimulate fs m' inputsMap (Map.insert f preS stM) (Map.insert f out outM) (Map.insert f irrev irrM)

advanceConfirmationFence
  :: RollbackEngine s inp out cmd
  -> (RollbackEngine s inp out cmd, [(Int, EffectIntent cmd)])
advanceConfirmationFence eng0 = go eng0 []
  where
    go eng acc =
      let !cf = reConfirmedFrame eng
      in if Set.member cf (reConfirmedSet eng)
           then
             let frameIrrevs = [ (cf, eff) | eff <- Map.findWithDefault [] cf (rePendingIrrev eng) ]
                 eng' = eng
                   { reConfirmedFrame = cf + 1
                   , reFrameStates    = Map.delete cf (reFrameStates eng)
                   , reFrameInputs    = Map.delete cf (reFrameInputs eng)
                   , reConfirmedSet   = Set.delete cf (reConfirmedSet eng)
                   , reFrameOutputs   = Map.delete cf (reFrameOutputs eng)
                   , rePendingIrrev   = Map.delete cf (rePendingIrrev eng)
                   , reCommitted      = reCommitted eng ++ frameIrrevs
                   }
             in go eng' (acc ++ frameIrrevs)
           else (eng, acc)
