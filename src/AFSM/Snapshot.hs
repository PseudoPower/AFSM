{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE RankNTypes #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Snapshot
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (ExistentialQuantification, RankNTypes)
--
-- State persistence, fast existential 'Arrow' wrappers, whole-network
-- JSON-serializable 'SnapPSM' arrows, and counterfactual time-travel replay.
--
-- * Direct 'PSM' inspection and serialization ('getState', 'setState',
--   'saveJSON', 'loadJSON', 'saveBinary', 'loadBinary').
-- * 'SomePSM': hides the state type @s@ behind an existential wrapper that
--   composes underlying 'PSM' state tuples __once__ at network construction
--   time, eliminating per-tick closure allocation while providing 'Category',
--   'Arrow', 'ArrowChoice', and 'ArrowLoop'.
-- * 'SnapPSM': resolves AFSM's 2016 @Arrow@ vs @Storage@ trade-off by packing
--   @(ToJSON s, FromJSON s)@ inside the existential wrapper, enabling full
--   @proc@-notation arrow networks whose entire nested composite state can be
--   checkpointed and hot-restored mid-stream via 'checkpointJSON' and
--   'restoreJSON'.
-- * 'TimeTravel': records state snapshots across steps and supports O(log n)
--   rewinding ('rewindTo', 'rewindBy') and counterfactual branch replay
--   ('forkReplay').
-----------------------------------------------------------------------------

module AFSM.Snapshot
  ( -- * Direct 'PSM' State Inspection & Serialization
    getState
  , setState
  , modifyState
  , saveJSON
  , loadJSON
  , saveBinary
  , loadBinary

    -- * Fast Existential 'Arrow' ('SomePSM')
  , SomePSM(..)
  , hidePSM
  , stepSomePSM
  , execSomePSM
  , evalSomePSM
  , stepPureSomePSM
  , execPureSomePSM
  , evalPureSomePSM
  , hoistSomePSM

    -- * Serializable 'Arrow' ('SnapPSM')
  , SnapPSM(..)
  , snapPSM
  , snapToSome
  , stepSnapPSM
  , execSnapPSM
  , evalSnapPSM
  , stepPureSnapPSM
  , execPureSnapPSM
  , evalPureSnapPSM
  , hoistSnapPSM
  , snapDelay
  , snapFoldl
  , snapHold
  , snapEdge
  , checkpointValue
  , checkpointJSON
  , restoreValue
  , restoreJSON

    -- * Time-Travel Recorder & Counterfactual Replay
  , TimeTravel
  , mkTimeTravel
  , mkBoundedTimeTravel
  , ttMachine
  , stepTT
  , execTT
  , currentStepTT
  , currentStateTT
  , historyStepsTT
  , lookupStepStateTT
  , rewindTo
  , rewindBy
  , forkReplay
  ) where

import Control.Arrow (Arrow(..), ArrowChoice(..), ArrowLoop(..))
import Control.Category (Category(..))
import Control.Monad.Fix (MonadFix)
import Data.Aeson (FromJSON, ToJSON, Value)
import qualified Data.Aeson as Aeson
import Data.Binary (Binary)
import qualified Data.Binary as Binary
import qualified Data.ByteString.Lazy as BL
import Data.Functor.Identity (Identity(..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Profunctor (Choice(..), Profunctor(..), Strong(..))
import Prelude hiding (id, (.))

import AFSM.Para

--------------------------------------------------------------------------------
-- Direct PSM State Inspection & Serialization
--------------------------------------------------------------------------------

-- | Extract the current internal storage @s@ of a 'PSM'.
getState :: PSM m s a b -> s
getState = psmState
{-# INLINE getState #-}

-- | Replace the internal storage @s@ of a 'PSM' strictly while keeping its
-- transition function unchanged.
setState :: s -> PSM m s a b -> PSM m s a b
setState !s' (PSM _ step) = PSM s' step
{-# INLINE setState #-}

-- | Apply a pure state transformation strictly to a 'PSM''s storage.
modifyState :: (s -> s) -> PSM m s a b -> PSM m s a b
modifyState f (PSM s step) =
  let !s' = f s
  in PSM s' step
{-# INLINE modifyState #-}

-- | Serialize a 'PSM''s current state to a lazy JSON 'BL.ByteString'.
saveJSON :: ToJSON s => PSM m s a b -> BL.ByteString
saveJSON = Aeson.encode . psmState

-- | Decode a JSON snapshot and hot-restore it into an existing 'PSM'.
loadJSON :: FromJSON s => BL.ByteString -> PSM m s a b -> Either String (PSM m s a b)
loadJSON bs psm = fmap (`setState` psm) (Aeson.eitherDecode bs)

-- | Serialize a 'PSM''s current state to a compact lazy binary 'BL.ByteString'.
saveBinary :: Binary s => PSM m s a b -> BL.ByteString
saveBinary = Binary.encode . psmState

-- | Decode a binary snapshot and hot-restore it into an existing 'PSM'.
-- Rejects both malformed payloads and trailing unconsumed bytes.
loadBinary :: Binary s => BL.ByteString -> PSM m s a b -> Either String (PSM m s a b)
loadBinary bs psm =
  case Binary.decodeOrFail bs of
    Left (_, _, err) -> Left err
    Right (rest, _, s')
      | BL.null rest -> Right (setState s' psm)
      | otherwise    -> Left "loadBinary: trailing unconsumed bytes"

--------------------------------------------------------------------------------
-- Fast Existential Arrow: SomePSM
--------------------------------------------------------------------------------

-- | Existentially quantified 'PSM' providing standard 'Category', 'Arrow',
-- 'ArrowChoice', and 'ArrowLoop' instances.
--
-- Unlike recursive @SF a b = SF (a -> (SF a b, b))@, 'SomePSM' fuses composite
-- networks into a single flat 'PSM' state tuple at construction time and only
-- updates that state value on each step.
data SomePSM m a b = forall s. SomePSM !(PSM m s a b)

-- | Hide the storage parameter @s@ of a 'PSM' inside 'SomePSM'.
hidePSM :: PSM m s a b -> SomePSM m a b
hidePSM = SomePSM
{-# INLINE hidePSM #-}

-- | Step a 'SomePSM' on a single input.
stepSomePSM :: Monad m => SomePSM m a b -> a -> m (SomePSM m a b, b)
stepSomePSM (SomePSM psm) a = do
  (psm', b) <- stepPSM psm a
  pure (SomePSM psm', b)
{-# INLINE stepSomePSM #-}

-- | Execute a 'SomePSM' across a list of inputs.
execSomePSM :: Monad m => SomePSM m a b -> [a] -> m (SomePSM m a b, [b])
execSomePSM (SomePSM psm) xs = do
  (psm', ys) <- execPSM psm xs
  pure (SomePSM psm', ys)

-- | Execute a 'SomePSM' across a list of inputs and return only the outputs.
evalSomePSM :: Monad m => SomePSM m a b -> [a] -> m [b]
evalSomePSM (SomePSM psm) = evalPSM psm

-- | Pure specialization of 'stepSomePSM' for 'Identity'.
stepPureSomePSM :: SomePSM Identity a b -> a -> (SomePSM Identity a b, b)
stepPureSomePSM sp a = runIdentity (stepSomePSM sp a)
{-# INLINE stepPureSomePSM #-}

-- | Pure specialization of 'execSomePSM' for 'Identity'.
execPureSomePSM :: SomePSM Identity a b -> [a] -> (SomePSM Identity a b, [b])
execPureSomePSM sp xs = runIdentity (execSomePSM sp xs)

-- | Pure specialization of 'evalSomePSM' for 'Identity'.
evalPureSomePSM :: SomePSM Identity a b -> [a] -> [b]
evalPureSomePSM sp xs = runIdentity (evalSomePSM sp xs)

-- | Change the underlying effect monad of a 'SomePSM'.
hoistSomePSM :: (forall x. m x -> n x) -> SomePSM m a b -> SomePSM n a b
hoistSomePSM nat (SomePSM psm) = SomePSM (hoistPSM nat psm)

instance Functor m => Functor (SomePSM m a) where
  fmap f (SomePSM psm) = SomePSM (rmapPSM f psm)
  {-# INLINE fmap #-}

instance Monad m => Applicative (SomePSM m a) where
  pure b = SomePSM (constPSM b)
  {-# INLINE pure #-}
  SomePSM pf <*> SomePSM px =
    SomePSM (rmapPSM (uncurry ($)) (fanoutPSM pf px))
  {-# INLINE (<*>) #-}

instance Functor m => Profunctor (SomePSM m) where
  dimap f g (SomePSM psm) = SomePSM (dimapPSM f g psm)
  {-# INLINE dimap #-}
  lmap f (SomePSM psm) = SomePSM (lmapPSM f psm)
  {-# INLINE lmap #-}
  rmap g (SomePSM psm) = SomePSM (rmapPSM g psm)
  {-# INLINE rmap #-}

instance Functor m => Strong (SomePSM m) where
  first' (SomePSM psm) = SomePSM (firstPSM psm)
  {-# INLINE first' #-}
  second' (SomePSM psm) = SomePSM (secondPSM psm)
  {-# INLINE second' #-}

instance Applicative m => Choice (SomePSM m) where
  left' (SomePSM psm) = SomePSM (leftPSM psm)
  {-# INLINE left' #-}
  right' (SomePSM psm) = SomePSM (rightPSM psm)
  {-# INLINE right' #-}

instance Monad m => Category (SomePSM m) where
  id = SomePSM idPSM
  {-# INLINE id #-}
  SomePSM g . SomePSM f = SomePSM (composePSM g f)
  {-# INLINE (.) #-}

instance Monad m => Arrow (SomePSM m) where
  arr f = SomePSM (arrPSM f)
  {-# INLINE arr #-}
  first (SomePSM psm) = SomePSM (firstPSM psm)
  {-# INLINE first #-}
  second (SomePSM psm) = SomePSM (secondPSM psm)
  {-# INLINE second #-}
  SomePSM f *** SomePSM g = SomePSM (productPSM f g)
  {-# INLINE (***) #-}
  SomePSM f &&& SomePSM g = SomePSM (fanoutPSM f g)
  {-# INLINE (&&&) #-}

instance Monad m => ArrowChoice (SomePSM m) where
  left (SomePSM psm) = SomePSM (leftPSM psm)
  {-# INLINE left #-}
  right (SomePSM psm) = SomePSM (rightPSM psm)
  {-# INLINE right #-}
  SomePSM f +++ SomePSM g = SomePSM (sumPSM f g)
  {-# INLINE (+++) #-}
  SomePSM f ||| SomePSM g = SomePSM (faninPSM f g)
  {-# INLINE (|||) #-}

instance MonadFix m => ArrowLoop (SomePSM m) where
  loop (SomePSM psm) = SomePSM (loopPSM psm)
  {-# INLINE loop #-}

--------------------------------------------------------------------------------
-- Serializable Arrow: SnapPSM
--------------------------------------------------------------------------------

-- | Existentially quantified 'PSM' carrying JSON serialization witnesses
-- @(ToJSON s, FromJSON s)@.
--
-- Because @()@ and @(s0, s1)@ preserve 'ToJSON' and 'FromJSON', every network
-- built with 'Category', 'Arrow', 'ArrowChoice', 'ArrowLoop', or GHC @proc@
-- notation automatically supports whole-network JSON checkpointing and
-- hot-restoration without exposing internal composite state types in its
-- public signature.
data SnapPSM m a b = forall s. (ToJSON s, FromJSON s) => SnapPSM !(PSM m s a b)

-- | Wrap a 'PSM' with JSON-serializable state into a 'SnapPSM'.
snapPSM :: (ToJSON s, FromJSON s) => PSM m s a b -> SnapPSM m a b
snapPSM = SnapPSM
{-# INLINE snapPSM #-}

-- | Forget the serialization dictionary of a 'SnapPSM' to obtain a 'SomePSM'.
snapToSome :: SnapPSM m a b -> SomePSM m a b
snapToSome (SnapPSM psm) = SomePSM psm
{-# INLINE snapToSome #-}

-- | Step a 'SnapPSM' on a single input.
stepSnapPSM :: Monad m => SnapPSM m a b -> a -> m (SnapPSM m a b, b)
stepSnapPSM (SnapPSM psm) a = do
  (psm', b) <- stepPSM psm a
  pure (SnapPSM psm', b)
{-# INLINE stepSnapPSM #-}

-- | Execute a 'SnapPSM' across a list of inputs.
execSnapPSM :: Monad m => SnapPSM m a b -> [a] -> m (SnapPSM m a b, [b])
execSnapPSM (SnapPSM psm) xs = do
  (psm', ys) <- execPSM psm xs
  pure (SnapPSM psm', ys)

-- | Execute a 'SnapPSM' across a list of inputs and return only the outputs.
evalSnapPSM :: Monad m => SnapPSM m a b -> [a] -> m [b]
evalSnapPSM (SnapPSM psm) = evalPSM psm

-- | Pure specialization of 'stepSnapPSM' for 'Identity'.
stepPureSnapPSM :: SnapPSM Identity a b -> a -> (SnapPSM Identity a b, b)
stepPureSnapPSM sp a = runIdentity (stepSnapPSM sp a)
{-# INLINE stepPureSnapPSM #-}

-- | Pure specialization of 'execSnapPSM' for 'Identity'.
execPureSnapPSM :: SnapPSM Identity a b -> [a] -> (SnapPSM Identity a b, [b])
execPureSnapPSM sp xs = runIdentity (execSnapPSM sp xs)

-- | Pure specialization of 'evalSnapPSM' for 'Identity'.
evalPureSnapPSM :: SnapPSM Identity a b -> [a] -> [b]
evalPureSnapPSM sp xs = runIdentity (evalSnapPSM sp xs)

-- | Change the underlying effect monad of a 'SnapPSM'.
hoistSnapPSM :: (forall x. m x -> n x) -> SnapPSM m a b -> SnapPSM n a b
hoistSnapPSM nat (SnapPSM psm) = SnapPSM (hoistPSM nat psm)

-- | Unit-delay primitive directly lifted into 'SnapPSM' for @proc@ blocks.
snapDelay :: (Applicative m, ToJSON a, FromJSON a) => a -> SnapPSM m a a
snapDelay a0 = SnapPSM (delayPSM a0)

-- | Strict left-fold accumulator primitive lifted into 'SnapPSM'.
snapFoldl :: (Applicative m, ToJSON s, FromJSON s) => (s -> a -> s) -> s -> SnapPSM m a s
snapFoldl f s0 = SnapPSM (foldlPSM f s0)

-- | Event-hold primitive lifted into 'SnapPSM'.
snapHold :: (Applicative m, ToJSON a, FromJSON a) => a -> SnapPSM m (Maybe a) a
snapHold a0 = SnapPSM (holdPSM a0)

-- | Rising-edge detector lifted into 'SnapPSM'.
snapEdge :: Applicative m => SnapPSM m Bool (Maybe ())
snapEdge = SnapPSM edgePSM

-- | Snapshot the entire composite state tree of a 'SnapPSM' to an Aeson 'Value'.
checkpointValue :: SnapPSM m a b -> Value
checkpointValue (SnapPSM psm) = Aeson.toJSON (psmState psm)

-- | Snapshot the entire composite state tree of a 'SnapPSM' to JSON bytes.
checkpointJSON :: SnapPSM m a b -> BL.ByteString
checkpointJSON (SnapPSM psm) = saveJSON psm

-- | Hot-restore a 'SnapPSM' from an Aeson 'Value' produced by 'checkpointValue'.
restoreValue :: Value -> SnapPSM m a b -> Either String (SnapPSM m a b)
restoreValue val (SnapPSM psm) =
  case Aeson.fromJSON val of
    Aeson.Error err  -> Left err
    Aeson.Success s' -> Right (SnapPSM (setState s' psm))

-- | Hot-restore a 'SnapPSM' from JSON bytes produced by 'checkpointJSON'.
restoreJSON :: BL.ByteString -> SnapPSM m a b -> Either String (SnapPSM m a b)
restoreJSON bs (SnapPSM psm) =
  fmap SnapPSM (loadJSON bs psm)

instance Functor m => Functor (SnapPSM m a) where
  fmap f (SnapPSM psm) = SnapPSM (rmapPSM f psm)
  {-# INLINE fmap #-}

instance Monad m => Applicative (SnapPSM m a) where
  pure b = SnapPSM (constPSM b)
  {-# INLINE pure #-}
  SnapPSM pf <*> SnapPSM px =
    SnapPSM (rmapPSM (uncurry ($)) (fanoutPSM pf px))
  {-# INLINE (<*>) #-}

instance Functor m => Profunctor (SnapPSM m) where
  dimap f g (SnapPSM psm) = SnapPSM (dimapPSM f g psm)
  {-# INLINE dimap #-}
  lmap f (SnapPSM psm) = SnapPSM (lmapPSM f psm)
  {-# INLINE lmap #-}
  rmap g (SnapPSM psm) = SnapPSM (rmapPSM g psm)
  {-# INLINE rmap #-}

instance Functor m => Strong (SnapPSM m) where
  first' (SnapPSM psm) = SnapPSM (firstPSM psm)
  {-# INLINE first' #-}
  second' (SnapPSM psm) = SnapPSM (secondPSM psm)
  {-# INLINE second' #-}

instance Applicative m => Choice (SnapPSM m) where
  left' (SnapPSM psm) = SnapPSM (leftPSM psm)
  {-# INLINE left' #-}
  right' (SnapPSM psm) = SnapPSM (rightPSM psm)
  {-# INLINE right' #-}

instance Monad m => Category (SnapPSM m) where
  id = SnapPSM idPSM
  {-# INLINE id #-}
  SnapPSM g . SnapPSM f = SnapPSM (composePSM g f)
  {-# INLINE (.) #-}

instance Monad m => Arrow (SnapPSM m) where
  arr f = SnapPSM (arrPSM f)
  {-# INLINE arr #-}
  first (SnapPSM psm) = SnapPSM (firstPSM psm)
  {-# INLINE first #-}
  second (SnapPSM psm) = SnapPSM (secondPSM psm)
  {-# INLINE second #-}
  SnapPSM f *** SnapPSM g = SnapPSM (productPSM f g)
  {-# INLINE (***) #-}
  SnapPSM f &&& SnapPSM g = SnapPSM (fanoutPSM f g)
  {-# INLINE (&&&) #-}

instance Monad m => ArrowChoice (SnapPSM m) where
  left (SnapPSM psm) = SnapPSM (leftPSM psm)
  {-# INLINE left #-}
  right (SnapPSM psm) = SnapPSM (rightPSM psm)
  {-# INLINE right #-}
  SnapPSM f +++ SnapPSM g = SnapPSM (sumPSM f g)
  {-# INLINE (+++) #-}
  SnapPSM f ||| SnapPSM g = SnapPSM (faninPSM f g)
  {-# INLINE (|||) #-}

instance MonadFix m => ArrowLoop (SnapPSM m) where
  loop (SnapPSM psm) = SnapPSM (loopPSM psm)
  {-# INLINE loop #-}

--------------------------------------------------------------------------------
-- Time-Travel Recorder & Counterfactual Replay
--------------------------------------------------------------------------------

-- | Deterministic state-history recorder around a 'PSM' supporting step-indexed
-- rewinding and counterfactual branch execution.
data TimeTravel m s a b = TimeTravel
  { ttMachine    :: !(PSM m s a b)
  , ttStepIndex  :: !Int
  , ttMaxHistory :: !(Maybe Int)
  , ttHistory    :: !(Map Int s)
  }

instance Show s => Show (TimeTravel m s a b) where
  showsPrec d tt =
    showParen (d > 10) $
      showString "TimeTravel {step = "
        . shows (ttStepIndex tt)
        . showString ", state = "
        . shows (currentStateTT tt)
        . showString ", savedSteps = "
        . shows (historyStepsTT tt)
        . showString "}"

-- | Wrap a 'PSM' in an unbounded 'TimeTravel' recorder initialized at step @0@.
mkTimeTravel :: PSM m s a b -> TimeTravel m s a b
mkTimeTravel psm = TimeTravel
  { ttMachine    = psm
  , ttStepIndex  = 0
  , ttMaxHistory = Nothing
  , ttHistory    = Map.singleton 0 (psmState psm)
  }

-- | Wrap a 'PSM' in a bounded 'TimeTravel' recorder retaining at most
-- @max 1 maxSnapshots@ historical checkpoints (including the current step).
mkBoundedTimeTravel :: Int -> PSM m s a b -> TimeTravel m s a b
mkBoundedTimeTravel maxCap psm =
  let !cap = max 1 maxCap
  in TimeTravel
       { ttMachine    = psm
       , ttStepIndex  = 0
       , ttMaxHistory = Just cap
       , ttHistory    = Map.singleton 0 (psmState psm)
       }

-- | Step a 'TimeTravel' recorder by one input, recording the resulting state
-- at @currentStepTT + 1@ and evicting the oldest snapshot if bounded capacity
-- is exceeded.
stepTT :: Monad m => TimeTravel m s a b -> a -> m (TimeTravel m s a b, b)
stepTT tt a = do
  (psm', b) <- stepPSM (ttMachine tt) a
  let !nextIdx  = ttStepIndex tt + 1
      !inserted = Map.insert nextIdx (psmState psm') (ttHistory tt)
      !trimmed  = trimHistory (ttMaxHistory tt) inserted
      !tt'      = tt
        { ttMachine   = psm'
        , ttStepIndex = nextIdx
        , ttHistory   = trimmed
        }
  pure (tt', b)
  where
    trimHistory Nothing hist = hist
    trimHistory (Just cap) hist
      | Map.size hist <= cap = hist
      | otherwise            = trimHistory (Just cap) (Map.deleteMin hist)

-- | Execute a 'TimeTravel' recorder across a sequence of inputs.
execTT :: Monad m => TimeTravel m s a b -> [a] -> m (TimeTravel m s a b, [b])
execTT tt0 = go tt0 []
  where
    go !tt acc [] = pure (tt, reverse acc)
    go !tt acc (x : xs) = do
      (tt', b) <- stepTT tt x
      go tt' (b : acc) xs

-- | Return the current step index of a 'TimeTravel' recorder (starts at @0@).
currentStepTT :: TimeTravel m s a b -> Int
currentStepTT = ttStepIndex

-- | Return the current 'PSM' state of a 'TimeTravel' recorder.
currentStateTT :: TimeTravel m s a b -> s
currentStateTT = psmState . ttMachine

-- | List all retained checkpoint step indices in ascending order.
historyStepsTT :: TimeTravel m s a b -> [Int]
historyStepsTT = Map.keys . ttHistory

-- | Look up the saved state at a given historical step index without rewinding.
lookupStepStateTT :: Int -> TimeTravel m s a b -> Maybe s
lookupStepStateTT targetStep = Map.lookup targetStep . ttHistory

-- | Rewind a 'TimeTravel' recorder to an earlier retained @targetStep@,
-- pruning future history entries strictly greater than @targetStep@.
-- Returns 'Nothing' if @targetStep@ is absent (e.g. evicted or in the future).
rewindTo :: Int -> TimeTravel m s a b -> Maybe (TimeTravel m s a b)
rewindTo targetStep tt = do
  sTarget <- Map.lookup targetStep (ttHistory tt)
  let !pruned = Map.takeWhileAntitone (<= targetStep) (ttHistory tt)
  pure tt
    { ttMachine   = setState sTarget (ttMachine tt)
    , ttStepIndex = targetStep
    , ttHistory   = pruned
    }

-- | Rewind backwards by @delta@ steps (@delta >= 0@).
rewindBy :: Int -> TimeTravel m s a b -> Maybe (TimeTravel m s a b)
rewindBy delta tt
  | delta < 0 = Nothing
  | otherwise = rewindTo (ttStepIndex tt - delta) tt

-- | Fork a counterfactual timeline from @targetStep@ and replay @altInputs@
-- without affecting the original 'TimeTravel' value.
forkReplay
  :: Monad m
  => Int
  -> [a]
  -> TimeTravel m s a b
  -> m (Maybe (TimeTravel m s a b, [b]))
forkReplay targetStep altInputs tt =
  case rewindTo targetStep tt of
    Nothing  -> pure Nothing
    Just tt0 -> Just <$> execTT tt0 altInputs
