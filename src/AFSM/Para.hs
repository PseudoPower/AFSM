{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE RankNTypes #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Para
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (RankNTypes, BangPatterns)
--
-- Closure-free parameterized monadic Mealy machines ('PSM') forming a
-- @Para@ bicategory over explicit local state types.
--
-- Unlike 2016's recursive @TF s a b = TF (s -> a -> (SM s a b, b))@ and
-- @SFM m a b = SFM (a -> m (SFM m a b, b))@, stepping a 'PSM' updates
-- 'psmState' strictly in place without reallocating transition closures,
-- and expresses dynamic mode switching ('modePSM', 'switchPSM',
-- 'dSwitchPSM', 'rSwitchPSM') with 100% inspectable, serializable data.
-----------------------------------------------------------------------------

module AFSM.Para
  ( -- * Closure-Free Parameterized Monadic Mealy Machine
    PSM(..)
  , mkPSM
  , purePSM

    -- * Execution & Stepping
  , stepPSM
  , execPSM
  , evalPSM
  , stepPurePSM
  , execPurePSM
  , evalPurePSM

    -- * Stateless & Stateful Primitives
  , arrPSM
  , arrMPSM
  , idPSM
  , constPSM
  , delayPSM
  , accumPSM
  , foldlPSM
  , foldlDelayPSM

    -- * Event Primitives ('Maybe'-based, JSON/Binary ready)
  , holdPSM
  , iEdgePSM
  , edgePSM
  , filterPSM
  , mapFilterPSM
  , dropPSM
  , accumEventPSM
  , accumByEventPSM
  , gateEventPSM

    -- * @Para@ Bicategory Combinators
  , composePSM
  , (<<<<)
  , (>>>>)
  , firstPSM
  , secondPSM
  , productPSM
  , (****)
  , fanoutPSM
  , (&&&&)
  , leftPSM
  , rightPSM
  , sumPSM
  , (++++)
  , faninPSM
  , (||||)
  , loopPSM
  , hoistPSM
  , lmapPSM
  , rmapPSM
  , dimapPSM
  , restatePSM

    -- * Explicit-State Mode Switching (Closure-Free)
  , modePSM
  , pureModePSM
  , SwitchState(..)
  , switchPSM
  , dSwitchPSM
  , rSwitchPSM
  , drSwitchPSM

    -- * Optional Time Context (Dunai/BearRiver Style)
  , TimedPSM
  , stepTimedPSM
  , runTimedPSM
  , evalTimedPSM
  , liftUntimedPSM
  , askDeltaPSM
  , timePSM
  , integralPSM
  , everyPSM
  ) where

import Control.DeepSeq (NFData)
import Control.Monad.Fix (MonadFix(..))
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT(..), ask)
import Data.Aeson (FromJSON, ToJSON)
import Data.Binary (Binary)
import Data.Functor.Identity (Identity(..))
import Data.Profunctor (Choice(..), Profunctor(..), Strong(..))
import GHC.Generics (Generic)

infixr 3 ****
infixr 3 &&&&
infixr 2 ++++
infixr 2 ||||
infixr 1 >>>>, <<<<

-- | Construct a pair whose components are both evaluated to WHNF whenever the
-- outer pair is forced. Returning @strictPair s0' s1'@ lazily from transition
-- steps keeps feedback loops in 'loopPSM' non-strict during knot-tying while
-- guaranteeing that forcing 'psmState' after the step strictly evaluates every
-- nested sub-state in composite state trees.
strictPair :: a -> b -> (a, b)
strictPair !a !b = (a, b)
{-# INLINE strictPair #-}

--------------------------------------------------------------------------------
-- Core Representation
--------------------------------------------------------------------------------

-- | A closure-free parameterized monadic Mealy machine with explicit private
-- storage @s@, effect @m@, input @a@, and output @b@.
data PSM m s a b = PSM
  { psmState :: !s
  , psmStep  :: s -> a -> m (s, b)
  }

instance Show s => Show (PSM m s a b) where
  showsPrec d (PSM s _) =
    showParen (d > 10) $
      showString "PSM {psmState = " . shows s . showString "}"

-- | Construct a 'PSM' from a monadic transition function and initial state.
mkPSM :: (s -> a -> m (s, b)) -> s -> PSM m s a b
mkPSM step s0 = PSM s0 step
{-# INLINE mkPSM #-}

-- | Construct a 'PSM' from a pure transition function and initial state.
purePSM :: Applicative m => (s -> a -> (s, b)) -> s -> PSM m s a b
purePSM f s0 = PSM s0 (\s a -> pure (f s a))
{-# INLINE purePSM #-}

--------------------------------------------------------------------------------
-- Execution & Stepping
--------------------------------------------------------------------------------

-- | Step a 'PSM' with a single input, strictly updating 'psmState' without
-- reallocating 'psmStep'.
stepPSM :: Monad m => PSM m s a b -> a -> m (PSM m s a b, b)
stepPSM (PSM s step) a = do
  (s', b) <- step s a
  let !psm' = PSM s' step
  pure (psm', b)
{-# INLINE stepPSM #-}

-- | Execute a 'PSM' across a list of inputs, strictly updating state on every
-- tick without building state thunks.
execPSM :: Monad m => PSM m s a b -> [a] -> m (PSM m s a b, [b])
execPSM (PSM s0 step) = go s0 []
  where
    go !s acc [] = pure (PSM s step, reverse acc)
    go !s acc (x : xs) = do
      (s', b) <- step s x
      go s' (b : acc) xs

-- | Execute a 'PSM' across a list of inputs and return only the outputs.
evalPSM :: Monad m => PSM m s a b -> [a] -> m [b]
evalPSM psm xs = snd <$> execPSM psm xs
{-# INLINE evalPSM #-}

-- | Pure specialization of 'stepPSM' for 'Identity'.
stepPurePSM :: PSM Identity s a b -> a -> (PSM Identity s a b, b)
stepPurePSM psm a = runIdentity (stepPSM psm a)
{-# INLINE stepPurePSM #-}

-- | Pure specialization of 'execPSM' for 'Identity'.
execPurePSM :: PSM Identity s a b -> [a] -> (PSM Identity s a b, [b])
execPurePSM psm xs = runIdentity (execPSM psm xs)
{-# INLINE execPurePSM #-}

-- | Pure specialization of 'evalPSM' for 'Identity'.
evalPurePSM :: PSM Identity s a b -> [a] -> [b]
evalPurePSM psm xs = runIdentity (evalPSM psm xs)
{-# INLINE evalPurePSM #-}

--------------------------------------------------------------------------------
-- Instances
--------------------------------------------------------------------------------

instance Functor m => Functor (PSM m s a) where
  fmap = rmapPSM
  {-# INLINE fmap #-}

instance Monad m => Applicative (PSM m () a) where
  pure = constPSM
  {-# INLINE pure #-}
  PSM () stepF <*> PSM () stepX =
    PSM () $ \() a -> do
      ((), f) <- stepF () a
      ((), x) <- stepX () a
      pure ((), f x)
  {-# INLINE (<*>) #-}

instance Functor m => Profunctor (PSM m s) where
  dimap = dimapPSM
  {-# INLINE dimap #-}
  lmap = lmapPSM
  {-# INLINE lmap #-}
  rmap = rmapPSM
  {-# INLINE rmap #-}

instance Functor m => Strong (PSM m s) where
  first' = firstPSM
  {-# INLINE first' #-}
  second' = secondPSM
  {-# INLINE second' #-}

instance Applicative m => Choice (PSM m s) where
  left' = leftPSM
  {-# INLINE left' #-}
  right' = rightPSM
  {-# INLINE right' #-}

--------------------------------------------------------------------------------
-- Stateless & Stateful Primitives
--------------------------------------------------------------------------------

-- | Lift a pure function into a stateless 'PSM'.
arrPSM :: Applicative m => (a -> b) -> PSM m () a b
arrPSM f = PSM () (\() a -> pure ((), f a))
{-# INLINE arrPSM #-}

-- | Lift a Kleisli / monadic function into a stateless 'PSM'.
arrMPSM :: Functor m => (a -> m b) -> PSM m () a b
arrMPSM f = PSM () (\() a -> fmap ((,) ()) (f a))
{-# INLINE arrMPSM #-}

-- | Identity 'PSM'.
idPSM :: Applicative m => PSM m () a a
idPSM = arrPSM id
{-# INLINE idPSM #-}

-- | Constant 'PSM' emitting @b@ on every tick.
constPSM :: Applicative m => b -> PSM m () a b
constPSM b = PSM () (\() _ -> pure ((), b))
{-# INLINE constPSM #-}

-- | Unit-delay 'PSM': outputs the stored value from the previous tick (starting
-- with @a0@) and stores the current input for the next tick.
--
-- Non-strict in the input during the step so feedback loops via 'loopPSM' resolve
-- without @<<loop>>@, while 'psmState' forces the stored value once the step completes.
delayPSM :: Applicative m => a -> PSM m a a a
delayPSM a0 = PSM a0 (\s a -> pure (a, s))
{-# INLINE delayPSM #-}

-- | General pure stateful accumulator (synonym for 'purePSM').
accumPSM :: Applicative m => (s -> a -> (s, b)) -> s -> PSM m s a b
accumPSM = purePSM
{-# INLINE accumPSM #-}

-- | Left-fold accumulator that updates state @s' = f s a@ strictly and outputs @s'@.
foldlPSM :: Applicative m => (s -> a -> s) -> s -> PSM m s a s
foldlPSM f s0 = PSM s0 $ \s a ->
  let !s' = f s a
  in pure (s', s')
{-# INLINE foldlPSM #-}

-- | Delayed left-fold accumulator that outputs current @s@ first and updates
-- next state to @f s a@.
foldlDelayPSM :: Applicative m => (s -> a -> s) -> s -> PSM m s a s
foldlDelayPSM f s0 = PSM s0 (\s a -> pure (f s a, s))
{-# INLINE foldlDelayPSM #-}

--------------------------------------------------------------------------------
-- Event Primitives (Maybe-based)
--------------------------------------------------------------------------------

-- | Hold the most recent 'Just' event value, starting with @a0@.
holdPSM :: Applicative m => a -> PSM m a (Maybe a) a
holdPSM a0 = PSM a0 $ \s ma -> case ma of
  Just a' -> pure (a', a')
  Nothing -> pure (s, s)

-- | Rising-edge detector ('False' to 'True') with configurable initial boolean state.
iEdgePSM :: Applicative m => Bool -> PSM m Bool Bool (Maybe ())
iEdgePSM prev0 = PSM prev0 $ \prev cur ->
  pure (cur, if not prev && cur then Just () else Nothing)

-- | Rising-edge detector ('False' to 'True') starting from 'False'.
edgePSM :: Applicative m => PSM m Bool Bool (Maybe ())
edgePSM = iEdgePSM False

-- | Emit @Just a@ when the predicate holds, and 'Nothing' otherwise.
filterPSM :: Applicative m => (a -> Bool) -> PSM m () a (Maybe a)
filterPSM p = arrPSM (\a -> if p a then Just a else Nothing)

-- | Stateless partial map (synonym for 'arrPSM' targeting 'Maybe').
mapFilterPSM :: Applicative m => (a -> Maybe b) -> PSM m () a (Maybe b)
mapFilterPSM = arrPSM

-- | Drop consecutive duplicate inputs, emitting @Just a@ only when the input changes.
dropPSM :: (Applicative m, Eq a) => PSM m (Maybe a) a (Maybe a)
dropPSM = PSM Nothing $ \mPrev a -> case mPrev of
  Just prev | prev == a -> pure (mPrev, Nothing)
  _ -> let !next = Just a in pure (next, next)

-- | Update state whenever a function-carrying event @Just f@ arrives, emitting
-- @Just s'@ on event ticks and 'Nothing' otherwise.
accumEventPSM :: Applicative m => s -> PSM m s (Maybe (s -> s)) (Maybe s)
accumEventPSM s0 = PSM s0 $ \s mf -> case mf of
  Nothing -> pure (s, Nothing)
  Just f  -> let !s' = f s in pure (s', Just s')

-- | Update state using a step function whenever @Just a@ arrives, emitting
-- @Just s'@ on event ticks and 'Nothing' otherwise.
accumByEventPSM :: Applicative m => (s -> a -> s) -> s -> PSM m s (Maybe a) (Maybe s)
accumByEventPSM f s0 = PSM s0 $ \s ma -> case ma of
  Nothing -> pure (s, Nothing)
  Just a  -> let !s' = f s a in pure (s', Just s')

-- | Gate an arbitrary 'PSM' so it steps only when @Just a@ arrives.
gateEventPSM :: Applicative m => PSM m s a b -> PSM m s (Maybe a) (Maybe b)
gateEventPSM (PSM s0 step0) = PSM s0 $ \s ma -> case ma of
  Nothing -> pure (s, Nothing)
  Just a  -> fmap (\(s', b) -> (s', Just b)) (step0 s a)

--------------------------------------------------------------------------------
-- Para Bicategory Combinators
--------------------------------------------------------------------------------

-- | Right-to-left sequential composition in the @Para@ bicategory, preserving
-- the exact composite state @(s0, s1)@.
composePSM :: Monad m => PSM m s1 b c -> PSM m s0 a b -> PSM m (s0, s1) a c
composePSM (PSM s1Init step1) (PSM s0Init step0) =
  PSM (strictPair s0Init s1Init) $ \(s0, s1) a -> do
    (s0', b) <- step0 s0 a
    (s1', c) <- step1 s1 b
    pure (strictPair s0' s1', c)
{-# INLINE composePSM #-}

-- | Right-to-left sequential composition (synonym for 'composePSM').
(<<<<) :: Monad m => PSM m s1 b c -> PSM m s0 a b -> PSM m (s0, s1) a c
(<<<<) = composePSM
{-# INLINE (<<<<) #-}

-- | Left-to-right sequential composition preserving @(s0, s1)@.
(>>>>) :: Monad m => PSM m s0 a b -> PSM m s1 b c -> PSM m (s0, s1) a c
f >>>> g = composePSM g f
{-# INLINE (>>>>) #-}

-- | Apply a 'PSM' to the first component of a pair (lazy in the input tuple to
-- support feedback loops).
firstPSM :: Functor m => PSM m s a b -> PSM m s (a, c) (b, c)
firstPSM (PSM s0 step0) =
  PSM s0 $ \s ~(a, c) ->
    fmap (\(s', b) -> (s', (b, c))) (step0 s a)
{-# INLINE firstPSM #-}

-- | Apply a 'PSM' to the second component of a pair (lazy in the input tuple to
-- support feedback loops).
secondPSM :: Functor m => PSM m s a b -> PSM m s (c, a) (c, b)
secondPSM (PSM s0 step0) =
  PSM s0 $ \s ~(c, a) ->
    fmap (\(s', b) -> (s', (c, b))) (step0 s a)
{-# INLINE secondPSM #-}

-- | Parallel product composition of two machines with independent states @(s0, s1)@.
productPSM :: Monad m => PSM m s0 a b -> PSM m s1 c d -> PSM m (s0, s1) (a, c) (b, d)
productPSM (PSM s0Init step0) (PSM s1Init step1) =
  PSM (strictPair s0Init s1Init) $ \(s0, s1) ~(a, c) -> do
    (s0', b) <- step0 s0 a
    (s1', d) <- step1 s1 c
    pure (strictPair s0' s1', (b, d))
{-# INLINE productPSM #-}

-- | Infix parallel product (synonym for 'productPSM').
(****) :: Monad m => PSM m s0 a b -> PSM m s1 c d -> PSM m (s0, s1) (a, c) (b, d)
(****) = productPSM
{-# INLINE (****) #-}

-- | Fanout composition feeding the same input to two machines with states @(s0, s1)@.
fanoutPSM :: Monad m => PSM m s0 a b -> PSM m s1 a c -> PSM m (s0, s1) a (b, c)
fanoutPSM (PSM s0Init step0) (PSM s1Init step1) =
  PSM (strictPair s0Init s1Init) $ \(s0, s1) a -> do
    (s0', b) <- step0 s0 a
    (s1', c) <- step1 s1 a
    pure (strictPair s0' s1', (b, c))
{-# INLINE fanoutPSM #-}

-- | Infix fanout (synonym for 'fanoutPSM').
(&&&&) :: Monad m => PSM m s0 a b -> PSM m s1 a c -> PSM m (s0, s1) a (b, c)
(&&&&) = fanoutPSM
{-# INLINE (&&&&) #-}

-- | Run a 'PSM' on 'Left' inputs and pass 'Right' inputs through unchanged.
leftPSM :: Applicative m => PSM m s a b -> PSM m s (Either a c) (Either b c)
leftPSM (PSM s0 step0) =
  PSM s0 $ \s eac -> case eac of
    Left a  -> fmap (\(s', b) -> (s', Left b)) (step0 s a)
    Right c -> pure (s, Right c)
{-# INLINE leftPSM #-}

-- | Run a 'PSM' on 'Right' inputs and pass 'Left' inputs through unchanged.
rightPSM :: Applicative m => PSM m s a b -> PSM m s (Either c a) (Either c b)
rightPSM (PSM s0 step0) =
  PSM s0 $ \s eca -> case eca of
    Left c  -> pure (s, Left c)
    Right a -> fmap (\(s', b) -> (s', Right b)) (step0 s a)
{-# INLINE rightPSM #-}

-- | Disjoint choice composition over 'Either', stepping only the active branch's state.
sumPSM :: Applicative m => PSM m s0 a b -> PSM m s1 c d -> PSM m (s0, s1) (Either a c) (Either b d)
sumPSM (PSM s0Init step0) (PSM s1Init step1) =
  PSM (strictPair s0Init s1Init) $ \(s0, s1) eac -> case eac of
    Left a  -> fmap (\(s0', b) -> (strictPair s0' s1, Left b)) (step0 s0 a)
    Right c -> fmap (\(s1', d) -> (strictPair s0 s1', Right d)) (step1 s1 c)
{-# INLINE sumPSM #-}

-- | Infix choice sum (synonym for 'sumPSM').
(++++) :: Applicative m => PSM m s0 a b -> PSM m s1 c d -> PSM m (s0, s1) (Either a c) (Either b d)
(++++) = sumPSM
{-# INLINE (++++) #-}

-- | Fanin composition over 'Either', merging outputs of type @c@.
faninPSM :: Applicative m => PSM m s0 a c -> PSM m s1 b c -> PSM m (s0, s1) (Either a b) c
faninPSM (PSM s0Init step0) (PSM s1Init step1) =
  PSM (strictPair s0Init s1Init) $ \(s0, s1) eab -> case eab of
    Left a  -> fmap (\(s0', c) -> (strictPair s0' s1, c)) (step0 s0 a)
    Right b -> fmap (\(s1', c) -> (strictPair s0 s1', c)) (step1 s1 b)
{-# INLINE faninPSM #-}

-- | Infix choice fanin (synonym for 'faninPSM').
(||||) :: Applicative m => PSM m s0 a c -> PSM m s1 b c -> PSM m (s0, s1) (Either a b) c
(||||) = faninPSM
{-# INLINE (||||) #-}

-- | Monadic feedback loop ('MonadFix') tying output wire @c@ back to input wire @c@.
--
-- Uses irrefutable knot-tying so 'delayPSM' and 'foldlDelayPSM' feedback paths
-- work in 'Identity', 'IO', 'ReaderT', 'Maybe', etc. without @<<loop>>@.
loopPSM :: MonadFix m => PSM m s (a, c) (b, c) -> PSM m s a b
loopPSM (PSM s0 step0) =
  PSM s0 $ \s a -> do
    (s', ~(b, _)) <- mfix $ \ ~(_, ~(_, c)) -> step0 s (a, c)
    pure (s', b)
{-# INLINE loopPSM #-}

-- | Change the underlying monad of a 'PSM' via a natural transformation
-- (e.g., lifting @PSM Identity@ into @PSM IO@ or @TimedPSM d m@).
hoistPSM :: (forall x. m x -> n x) -> PSM m s a b -> PSM n s a b
hoistPSM nat (PSM s0 step0) = PSM s0 (\s a -> nat (step0 s a))
{-# INLINE hoistPSM #-}

-- | Contravariant input mapping without adding state.
lmapPSM :: (a' -> a) -> PSM m s a b -> PSM m s a' b
lmapPSM f (PSM s0 step0) = PSM s0 (\s a' -> step0 s (f a'))
{-# INLINE lmapPSM #-}

-- | Covariant output mapping without adding state.
rmapPSM :: Functor m => (b -> b') -> PSM m s a b -> PSM m s a b'
rmapPSM g (PSM s0 step0) = PSM s0 (\s a -> fmap (\(s', b) -> (s', g b)) (step0 s a))
{-# INLINE rmapPSM #-}

-- | Profunctor dimap on input and output without adding state.
dimapPSM :: Functor m => (a' -> a) -> (b -> b') -> PSM m s a b -> PSM m s a' b'
dimapPSM f g (PSM s0 step0) =
  PSM s0 (\s a' -> fmap (\(s', b) -> (s', g b)) (step0 s (f a')))
{-# INLINE dimapPSM #-}

-- | Reindex the state parameter via an isomorphism @(s -> t, t -> s)@
-- (a 2-isomorphism in the @Para@ bicategory).
restatePSM :: Functor m => (s -> t) -> (t -> s) -> PSM m s a b -> PSM m t a b
restatePSM toT fromT (PSM s0 step0) =
  PSM (toT s0) (\t a -> fmap (\(s', b) -> (toT s', b)) (step0 (fromT t) a))
{-# INLINE restatePSM #-}

--------------------------------------------------------------------------------
-- Explicit-State Mode Switching (Closure-Free)
--------------------------------------------------------------------------------

-- | Construct an explicit multi-mode state machine whose discrete control mode
-- @mode@ and extended data storage @s@ are both inspectable, serializable data.
modePSM
  :: Functor m
  => (mode -> s -> a -> m (mode, s, b))
  -> mode
  -> s
  -> PSM m (mode, s) a b
modePSM stepMode mode0 s0 =
  PSM (strictPair mode0 s0) $ \(mode, s) a ->
    fmap (\(mode', s', b) -> (strictPair mode' s', b)) (stepMode mode s a)

-- | Pure specialization of 'modePSM'.
pureModePSM
  :: Applicative m
  => (mode -> s -> a -> (mode, s, b))
  -> mode
  -> s
  -> PSM m (mode, s) a b
pureModePSM f mode0 s0 =
  modePSM (\mode s a -> pure (f mode s a)) mode0 s0

-- | Serializable sum state for two-phase event-switched machines ('switchPSM'
-- and 'dSwitchPSM').
data SwitchState s0 s1
  = InFirst !s0
  | InSecond !s1
  deriving (Eq, Ord, Show, Read, Generic)

instance (ToJSON s0, ToJSON s1) => ToJSON (SwitchState s0 s1)
instance (FromJSON s0, FromJSON s1) => FromJSON (SwitchState s0 s1)
instance (Binary s0, Binary s1) => Binary (SwitchState s0 s1)
instance (NFData s0, NFData s1) => NFData (SwitchState s0 s1)

-- | Immediate event-triggered mode switch (Yampa @switch@ semantics),
-- completely free of function-pointer state:
--
-- Runs the first machine while its event output is 'Nothing'. On the tick where
-- @Just e@ is emitted, initializes @s1 = mkS1 e@ and immediately runs the
-- second step function on the current input @a@.
switchPSM
  :: Monad m
  => PSM m s0 a (b, Maybe e)
  -> (e -> s1)
  -> (s1 -> a -> m (s1, b))
  -> PSM m (SwitchState s0 s1) a b
switchPSM (PSM s0Init step0) mkS1 step1 =
  PSM (InFirst s0Init) $ \st a -> case st of
    InFirst s0 -> do
      (s0', (b0, me)) <- step0 s0 a
      case me of
        Nothing -> pure (InFirst s0', b0)
        Just e  -> do
          let !s1Init = mkS1 e
          (s1', b1) <- step1 s1Init a
          pure (InSecond s1', b1)
    InSecond s1 -> do
      (s1', b1) <- step1 s1 a
      pure (InSecond s1', b1)

-- | Delayed / decoupled event-triggered mode switch (Yampa @dSwitch@ semantics):
--
-- On the tick where @Just e@ is emitted, outputs @b0@ from the first machine
-- and transitions state to @InSecond (mkS1 e)@ so the second machine takes over
-- starting on the next tick.
--
-- Because the first machine's event @me@ is scrutinized before returning @b0@
-- (and @mkS1 e@ is forced to WHNF), this breaks instantaneous dependency of the
-- __second__ machine on the current input @a@ during the switch tick, but does
-- __not__ break a 'loopPSM' cycle where @me@ itself depends instantaneously on
-- @b0@.
dSwitchPSM
  :: Monad m
  => PSM m s0 a (b, Maybe e)
  -> (e -> s1)
  -> (s1 -> a -> m (s1, b))
  -> PSM m (SwitchState s0 s1) a b
dSwitchPSM (PSM s0Init step0) mkS1 step1 =
  PSM (InFirst s0Init) $ \st a -> case st of
    InFirst s0 -> do
      (s0', (b0, me)) <- step0 s0 a
      case me of
        Nothing -> pure (InFirst s0', b0)
        Just e  ->
          let !s1Init = mkS1 e
          in pure (InSecond s1Init, b0)
    InSecond s1 -> do
      (s1', b1) <- step1 s1 a
      pure (InSecond s1', b1)

-- | Recurring closure-free mode switch: whenever @Just e@ arrives alongside
-- input @a@, transitions @(mode, s)@ via @onSwitch e mode s@ before stepping
-- the newly active mode on @a@.
rSwitchPSM
  :: Monad m
  => (mode -> s -> a -> m (s, b))
  -> (e -> mode -> s -> (mode, s))
  -> mode
  -> s
  -> PSM m (mode, s) (a, Maybe e) b
rSwitchPSM stepMode onSwitch mode0 s0 =
  PSM (strictPair mode0 s0) $ \(mode, s) (a, me) -> do
    let !(mode1, s1) = case me of
          Nothing -> (mode, s)
          Just e  ->
            let (m', sNew) = onSwitch e mode s
            in strictPair m' sNew
    (s2, b) <- stepMode mode1 s1 a
    pure (strictPair mode1 s2, b)

-- | Delayed recurring closure-free mode switch: steps the current mode on @a@
-- first, then applies @onSwitch e@ if @Just e@ arrived so the new mode takes
-- effect on the next tick.
drSwitchPSM
  :: Monad m
  => (mode -> s -> a -> m (s, b))
  -> (e -> mode -> s -> (mode, s))
  -> mode
  -> s
  -> PSM m (mode, s) (a, Maybe e) b
drSwitchPSM stepMode onSwitch mode0 s0 =
  PSM (strictPair mode0 s0) $ \(mode, s) (a, me) -> do
    (s1, b) <- stepMode mode s a
    let !nextPair = case me of
          Nothing -> strictPair mode s1
          Just e  ->
            let (m', sNew) = onSwitch e mode s1
            in strictPair m' sNew
    pure (nextPair, b)

--------------------------------------------------------------------------------
-- Optional Time Context (Dunai / BearRiver Style)
--------------------------------------------------------------------------------

-- | A 'PSM' running in a 'ReaderT' time-delta (@dt :: d@) context, proving
-- AFSM's 2016 design thesis that continuous/discrete time is an optional effect
-- rather than a mandatory baked-in parameter.
type TimedPSM d m s a b = PSM (ReaderT d m) s a b

-- | Step a 'TimedPSM' with time delta @dt@ and input @a@.
stepTimedPSM :: Monad m => TimedPSM d m s a b -> d -> a -> m (TimedPSM d m s a b, b)
stepTimedPSM psm dt a = runReaderT (stepPSM psm a) dt

-- | Run a 'TimedPSM' over a sequence of @(dt, input)@ samples.
runTimedPSM :: Monad m => TimedPSM d m s a b -> [(d, a)] -> m (TimedPSM d m s a b, [b])
runTimedPSM (PSM s0 step) = go s0 []
  where
    go !s acc [] = pure (PSM s step, reverse acc)
    go !s acc ((dt, a) : rest) = do
      (s', b) <- runReaderT (step s a) dt
      go s' (b : acc) rest

-- | Run a 'TimedPSM' over @(dt, input)@ samples and return only the outputs.
evalTimedPSM :: Monad m => TimedPSM d m s a b -> [(d, a)] -> m [b]
evalTimedPSM psm samples = snd <$> runTimedPSM psm samples

-- | Lift an untimed 'PSM' into 'TimedPSM'.
liftUntimedPSM :: Monad m => PSM m s a b -> TimedPSM d m s a b
liftUntimedPSM = hoistPSM lift

-- | Observe the current tick's time delta @dt@.
askDeltaPSM :: Monad m => TimedPSM d m () a d
askDeltaPSM = arrMPSM (const ask)

-- | Accumulate total elapsed time (@t = sum dt@), starting from @0@.
timePSM :: (Monad m, Num d) => TimedPSM d m d a d
timePSM = PSM 0 $ \t _ -> do
  dt <- ask
  let !t' = t + dt
  pure (t', t')

-- | Rectangular numerical integrator (@x(t) = x0 + sum (v * dt)@).
integralPSM :: (Monad m, Num d) => d -> TimedPSM d m d d d
integralPSM x0 = PSM x0 $ \acc v -> do
  dt <- ask
  let !acc' = acc + v * dt
  pure (acc', acc')

-- | Periodic timer emitting at most one @Just ()@ per tick whenever elapsed
-- time crosses @period@, preserving fractional phase remainder across ticks.
--
-- Uses O(log(dt \/ period)) exponential phase wrapping without requiring 'Real'
-- or 'Fractional', ignores non-positive @dt@ to keep elapsed phase
-- non-negative, and resets phase to @0@ if IEEE-754 precision loss prevents
-- subtraction from shrinking @x@.
everyPSM :: (Monad m, Ord d, Num d) => d -> TimedPSM d m d a (Maybe ())
everyPSM period = PSM 0 $ \elapsed _ -> do
  dt <- ask
  if period <= 0
    then pure (elapsed, Nothing)
    else do
      let !acc = if dt > 0 then elapsed + dt else elapsed
      if acc >= period
        then let !remPhase = wrapPhase acc in pure (remPhase, Just ())
        else pure (acc, Nothing)
  where
    wrapPhase !x
      | x < period = x
      | otherwise  =
          let !step = largestPow2 period x
              !x'   = x - step
          in if x' < x
               then wrapPhase x'
               else 0

    largestPow2 !p !target
      | let !p2 = p + p
      , p2 > p && p2 <= target = largestPow2 p2 target
      | otherwise              = p
