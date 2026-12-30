{-# OPTIONS_GHC -Wno-orphans #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  Control.AFSM.Core
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016,
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
-----------------------------------------------------------------------------

module Control.AFSM.Core where

import Control.Monad

import Control.AFSM.CoreType

infixr 3 ****
infixr 3 &&&&
infixr 2 ++++
infixr 2 ||||
infixr 1 >>>>, <<<<
infixr 1 ^>>>, >>>^
infixr 1 ^<<<, <<<^


-- | Source
--   There are two kinds of source.
--   First one is using the output of `SM s a a` as its input, then it becomes a perpetual motion, :)
--   Second one is a SM which ignore its input, and output something based on its storage.
--   The second one is easier to understand and use.

-- | build a source, for example:
--   buildSrc $ foldlDelaySM (const (+1)) 0
--     [0..]
--   buildSrc $ foldlDelaySM (+) 1
--     [1, 2, 4, 8, ...]
buildSrc :: SM s a a -> [a]
buildSrc sm = a:(buildSrc sm')
  where
    (sm', a) = step sm a

-- | build a simple source, which ignore the inputs
--     fibsSM :: SM (Int, Int) () Int
--     fibsSM = simpleSM (\(a, b) () -> ((b, a+b), a)) (0, 1)
--     take 10 $ simpleSrc fibsSM
--       [0,1,1,2,3, ...]
simpleSrc :: SM s () a -> [a]
simpleSrc sm = a:(simpleSrc sm')
  where
    (sm', a) = step sm ()

-- Basic State Machines

-- | build a SM which just output its input
idSM :: SM () a a
idSM = newSM (\_ a -> (idSM, a)) ()

-- | build a SM which always return b
constSM :: b -> SM () a b
constSM b = newSM f ()
  where
    f _ _ = ((constSM b), b)

-- | delay the input with given value.
-- delaySM = foldlDelaySM (const id)
delaySM :: a -> SM a a a
delaySM a = newSM f a
  where
    f s' a' = ((newSM f a'), s')

-- | build a SM from a function
arrSM :: (a -> b) -> SM () a b
arrSM f = newSM (\_ a -> (arrSM f, f a)) ()

-- | the same with foldl
foldlSM :: (s -> a -> s) -> s -> SM s a s
foldlSM f s = newSM f' s
  where
    f' s' a' = (newSM f' s'', s'')
      where
        s'' = f s' a'

-- | the difference from foldlSM is it output the storage first.
foldlDelaySM :: (s -> a -> s) -> s -> SM s a s
foldlDelaySM f s = newSM f' s
  where
    f' s' a' = (newSM f' s'', s')
      where
        s'' = f s' a'

-- | Hold the latest value from an 'Event' stream, starting with the given initial value.
holdSM :: a -> SM a (Event a) a
holdSM a0 = simpleSM f a0
  where
    f _ (Event a') = (a', a')
    f s _          = (s, s)

-- | Filter inputs using a predicate, emitting 'Event' when satisfied and 'NoEvent' otherwise.
filterSM :: (a -> Bool) -> SM () a (Event a)
filterSM chk = arrSM (\a -> if chk a then Event a else NoEvent)

-- | Drop consecutive duplicate values, emitting 'Event' only when the input changes.
dropSM :: Eq a => SM (Event a) a (Event a)
dropSM = simpleSM f NoEvent
  where
    f (Event prev) a'
      | prev == a' = (Event prev, NoEvent)
      | otherwise  = (Event a', Event a')
    f _ a' = (Event a', Event a')

-- | Detect rising edges ('False' to 'True') with configurable initial state.
iEdgeSM :: Bool -> SM Bool Bool (Event ())
iEdgeSM prev0 = simpleSM (\prev cur -> (cur, if not prev && cur then Event () else NoEvent)) prev0

-- | Detect rising edges ('False' to 'True'), starting from 'False'.
edgeSM :: SM Bool Bool (Event ())
edgeSM = iEdgeSM False


-- High order functions

-- | absorb a function.
--     absorbR sm f = absorbRSM sm (arrSM f)
--     absorbL f sm = absorbLSM (arrSM f) sm
absorbR :: SM s a b -> (b -> c) -> SM s a c
absorbR (SM (TF f0) s0) f1 = newSM (f2 f0) s0
  where
    f2 g0 s a = (newSM (f2 f0') s', f1 b)
      where
        (SM (TF f0') s', b) = g0 s a

absorbL :: (a -> b) -> SM s b c -> SM s a c
absorbL f0 (SM (TF f1) s0) = newSM (f2 f1) s0
  where
    f2 g1 s a = (newSM (f2 f1') s', c)
      where
        (SM (TF f1') s', c) = g1 s (f0 a)

(^>>>) :: (a -> b) -> SM s b c -> SM s a c
(^>>>) = absorbL

(>>>^) :: SM s a b -> (b -> c) -> SM s a c
(>>>^) = absorbR

(<<<^) :: SM s b c -> (a -> b) -> SM s a c
(<<<^) = flip absorbL

(^<<<) :: (b -> c) -> SM s a b -> SM s a c
(^<<<) = flip absorbR

-- Category instance

-- idSM

-- | compose two SM and merge their storage.
composeSM :: SM s1 b c -> SM s0 a b -> SM (s0, s1) a c
composeSM (SM (TF f1) s1Init) (SM (TF f0) s0Init) = newSM (f2 f0 f1) (s0Init, s1Init)
  where
    f2 g0 g1 (s0, s1) a = (newSM (f2 f0' f1') (s0', s1'), c)
      where
        (SM (TF f0') s0', b) = g0 s0 a
        (SM (TF f1') s1', c) = g1 s1 b

-- | Right-to-left composition
(<<<<) :: SM s1 b c -> SM s0 a b -> SM (s0, s1) a c
(<<<<) = composeSM

-- | Left-to-right composition
(>>>>) :: SM s0 a b -> SM s1 b c -> SM (s0, s1) a c
f >>>> g = composeSM g f


-- Arrow instance

-- arrSM


firstSM :: SM s a b -> SM s (a, c) (b, c)
firstSM (SM (TF f0) s0) = newSM (f1 f0) s0
  where
    f1 g s ~(a, c) = (newSM (f1 f') s', (b, c))
      where
        (~(SM (TF f') s'), b) = g s a

secondSM :: SM s a b -> SM s (c, a) (c, b)
secondSM (SM (TF f0) s0) = newSM (f1 f0) s0
  where
    f1 g s ~(c, a) = (newSM (f1 f') s', (c, b))
      where
        (~(SM (TF f') s'), b) = g s a

productSM :: SM s0 a b -> SM s1 c d -> SM (s0, s1) (a, c) (b, d)
productSM (SM (TF f0) s0Init) (SM (TF f1) s1Init) = newSM (f2 f0 f1) (s0Init, s1Init)
  where
    f2 g0 g1 (s0, s1) ~(a, c) = (newSM (f2 f0' f1') (s0', s1'), (b, d))
      where
        (~(SM (TF f0') s0'), b) = g0 s0 a
        (~(SM (TF f1') s1'), d) = g1 s1 c

fanoutSM :: SM s0 a b -> SM s1 a c -> SM (s0, s1) a (b, c)
fanoutSM (SM (TF f0) s0Init) (SM (TF f1) s1Init) = newSM (f2 f0 f1) (s0Init, s1Init)
  where
    f2 g0 g1 (s0, s1) a = (newSM (f2 f0' f1') (s0', s1'), (b, c))
      where
        (~(SM (TF f0') s0'), b) = g0 s0 a
        (~(SM (TF f1') s1'), c) = g1 s1 a

(****) :: SM s0 a b -> SM s1 c d -> SM (s0, s1) (a, c) (b, d)
(****) = productSM

(&&&&) :: SM s0 a b -> SM s1 a c -> SM (s0, s1) a (b, c)
(&&&&) = fanoutSM

{-
firstSM :: SM s a b -> SM s (a, c) (b, c)
firstSM sm = absorb (\(a, c) -> a) (\(a, c) b -> (b, c)) sm

secondSM :: SM s a b -> SM s (c, a) (c, b)
secondSM sm = absorb (\(c, a) -> a) (\(c, a) b -> (c, b)) sm

(****) :: SM s0 a b -> SM s1 c d -> SM (s0, s1) (a, c) (b, d)
(****) sm0 sm1 = merge (\(a, c) -> (a, c)) (\a b d -> (b, d)) sm0 sm1

(&&&&) :: SM s0 a b -> SM s1 a c -> SM (s0, s1) a (b, c)
(&&&&) sm0 sm1 = merge (\a -> (a, a)) (\a b0 b1 -> (b0, b1)) sm0 sm1
-}

-- ArrowChoice instance

leftSM :: SM s a b -> SM s (Either a c) (Either b c)
leftSM (SM (TF f0) s0) = newSM (f1 f0) s0
  where
    f1 g s (Right c) = (newSM (f1 g) s, Right c)
    f1 g s (Left a)  = (newSM (f1 f0') s', Left b)
      where
        (SM (TF f0') s', b) = g s a

rightSM :: SM s a b -> SM s (Either c a) (Either c b)
rightSM (SM (TF f0) s0) = newSM (f1 f0) s0
  where
    f1 g s (Left c)  = (newSM (f1 g) s, Left c)
    f1 g s (Right a) = (newSM (f1 f0') s', Right b)
      where
        (SM (TF f0') s', b) = g s a

sumSM :: SM s0 a b -> SM s1 c d -> SM (s0, s1) (Either a c) (Either b d)
sumSM (SM (TF f0) s0Init) (SM (TF f1) s1Init) = newSM (f2 f0 f1) (s0Init, s1Init)
  where
    f2 g0 g1 (s0, s1) (Left a)  = let (SM (TF f0') s0', b) = g0 s0 a in (newSM (f2 f0' g1) (s0', s1), Left b)
    f2 g0 g1 (s0, s1) (Right c) = let (SM (TF f1') s1', d) = g1 s1 c in (newSM (f2 g0 f1') (s0, s1'), Right d)

faninSM :: SM s0 a c -> SM s1 b c -> SM (s0, s1) (Either a b) c
faninSM (SM (TF f0) s0Init) (SM (TF f1) s1Init) = newSM (f2 f0 f1) (s0Init, s1Init)
  where
    f2 g0 g1 (s0, s1) (Left a)  = let (SM (TF f0') s0', c) = g0 s0 a in (newSM (f2 f0' g1) (s0', s1), c)
    f2 g0 g1 (s0, s1) (Right b) = let (SM (TF f1') s1', c) = g1 s1 b in (newSM (f2 g0 f1') (s0, s1'), c)


(++++) :: SM s0 a b -> SM s1 c d -> SM (s0, s1) (Either a c) (Either b d)
(++++) = sumSM

(||||) :: SM s0 a c -> SM s1 b c -> SM (s0, s1) (Either a b) c
(||||) = faninSM

-- ArrowLoop

loopSM :: SM s (a, c) (b, c) -> SM s a b
loopSM (SM (TF f0) s0) = newSM (f1 f0) s0
  where
    f1 g0 s a = (newSM (f1 f0') s', b)
      where
        (~(SM (TF f0') s'), ~(b, c)) = g0 s (a, c)




-- | converts SM a b -> SM [a] [b], it is very useful to compose SM a [b] and SM b c to SM a [c].
execSM :: SM s a b -> SM s [a] [b]
execSM (SM (TF f0) s0) = newSM (f1 f0) s0
  where
    f1 g s xs = (newSM (f1 f') s', bs)
      where
        (SM (TF f') s', bs) = exec (newSM g s) xs


joinSM :: Monad m => SM s a (m (m b)) -> SM s a (m b)
joinSM sm = absorbR sm join

concatSM :: SM s a [[b]] -> SM s a [b]
concatSM = joinSM

-- | Wrap every output of a state machine in 'Event'.
eventOutSM :: SM s a b -> SM s a (Event b)
eventOutSM = fmap Event

-- | Lift a state machine to operate on 'Event' inputs, stepping state only on 'Event'.
eventSM :: SM s a b -> SM s (Event a) (Event b)
eventSM (SM (TF f0) s0) = newSM (f1 f0) s0
  where
    f1 g s NoEvent        = (newSM (f1 g) s, NoEvent)
    f1 g s (ErrEvent msg) = (newSM (f1 g) s, ErrEvent msg)
    f1 g s ExitEvent      = (newSM (f1 g) s, ExitEvent)
    f1 g s (Event a)      = (newSM (f1 f0') s', Event b)
      where
        (SM (TF f0') s', b) = g s a

-- | Buffer list outputs from a state machine and emit at most one 'Event' per step.
slowdownSM :: SM s a [b] -> SM (s, [b]) a (Event b)
slowdownSM (SM (TF f0) s0) = newSM (f1 f0) (s0, [])
  where
    f1 g (s, q) a =
      let (SM (TF f0') s', bs) = g s a
      in case q ++ bs of
           []     -> (newSM (f1 f0') (s', []), NoEvent)
           (y:ys) -> (newSM (f1 f0') (s', ys), Event y)


-- Evaluation

-- | run SM a b with a.
step :: SM s a b -> a -> (SM s a b, b)
step (SM (TF f) s) a = f s a

-- | execute SM a b with input [a].
--   Also, it is the map function for SM, perhaps, We should define our own Functor class, the SMFunctor!
exec :: SM s a b -> [a] -> (SM s a b, [b])
exec sm [] = (sm, [])
exec (SM (TF f) s) (x:xs) = (sm'', b:bs)
  where
    (sm', b) = f s x
    (sm'', bs) = (exec sm' xs)

-- Functor

instance Functor (SM s a) where
  fmap = fmapSM

-- | fmapSM f sm = sm >>> arr f
fmapSM :: (b -> c) -> SM s a b -> SM s a c
fmapSM f sm = absorbR sm f
