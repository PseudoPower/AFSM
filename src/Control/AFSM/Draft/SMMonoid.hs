{-# OPTIONS_GHC -Wno-orphans #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  Control.AFSM.Draft.SMMonoid
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016,
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
-----------------------------------------------------------------------------

module Control.AFSM.Draft.SMMonoid where

import Control.Category
import Control.Arrow

import Control.AFSM.CoreType


class SMMonoid a where
  smempty :: Int -> a
  smid :: Int -> a -> a
  smappend :: Int -> a -> a -> a

{-
instance Monoid a => SMMonoid a where
  smempty _ = mempty
  smid _ a = a
  smappend _ = mappend
-}

instance SMMonoid () where
  smempty _ = ()
  smid _ _ = ()
  smappend _ _ _ = ()

-- smempty
-- 1 idSMM
-- 2 arrSMM

-- smid
-- 1 firstSMM
-- 2 secondSMM

-- smappend
-- 1 composeSMM
-- 2 productSMM
-- 3 fanoutSMM


-- Category instance

instance {-# OVERLAPPABLE #-} SMMonoid s => Category (SM s) where
  id  = idSMM
  (.) = composeSMM

idSMM :: SMMonoid s => SM s a a
idSMM = newSM (\_ a -> (idSMM, a)) (smempty 1)

composeSMM :: SMMonoid s => SM s b c -> SM s a b -> SM s a c
composeSMM (SM (TF f1) s1Init) (SM (TF f0) s0Init) =
  newSM (f2 f0 f1 s0Init s1Init) (smappend 1 s0Init s1Init)
  where
    f2 g0 g1 s0 s1 _ a = (newSM (f2 f0' f1' s0' s1') (smappend 1 s0' s1'), c)
      where
        (SM (TF f0') s0', b) = g0 s0 a
        (SM (TF f1') s1', c) = g1 s1 b


-- Arrow instance

instance {-# OVERLAPPABLE #-} SMMonoid s => Arrow (SM s) where
  arr = arrSMM
  first = firstSMM
  second = secondSMM
  (***) = productSMM
  (&&&) = fanoutSMM

arrSMM :: SMMonoid s => (a -> b) -> SM s a b
arrSMM f =
  newSM (\_ a -> (arrSMM f, f a)) (smempty 2)

firstSMM :: SMMonoid s => SM s a b -> SM s (a, c) (b, c)
firstSMM (SM (TF f0) s0Init) = newSM (f1 f0 s0Init) (smid 1 s0Init)
  where
    f1 g s0 _ ~(a, c) = (newSM (f1 f' s') (smid 1 s'), (b, c))
      where
        (~(SM (TF f') s'), b) = g s0 a

secondSMM :: SMMonoid s => SM s a b -> SM s (c, a) (c, b)
secondSMM (SM (TF f0) s0Init) = newSM (f1 f0 s0Init) (smid 2 s0Init)
  where
    f1 g s0 _ ~(c, a) = (newSM (f1 f' s') (smid 2 s'), (c, b))
      where
        (~(SM (TF f') s'), b) = g s0 a

productSMM :: SMMonoid s => SM s a b -> SM s c d -> SM s (a, c) (b, d)
productSMM (SM (TF f0) s0Init) (SM (TF f1) s1Init) =
  newSM (f2 f0 f1 s0Init s1Init) (smappend 2 s0Init s1Init)
  where
    f2 g0 g1 s0 s1 _ ~(a, c) = (newSM (f2 f0' f1' s0' s1') (smappend 2 s0' s1'), (b, d))
      where
        (~(SM (TF f0') s0'), b) = g0 s0 a
        (~(SM (TF f1') s1'), d) = g1 s1 c

fanoutSMM :: SMMonoid s => SM s a b -> SM s a c -> SM s a (b, c)
fanoutSMM (SM (TF f0) s0Init) (SM (TF f1) s1Init) =
  newSM (f2 f0 f1 s0Init s1Init) (smappend 3 s0Init s1Init)
  where
    f2 g0 g1 s0 s1 _ a = (newSM (f2 f0' f1' s0' s1') (smappend 3 s0' s1'), (b, c))
      where
        (~(SM (TF f0') s0'), b) = g0 s0 a
        (~(SM (TF f1') s1'), c) = g1 s1 a
