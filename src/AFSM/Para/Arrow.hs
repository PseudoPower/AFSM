{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE TypeFamilies #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Para.Arrow
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (TypeFamilies, KindSignatures, FlexibleInstances)
--
-- Standard 3-character arrow operators ('>>>', '<<<', '***', '&&&', '+++',
-- '|||', '^>>', '>>^', '^<<', '<<^') overloaded for explicit-state
-- parameterized state machines via a @Para@ bicategory typeclass hierarchy:
--
-- * 'ParaCategory'
-- * 'ParaArrow'
-- * 'ParaArrowChoice'
-- * 'ParaArrowLoop'
--
-- This module is intentionally /not/ re-exported by the top-level "AFSM"
-- umbrella module so that users who write @import AFSM@ alongside
-- @import Control.Arrow@ (for 'AFSM.Snapshot.SnapPSM', 'AFSM.Snapshot.SomePSM',
-- or 'AFSM.Circuit.SnapCircuit') never experience operator ambiguity.
--
-- === Usage
--
-- When composing explicit-state 'PSM' or legacy 'SM' machines directly:
--
-- @
-- import AFSM
-- import AFSM.Para.Arrow
--
-- pipeline :: PSM Identity (Int, Int) Int (Int, Int)
-- pipeline = foldlPSM (+) 0 &&& foldlPSM max 0
--
-- transformed :: PSM Identity (Int, Int) Int Int
-- transformed = (* 2) ^>> pipeline >>^ uncurry (+)
-- @
--
-- When mixing standard 'Control.Arrow' (e.g. @proc@ notation on 'SnapPSM') and
-- explicit-state 'PSM' composition in the same file, import this module
-- qualified:
--
-- @
-- import Control.Arrow
-- import qualified AFSM.Para.Arrow as P
-- @
-----------------------------------------------------------------------------

module AFSM.Para.Arrow
  ( -- * Parameterized Category & Arrow Typeclasses
    ParaCategory(..)
  , ParaArrow(..)
  , ParaArrowChoice(..)
  , ParaArrowLoop(..)

    -- * Convenience Combinators
  , returnA
  , dimapPara

    -- * Lifting Standard 'Control.Arrow.Arrow' Values
  , StatelessArrow(..)
  ) where

import qualified Control.Arrow as A
import qualified Control.Category as C
import Control.Monad.Fix (MonadFix)
import Data.Kind (Type)
import Data.Tuple (swap)

import AFSM.Para
import Control.AFSM.Core
  ( absorbL
  , absorbR
  , arrSM
  , composeSM
  , faninSM
  , fanoutSM
  , firstSM
  , idSM
  , leftSM
  , loopSM
  , productSM
  , rightSM
  , secondSM
  , sumSM
  )
import Control.AFSM.CoreType (SM)

infixr 3 ***, &&&
infixr 2 +++, |||
infixr 1 <<<, >>>, ^>>, >>^, ^<<, <<^

--------------------------------------------------------------------------------
-- Parameterized Category & Arrow Hierarchy
--------------------------------------------------------------------------------

-- | A parameterized category (@Para@ bicategory) whose morphisms carry an
-- explicit private state parameter @s@ that combines via 'Combine' under
-- composition.
--
-- Notice the identity method is named 'pid' rather than 'Prelude.id' so that
-- importing "AFSM.Para.Arrow" never clashes with "Prelude".
class ParaCategory (p :: Type -> Type -> Type -> Type) where
  -- | State type for stateless morphisms (defaults to @()@).
  type EmptyState p :: Type
  type EmptyState p = ()

  -- | Composite state type produced when combining two morphisms with states
  -- @s0@ and @s1@ (defaults to @(s0, s1)@).
  type Combine p s0 s1 :: Type
  type Combine p s0 s1 = (s0, s1)

  -- | Identity parameterized morphism carrying 'EmptyState'.
  pid :: p (EmptyState p) a a

  -- | Right-to-left sequential composition, combining upstream state @s0@ and
  -- downstream state @s1@ as @Combine p s0 s1@.
  (<<<) :: p s1 b c -> p s0 a b -> p (Combine p s0 s1) a c
  g <<< f = f >>> g
  {-# INLINE (<<<) #-}

  -- | Left-to-right sequential composition, combining upstream state @s0@ and
  -- downstream state @s1@ as @Combine p s0 s1@.
  (>>>) :: p s0 a b -> p s1 b c -> p (Combine p s0 s1) a c
  f >>> g = g <<< f
  {-# INLINE (>>>) #-}

  {-# MINIMAL pid, ((<<<) | (>>>)) #-}

-- | Parameterized arrow supporting pure function lifting, product wiring,
-- fanout, and state-preserving pure pre-/post-composition ('^>>' / '>>^').
--
-- Unlike @arr f >>> m@ (which adds an @EmptyState p@ tuple layer around @s@),
-- @f ^>> m@ and @m >>^ g@ keep the exact state type @s@ unchanged.
class ParaCategory p => ParaArrow p where
  -- | Lift a pure function into a stateless parameterized machine.
  arr :: (a -> b) -> p (EmptyState p) a b

  -- | Run the machine on the first wire of a pair while keeping state @s@ unchanged.
  first :: p s a b -> p s (a, c) (b, c)

  -- | Run the machine on the second wire of a pair while keeping state @s@ unchanged.
  second :: p s a b -> p s (c, a) (c, b)
  second m = swap ^>> first m >>^ swap
  {-# INLINE second #-}

  -- | Parallel product composition of two independent machines, combining their
  -- private states as @Combine p s0 s1@.
  (***) :: p s0 a b -> p s1 c d -> p (Combine p s0 s1) (a, c) (b, d)

  -- | Fanout composition feeding the same input to two independent machines,
  -- combining their private states as @Combine p s0 s1@.
  (&&&) :: p s0 a b -> p s1 a c -> p (Combine p s0 s1) a (b, c)
  m0 &&& m1 = (\a -> (a, a)) ^>> (m0 *** m1)
  {-# INLINE (&&&) #-}

  -- | Pre-compose a pure function (left-to-right) without changing state type @s@.
  (^>>) :: (a -> b) -> p s b c -> p s a c

  -- | Post-compose a pure function (left-to-right) without changing state type @s@.
  (>>^) :: p s a b -> (b -> c) -> p s a c

  -- | Post-compose a pure function (right-to-left) without changing state type @s@.
  (^<<) :: (b -> c) -> p s a b -> p s a c
  f ^<< m = m >>^ f
  {-# INLINE (^<<) #-}

  -- | Pre-compose a pure function (right-to-left) without changing state type @s@.
  (<<^) :: p s b c -> (a -> b) -> p s a c
  m <<^ f = f ^>> m
  {-# INLINE (<<^) #-}

  {-# MINIMAL arr, first, (***), (^>>), (>>^) #-}

-- | Parameterized arrow with disjoint sum ('Either') branching.
class ParaArrow p => ParaArrowChoice p where
  -- | Step the machine only on 'Left' inputs, passing 'Right' through unchanged.
  left :: p s a b -> p s (Either a c) (Either b c)

  -- | Step the machine only on 'Right' inputs, passing 'Left' through unchanged.
  right :: p s a b -> p s (Either c a) (Either c b)
  right m = mirror ^>> left m >>^ mirror
    where
      mirror (Left c)  = Right c
      mirror (Right a) = Left a
  {-# INLINE right #-}

  -- | Disjoint choice composition over 'Either', combining independent branch
  -- states as @Combine p s0 s1@ and stepping only the active branch.
  (+++) :: p s0 a b -> p s1 c d -> p (Combine p s0 s1) (Either a c) (Either b d)

  -- | Fanin composition over 'Either', combining independent branch states as
  -- @Combine p s0 s1@ and merging both branches into a common output type @c@.
  (|||) :: p s0 a c -> p s1 b c -> p (Combine p s0 s1) (Either a b) c
  m0 ||| m1 = (m0 +++ m1) >>^ either id id
  {-# INLINE (|||) #-}

  {-# MINIMAL left, (+++) #-}

-- | Parameterized arrow supporting lazy feedback loops while preserving state @s@.
class ParaArrow p => ParaArrowLoop p where
  -- | Tie output wire @c@ back to input wire @c@.
  loop :: p s (a, c) (b, c) -> p s a b

--------------------------------------------------------------------------------
-- Convenience Combinators
--------------------------------------------------------------------------------

-- | Identity arrow alias mirroring 'Control.Arrow.returnA'.
returnA :: ParaArrow p => p (EmptyState p) a a
returnA = pid
{-# INLINE returnA #-}

-- | State-preserving profunctor dimap built from '^>>' and '>>^'.
dimapPara :: ParaArrow p => (a' -> a) -> (b -> b') -> p s a b -> p s a' b'
dimapPara f g m = f ^>> m >>^ g
{-# INLINE dimapPara #-}

--------------------------------------------------------------------------------
-- Instances for Modern AFSM v0.2: PSM m
--------------------------------------------------------------------------------

instance Monad m => ParaCategory (PSM m) where
  type EmptyState (PSM m) = ()
  type Combine (PSM m) s0 s1 = (s0, s1)
  pid = idPSM
  {-# INLINE pid #-}
  (<<<) = composePSM
  {-# INLINE (<<<) #-}
  f >>> g = composePSM g f
  {-# INLINE (>>>) #-}

instance Monad m => ParaArrow (PSM m) where
  arr = arrPSM
  {-# INLINE arr #-}
  first = firstPSM
  {-# INLINE first #-}
  second = secondPSM
  {-# INLINE second #-}
  (***) = productPSM
  {-# INLINE (***) #-}
  (&&&) = fanoutPSM
  {-# INLINE (&&&) #-}
  (^>>) = lmapPSM
  {-# INLINE (^>>) #-}
  (>>^) = flip rmapPSM
  {-# INLINE (>>^) #-}

instance Monad m => ParaArrowChoice (PSM m) where
  left = leftPSM
  {-# INLINE left #-}
  right = rightPSM
  {-# INLINE right #-}
  (+++) = sumPSM
  {-# INLINE (+++) #-}
  (|||) = faninPSM
  {-# INLINE (|||) #-}

instance MonadFix m => ParaArrowLoop (PSM m) where
  loop = loopPSM
  {-# INLINE loop #-}

--------------------------------------------------------------------------------
-- Instances for Legacy 2016 AFSM: Control.AFSM.CoreType.SM
--------------------------------------------------------------------------------

instance ParaCategory SM where
  type EmptyState SM = ()
  type Combine SM s0 s1 = (s0, s1)
  pid = idSM
  {-# INLINE pid #-}
  (<<<) = composeSM
  {-# INLINE (<<<) #-}
  f >>> g = composeSM g f
  {-# INLINE (>>>) #-}

instance ParaArrow SM where
  arr = arrSM
  {-# INLINE arr #-}
  first = firstSM
  {-# INLINE first #-}
  second = secondSM
  {-# INLINE second #-}
  (***) = productSM
  {-# INLINE (***) #-}
  (&&&) = fanoutSM
  {-# INLINE (&&&) #-}
  (^>>) = absorbL
  {-# INLINE (^>>) #-}
  (>>^) = absorbR
  {-# INLINE (>>^) #-}

instance ParaArrowChoice SM where
  left = leftSM
  {-# INLINE left #-}
  right = rightSM
  {-# INLINE right #-}
  (+++) = sumSM
  {-# INLINE (+++) #-}
  (|||) = faninSM
  {-# INLINE (|||) #-}

instance ParaArrowLoop SM where
  loop = loopSM
  {-# INLINE loop #-}

--------------------------------------------------------------------------------
-- Lifting Standard Control.Arrow.Arrow Values
--------------------------------------------------------------------------------

-- | Zero-cost adapter lifting any standard 'Control.Category.Category' /
-- 'Control.Arrow.Arrow' (such as 'AFSM.Snapshot.SnapPSM',
-- 'AFSM.Snapshot.SomePSM', 'AFSM.Circuit.SnapCircuit', 'Data.AFSM.SF.SF',
-- 'Data.AFSM.SFM.SFM', or @(->)@) into the 'ParaArrow' hierarchy with
-- phantom state parameter @s@ (collapsing composed states to @()@).
newtype StatelessArrow (f :: Type -> Type -> Type) (s :: Type) a b = StatelessArrow
  { runStatelessArrow :: f a b
  }

instance C.Category f => ParaCategory (StatelessArrow f) where
  type EmptyState (StatelessArrow f) = ()
  type Combine (StatelessArrow f) s0 s1 = ()
  pid = StatelessArrow C.id
  {-# INLINE pid #-}
  StatelessArrow g <<< StatelessArrow f = StatelessArrow (g C.. f)
  {-# INLINE (<<<) #-}

instance A.Arrow f => ParaArrow (StatelessArrow f) where
  arr f = StatelessArrow (A.arr f)
  {-# INLINE arr #-}
  first (StatelessArrow f) = StatelessArrow (A.first f)
  {-# INLINE first #-}
  second (StatelessArrow f) = StatelessArrow (A.second f)
  {-# INLINE second #-}
  StatelessArrow f *** StatelessArrow g = StatelessArrow (f A.*** g)
  {-# INLINE (***) #-}
  StatelessArrow f &&& StatelessArrow g = StatelessArrow (f A.&&& g)
  {-# INLINE (&&&) #-}
  f ^>> StatelessArrow g = StatelessArrow (f A.^>> g)
  {-# INLINE (^>>) #-}
  StatelessArrow f >>^ g = StatelessArrow (f A.>>^ g)
  {-# INLINE (>>^) #-}

instance A.ArrowChoice f => ParaArrowChoice (StatelessArrow f) where
  left (StatelessArrow f) = StatelessArrow (A.left f)
  {-# INLINE left #-}
  right (StatelessArrow f) = StatelessArrow (A.right f)
  {-# INLINE right #-}
  StatelessArrow f +++ StatelessArrow g = StatelessArrow (f A.+++ g)
  {-# INLINE (+++) #-}
  StatelessArrow f ||| StatelessArrow g = StatelessArrow (f A.||| g)
  {-# INLINE (|||) #-}

instance A.ArrowLoop f => ParaArrowLoop (StatelessArrow f) where
  loop (StatelessArrow f) = StatelessArrow (A.loop f)
  {-# INLINE loop #-}
