{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Compat
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (BangPatterns)
--
-- Bidirectional compatibility adapters between AFSM's 2016 recursive types
-- ('Control.AFSM.CoreType.SM', 'Data.AFSM.SF.CoreType.SF',
-- 'Data.AFSM.SFM.CoreType.SFM') and v0.2's closure-free 'PSM' / 'SomePSM'.
-----------------------------------------------------------------------------

module AFSM.Compat
  ( -- * v0.2 'PSM' / 'SomePSM' -> 2016 Legacy Types
    psmToSM
  , psmToSF
  , psmToSFM
  , somePSMToSF
  , somePSMToSFM

    -- * 2016 Legacy Types -> v0.2 'PSM' / 'SomePSM'
  , smToPSM
  , smToSomePSM
  , sfToPSM
  , sfToSomePSM
  , sfmToPSM
  , sfmToSomePSM

    -- * Legacy 'Event' <-> 'Maybe' Adapters
  , smEventToMaybe
  , maybeToSMEvent
  , sfEventToMaybe
  , maybeToSFEvent
  ) where

import Data.Functor.Identity (Identity(..))

import AFSM.Para
import AFSM.Snapshot (SomePSM(..), hidePSM)
import Control.AFSM.CoreType (SM(..), TF(..), simpleSM)
import qualified Control.AFSM.CoreType as SMCore
import Data.AFSM.SF.CoreType (SF(..), simpleSF)
import qualified Data.AFSM.SF.CoreType as SFCore
import Data.AFSM.SFM.CoreType (SFM(..))

--------------------------------------------------------------------------------
-- v0.2 -> 2016 Adapters
--------------------------------------------------------------------------------

-- | Convert a pure 'PSM' into a legacy 2016 'SM' preserving its storage @s@.
psmToSM :: PSM Identity s a b -> SM s a b
psmToSM (PSM s0 step0) =
  simpleSM (\s a -> runIdentity (step0 s a)) s0

-- | Convert a pure 'PSM' into a legacy 2016 'SF'.
psmToSF :: PSM Identity s a b -> SF a b
psmToSF (PSM s0 step0) =
  simpleSF (\s a -> runIdentity (step0 s a)) s0

-- | Convert an effectful 'PSM' into a legacy 2016 'SFM'.
psmToSFM :: Functor m => PSM m s a b -> SFM m a b
psmToSFM (PSM s0 step0) = go s0
  where
    go !s = SFM $ \a ->
      fmap (\(s', b) -> (go s', b)) (step0 s a)

-- | Convert an existential pure 'SomePSM' into a legacy 2016 'SF'.
somePSMToSF :: SomePSM Identity a b -> SF a b
somePSMToSF (SomePSM psm) = psmToSF psm

-- | Convert an existential effectful 'SomePSM' into a legacy 2016 'SFM'.
somePSMToSFM :: Functor m => SomePSM m a b -> SFM m a b
somePSMToSFM (SomePSM psm) = psmToSFM psm

--------------------------------------------------------------------------------
-- 2016 -> v0.2 Adapters
--------------------------------------------------------------------------------

-- | Wrap a legacy recursive 'SM' (including self-switching 'TF' machines) as a
-- 'PSM' whose state is the current @'SM' s a b@.
smToPSM :: Applicative m => SM s a b -> PSM m (SM s a b) a b
smToPSM sm0 = PSM sm0 (\(SM (TF f) s) a -> pure (f s a))

-- | Wrap a legacy recursive 'SM' into a v0.2 'SomePSM' arrow.
smToSomePSM :: Applicative m => SM s a b -> SomePSM m a b
smToSomePSM = hidePSM . smToPSM

-- | Wrap a legacy recursive 'SF' as a 'PSM' whose state is the current 'SF'.
sfToPSM :: Applicative m => SF a b -> PSM m (SF a b) a b
sfToPSM sf0 = PSM sf0 (\(SF f) a -> pure (f a))

-- | Wrap a legacy recursive 'SF' into a v0.2 'SomePSM' arrow.
sfToSomePSM :: Applicative m => SF a b -> SomePSM m a b
sfToSomePSM = hidePSM . sfToPSM

-- | Wrap a legacy recursive 'SFM' as a 'PSM' whose state is the current 'SFM'.
sfmToPSM :: Functor m => SFM m a b -> PSM m (SFM m a b) a b
sfmToPSM sfm0 = PSM sfm0 (\(SFM f) a -> fmap id (f a))

-- | Wrap a legacy recursive 'SFM' into a v0.2 'SomePSM' arrow.
sfmToSomePSM :: Functor m => SFM m a b -> SomePSM m a b
sfmToSomePSM = hidePSM . sfmToPSM

--------------------------------------------------------------------------------
-- Event Adapters
--------------------------------------------------------------------------------

-- | Convert a legacy 'Control.AFSM.CoreType.Event' to 'Maybe' (mapping
-- 'SMCore.Event' to 'Just' and 'SMCore.NoEvent', 'SMCore.ErrEvent',
-- 'SMCore.ExitEvent' to 'Nothing').
smEventToMaybe :: SMCore.Event a -> Maybe a
smEventToMaybe (SMCore.Event a) = Just a
smEventToMaybe _                = Nothing

-- | Convert 'Maybe' to a legacy 'Control.AFSM.CoreType.Event'.
maybeToSMEvent :: Maybe a -> SMCore.Event a
maybeToSMEvent (Just a) = SMCore.Event a
maybeToSMEvent Nothing  = SMCore.NoEvent

-- | Convert a legacy 'Data.AFSM.SF.CoreType.Event' to 'Maybe'.
sfEventToMaybe :: SFCore.Event a -> Maybe a
sfEventToMaybe (SFCore.Event a) = Just a
sfEventToMaybe SFCore.NoEvent   = Nothing

-- | Convert 'Maybe' to a legacy 'Data.AFSM.SF.CoreType.Event'.
maybeToSFEvent :: Maybe a -> SFCore.Event a
maybeToSFEvent (Just a) = SFCore.Event a
maybeToSFEvent Nothing  = SFCore.NoEvent
