{-# OPTIONS_GHC -Wno-orphans #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  Data.AFSM.SF.Event
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016,
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Event instances and signal function helpers for 'Data.AFSM.SF'.
-----------------------------------------------------------------------------

module Data.AFSM.SF.Event (
  Event(..),
  isEvent,
  isNoEvent,
  fromEvent,
  eventToMaybe,
  maybeToEvent,
  extractEventsSF,
  holdSF,
  dropSF,
  filterSF,
  iEdgeSF,
  edgeSF,
  eventSF,
  slowdownSF,
  accumSF,
) where

import Control.Arrow (arr)

import Data.AFSM.SF.CoreType
import Data.AFSM.SF.Core
import Data.AFSM.SF.FunctorSF

instance Functor Event where
  fmap f (Event a) = Event (f a)
  fmap _ NoEvent   = NoEvent

instance Applicative Event where
  pure = Event
  Event f <*> m = fmap f m
  NoEvent <*> _ = NoEvent

instance Monad Event where
  Event a >>= f = f a
  NoEvent >>= _ = NoEvent

instance FunctorSF Event where
  sfexec sf NoEvent       = (sf, NoEvent)
  sfexec (SF f) (Event a) = (sf', Event b)
    where
      (sf', b) = f a

-- | Return 'True' when an 'Event' carries a value.
isEvent :: Event a -> Bool
isEvent (Event _) = True
isEvent NoEvent   = False

-- | Return 'True' when an 'Event' is 'NoEvent'.
isNoEvent :: Event a -> Bool
isNoEvent = not . isEvent

-- | Unwrap an 'Event' using a default value for 'NoEvent'.
fromEvent :: a -> Event a -> a
fromEvent _   (Event a) = a
fromEvent def NoEvent   = def

-- | Convert an 'Event' to 'Maybe'.
eventToMaybe :: Event a -> Maybe a
eventToMaybe (Event a) = Just a
eventToMaybe NoEvent   = Nothing

-- | Convert a 'Maybe' to 'Event'.
maybeToEvent :: Maybe a -> Event a
maybeToEvent (Just a) = Event a
maybeToEvent Nothing  = NoEvent

-- | Signal function extracting all payload values from a list of 'Event's.
extractEventsSF :: SF [Event a] [a]
extractEventsSF = arr (\es -> [a | Event a <- es])

-- | Detect rising edges ('False' to 'True') with configurable initial state.
iEdgeSF :: Bool -> SF Bool (Event ())
iEdgeSF prev0 = simpleSF (\prev cur -> (cur, if not prev && cur then Event () else NoEvent)) prev0

-- | Detect rising edges ('False' to 'True'), starting from 'False'.
edgeSF :: SF Bool (Event ())
edgeSF = iEdgeSF False

-- | Lift a signal function to operate on 'Event' values, stepping state only on 'Event'.
eventSF :: SF a b -> SF (Event a) (Event b)
eventSF = execSF

-- | Buffer list outputs from a signal function and emit at most one 'Event' per step.
slowdownSF :: SF a [b] -> SF a (Event b)
slowdownSF sf0 = newSF stepBuf (sf0, [])
  where
    stepBuf (SF g, q) a =
      let (sf', bs) = g a
      in case q ++ bs of
           []     -> (newSF stepBuf (sf', []), NoEvent)
           (y:ys) -> (newSF stepBuf (sf', ys), Event y)

-- | Accumulate state transitions carried by incoming 'Event' functions.
accumSF :: a -> SF (Event (a -> a)) (Event a)
accumSF a0 = simpleSF stepAcc a0
  where
    stepAcc s NoEvent   = (s, NoEvent)
    stepAcc s (Event f) = let s' = f s in (s', Event s')
