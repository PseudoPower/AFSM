-----------------------------------------------------------------------------
-- |
-- Module      :  Data.AFSM.SF
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016,
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Stateful functions
--   It is the same with SMH, and it just removes the empty storage.
-----------------------------------------------------------------------------

module Data.AFSM.SF (

  SF(..),
  newSF,
  simpleSF,
  sfstep,

  STF(..),
  transSTF2SF,
  transSF2STF,

  buildSrc,
  simpleSrc,

  idSF,
  arrSF,
  constSF,
  delaySF,
  foldlSF,
  foldlDelaySF,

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

  -- module Data.AFSM.SF.FunctorSF,
  FunctorSF(..),
  (>>>=), (=<<<),
  (>==>), (<==<),
  sfbind,
  execSF,
  bindSF,

) where

import Data.AFSM.SF.CoreType
import Data.AFSM.SF.Core
import Data.AFSM.SF.Event
import Data.AFSM.SF.STF ()
import Data.AFSM.SF.FunctorSF
