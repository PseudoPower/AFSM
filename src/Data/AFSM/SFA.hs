-----------------------------------------------------------------------------
-- |
-- Module      :  Data.AFSM.SFA
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016,
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
-----------------------------------------------------------------------------

module Data.AFSM.SFA where

import Prelude hiding ((.))

import Control.Category
import Control.Arrow (arr)

import Data.AFSM.SF

newtype SFA a b = SFA (SF a [b])

simpleSFA :: (s -> a -> (s, [b])) -> s -> SFA a b
simpleSFA f s = SFA (simpleSF f s)


-- Category instance

instance Category SFA where
  id = SFA idSFA
  SFA sf1 . SFA sf0 = SFA (composeSFA sf1 sf0)

idSFA :: SF a [a]
idSFA = arr (\x -> [x])

composeSFA :: SF b [c] -> SF a [b] -> SF a [c]
composeSFA sf1 sf0 = (bindSF sf1) . sf0


sfaexec' :: SF a [b] -> [a] -> (SF a [b], [b])
sfaexec' sf as = (sf', concat bss)
  where
    (sf', bss) = sfexec sf as

sfaexec :: SFA a b -> [a] -> (SFA a b, [b])
sfaexec (SFA sf) as = (SFA sf', bs)
  where
    (sf', bs) = sfaexec' sf as

-- not an instance of Arrow class


-- sfa1 = simpleSFA (\s a -> (s + a, [s, a])) 0
-- res = sfaexec sfa1 [1,2,3]
