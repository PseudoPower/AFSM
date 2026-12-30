{-# LANGUAGE Arrows #-}

module LoopExample where

import Control.Arrow

import Data.AFSM.SF

-- newtype SF a b = SF (a -> (SF a b, b))

sf :: SF (Int, Int) (Int, Int)
sf = arr (\(x, acc) -> (x + acc, x + acc))

delay :: Int -> SF Int Int
delay initial = SF (\x -> (delay x, initial))

sf1 :: SF Int Int
-- sf1 = loop (sf >>> (second (delay 0)))
sf1 = proc x -> do
  rec { (y, next_sum) <- sf -< (x, acc);
        acc <- delay 0 -< next_sum; }
  returnA -< y

-- >>> sfmap sf1 [1,2,3,4,5]
-- [1,3,6,10,15]
