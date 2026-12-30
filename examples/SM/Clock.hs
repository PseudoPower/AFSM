-----------------------------------------------------------------------------
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016,
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
-----------------------------------------------------------------------------


{-# LANGUAGE Arrows #-}

module Main where

import Control.Arrow

import Control.AFSM
import Control.AFSM.Draft.SMMonoid ()
import Control.AFSM.Draft.SMP

secondSF :: Int -> SMP Int (Int, Bool)
secondSF s0 = toSMP "secondSF" $
  simpleSM (\s x -> let s' = mod (s + x) 60000; y = div s' 1000 in (s', (y, y == 0))) (s0 * 1000)

minuteSF :: Int -> SMP Bool (Int, Bool)
minuteSF m0 = toSMP "minuteSF" $
  simpleSM (\s x -> if x then let s' = mod (s + 1) 60 in (s', (s', s' == 0)) else (s, (s, False))) m0

hourSF :: Int -> SMP Bool (Int, Bool)
hourSF h0 = toSMP "hourSF" $
  simpleSM (\s x -> if x then let s' = mod (s + 1) 12 in (s', (s', s' == 0)) else (s, (s, False))) h0


clockSF :: (Int, Int, Int) -> SMP Int [(Int, Int, Int)]
clockSF (h', m', s') = proc w -> do
  (s, sb) <- secondSF s' -< w
  (m, mb) <- minuteSF m' -< sb
  (h, _)  <- hourSF   h' -< mb
  returnA -< [(h, m, s)]

main :: IO ()
main = do
  let clk = clockSF (11, 59, 58)
  print (st clk)
  print (concat (smfmap clk [1000, 1000, 1000]))