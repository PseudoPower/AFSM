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

import Data.List (findIndex)

import Data.AFSM.SFM
import Data.AFSM.ThreadSF ()


data Op = Stop | Up | Down | Time deriving (Eq, Show)

data EleEvt = EvStop | EvUp | EvDown | PushBottom Int deriving (Eq, Show)

type Elevator = SFM IO Op (Maybe EleEvt)

newElevator :: Int -> IO Elevator
newElevator numFloors = simpleSFM f (numFloors, 1, Stop)
  where
    f :: (Int, Int, Op) -> Op -> IO ((Int, Int, Op), Maybe EleEvt)
    f (n, x, s) op =
      if op == Stop then return ((n, x, Stop), Just EvStop)
      else if op == Up then return ((n, x, Up), Nothing)
      else if op == Down then return ((n, x, Down), Nothing)
      else if s == Up then
        if x + 1 <= n then
          return ((n, x + 1, Up), Just EvUp)
        else
          return ((n, n, Stop), Just EvStop)
      else if s == Down then
        if x - 1 >= 1 then
          return ((n, x - 1, Down), Just EvDown)
        else
          return ((n, 1, Stop), Just EvStop)
      else return ((n, x, s), Nothing)


type Scheduler = SFM IO EleEvt (Maybe Op)


pushBottom :: Int -> Int -> [Int] -> [Int]
pushBottom n x xs =
  if x > 0 then
    take (x - 1) xs ++ [1] ++ drop x xs
  else
    take (n - x - 1) xs ++ [1] ++ drop (n - x) xs

stop :: Op -> Int -> Int -> [Int] -> [Int]
stop op n x xs =
  if op == Up then
    take (x - 1) xs ++ [0] ++ drop x xs
  else
    take (n + x - 1) xs ++ [0] ++ drop (n + x) xs

check :: Op -> Int -> Int -> [Int] -> Op
check Up   _ x xs = if xs !! (x - 1) == 0 then Up else Stop
check Down n x xs = if xs !! (n + x - 1) == 0 then Down else Stop
check Stop _ x xs = scheduler x xs
check Time _ x xs = scheduler x xs

scheduler :: Int -> [Int] -> Op
scheduler x xs = case findIndex (== 1) xs of
  Just idx ->
    let target = idx + 1
    in if target < x then Down else if target > x then Up else Stop
  Nothing -> Stop

newScheduler :: Int -> IO Scheduler
newScheduler numFloors = simpleSFM f (numFloors, 1, Stop, replicate (2 * numFloors) 0)
  where
    f :: (Int, Int, Op, [Int]) -> EleEvt -> IO ((Int, Int, Op, [Int]), Maybe Op)
    f (n, x, op, xs) e =
      case e of
        EvStop -> do
          putStrLn $ "stop at " ++ show x
          let op' = check op n x xs
          return ((n, x, op', stop op n x xs), Just op')
        EvUp -> do
          putStrLn $ "going up " ++ show x
          let op' = check op n x xs
          return ((n, x, op', xs), Just op')
        EvDown -> do
          putStrLn $ "going down " ++ show x
          let op' = check op n x xs
          return ((n, x, op', xs), Just op')
        PushBottom t -> do
          putStrLn $ "push bottom: " ++ (if t > 0 then "Up " ++ show t else "Down " ++ show (-t))
          let xs' = pushBottom n t xs
              op' = check op n x xs'
          return ((n, x, op', xs'), Just op')

-- timer :: Double -> a -> IO [a]
-- timer = simpleSrcM

main :: IO ()
main = return ()
