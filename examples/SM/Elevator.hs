-----------------------------------------------------------------------------
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016,
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
-----------------------------------------------------------------------------
-- Elevator
-----------------------------------------------------------------------------

module Elevator (
  ElevatorStorage,
  elevatorIdle,
  elevatorGoUp,
  elevatorGoDown,
) where

import Control.AFSM
import Data.List (insert, nub)

-- | Storage tuple: (isIdle, currentFloor, upTargets, downTargets)
-- Input Int:
--   req > 0  -> request the elevator to visit floor 'req'
--   req <= 0 -> time tick advancing the elevator by one floor when moving
-- Output Int:
--   current floor after processing the input
type ElevatorStorage = (Bool, Int, [Int], [Int])

enqueueReq :: Int -> [Int] -> [Int] -> Int -> ([Int], [Int])
enqueueReq cur ups downs req
  | req <= 0   = (ups, downs)
  | req > cur  = (nub (insert req ups), downs)
  | req < cur  = (ups, reverse (nub (insert req downs)))
  | otherwise  = (ups, downs)

-- | Elevator starting idle at the given floor.
elevatorIdle :: Int -> SM ElevatorStorage Int Int
elevatorIdle startFloor = newSM idleTF (True, startFloor, [], [])

idleTF :: ElevatorStorage -> Int -> (SM ElevatorStorage Int Int, Int)
idleTF (_, cur, ups, downs) req
  | req <= 0 || req == cur =
      (newSM idleTF (True, cur, ups, downs), cur)
  | req > cur =
      let (ups', downs') = enqueueReq cur ups downs req
      in (elevatorGoUp cur ups' downs', cur)
  | otherwise =
      let (ups', downs') = enqueueReq cur ups downs req
      in (elevatorGoDown cur ups' downs', cur)

-- | Elevator state machine currently moving upward.
elevatorGoUp :: Int -> [Int] -> [Int] -> SM ElevatorStorage Int Int
elevatorGoUp cur ups downs = newSM goUpTF (False, cur, ups, downs)

goUpTF :: ElevatorStorage -> Int -> (SM ElevatorStorage Int Int, Int)
goUpTF (_, cur, ups, downs) req
  | req > 0 =
      let (ups', downs') = enqueueReq cur ups downs req
      in (elevatorGoUp cur ups' downs', cur)
  | otherwise =
      case ups of
        [] ->
          case downs of
            [] -> (elevatorIdle cur, cur)
            _  -> (elevatorGoDown cur [] downs, cur)
        _ ->
          let cur'  = cur + 1
              ups'  = filter (/= cur') ups
              nextM
                | not (null ups')   = elevatorGoUp cur' ups' downs
                | not (null downs)  = elevatorGoDown cur' [] downs
                | otherwise         = elevatorIdle cur'
          in (nextM, cur')

-- | Elevator state machine currently moving downward.
elevatorGoDown :: Int -> [Int] -> [Int] -> SM ElevatorStorage Int Int
elevatorGoDown cur ups downs = newSM goDownTF (False, cur, ups, downs)

goDownTF :: ElevatorStorage -> Int -> (SM ElevatorStorage Int Int, Int)
goDownTF (_, cur, ups, downs) req
  | req > 0 =
      let (ups', downs') = enqueueReq cur ups downs req
      in (elevatorGoDown cur ups' downs', cur)
  | otherwise =
      case downs of
        [] ->
          case ups of
            [] -> (elevatorIdle cur, cur)
            _  -> (elevatorGoUp cur ups [], cur)
        _ ->
          let cur'   = cur - 1
              downs' = filter (/= cur') downs
              nextM
                | not (null downs') = elevatorGoDown cur' ups downs'
                | not (null ups)    = elevatorGoUp cur' ups []
                | otherwise         = elevatorIdle cur'
          in (nextM, cur')
