{-# LANGUAGE BangPatterns #-}

module Main (main) where

import Control.Arrow ((>>>), (&&&), arr)
import Control.DeepSeq (rnf)
import Control.Exception (evaluate)
import Data.Functor.Identity (Identity)
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Stats (RTSStats(..), getRTSStats, getRTSStatsEnabled)
import Text.Printf (printf)

import AFSM
import qualified Data.AFSM.SF as LegacySF

--------------------------------------------------------------------------------
-- Shared 5-Component Stateful Pipeline with Intermediate Pure Glue
--------------------------------------------------------------------------------

inputs :: Int -> [Int]
inputs n = [ (i * 17 + 3) `mod` 97 | i <- [1 .. n] ]

-- 1. Direct explicit-state Para PSM
directPSM :: PSM Identity ((Int, Int), (Int, Int)) Int Int
directPSM =
  rmapPSM (\((a, b), (c, d)) -> a + b + c - d) $
    lmapPSM (+ 1) $
      (foldlPSM (+) 0 &&&& delayPSM 0)
        &&&& (foldlPSM max 0 &&&& delayPSM 1)

-- 2. Existential SomePSM
existentialSomePSM :: SomePSM Identity Int Int
existentialSomePSM =
  arr (+ 1)
    >>> ((hidePSM (foldlPSM (+) 0) &&& hidePSM (delayPSM 0))
          &&& (hidePSM (foldlPSM max 0) &&& hidePSM (delayPSM 1)))
    >>> arr (\((a, b), (c, d)) -> a + b + c - d)

-- 3. Serializable SnapPSM
serializableSnapPSM :: SnapPSM Identity Int Int
serializableSnapPSM =
  arr (+ 1)
    >>> ((snapFoldl (+) 0 &&& snapDelay 0)
          &&& (snapFoldl max 0 &&& snapDelay 1))
    >>> arr (\((a, b), (c, d)) -> a + b + c - d)

-- 4. Reified SnapCircuit (with realistic pure-glue chains like GHC proc output)
reifiedCircuit :: SnapCircuit Identity Int Int
reifiedCircuit =
  namedArr "pre1" (+ 1)
    >>> namedArr "pre2" (* 1)
    >>> ((snapComponent "sum" (foldlPSM (+) 0) &&& snapDelayCircuit "d1" 0)
          &&& (snapComponent "peak" (foldlPSM max 0) &&& snapDelayCircuit "d2" 1))
    >>> namedArr "combine" (\((a, b), (c, d)) -> a + b + c - d)
    >>> namedArr "post" (+ 0)

-- 5. Legacy 2016 recursive-closure SF (re-allocates closures on every tick)
legacyClosureSF :: LegacySF.SF Int Int
legacyClosureSF =
  arr (+ 1)
    >>> ((LegacySF.foldlSF (+) 0 &&& LegacySF.delaySF 0)
          &&& (LegacySF.foldlSF max 0 &&& LegacySF.delaySF 1))
    >>> arr (\((a, b), (c, d)) -> a + b + c - d)

--------------------------------------------------------------------------------
-- Timing & RTS Allocation Harness
--------------------------------------------------------------------------------

runBench :: String -> Int -> ([Int] -> [Int]) -> [Int] -> IO ()
runBench label n fn xs = do
  statsOn <- getRTSStatsEnabled
  allocBefore <- if statsOn then allocated_bytes <$> getRTSStats else pure 0
  t0 <- getMonotonicTimeNSec
  let !ys = fn xs
      !checksum = foldl'Strict (+) 0 ys
  _ <- evaluate checksum
  t1 <- getMonotonicTimeNSec
  allocAfter <- if statsOn then allocated_bytes <$> getRTSStats else pure 0
  let ms      = fromIntegral (t1 - t0) / 1e6 :: Double
      mTicksS = (fromIntegral n / 1e6) / (ms / 1000.0)
      allocMB = fromIntegral (allocAfter - allocBefore) / (1024.0 * 1024.0) :: Double
      allocCol = if statsOn then printf "%8.2f MB" allocMB else "  (run +RTS -T)"
  printf "| %-28s | %8.2f ms | %8.2f M/s | %s | chk=%d |\n"
    label ms mTicksS allocCol checksum
  where
    foldl'Strict _ !acc []     = acc
    foldl'Strict f !acc (z:zs) = foldl'Strict f (f acc z) zs

main :: IO ()
main = do
  let n  = 200000
      xs = inputs n
  evaluate (rnf xs)
  let namedBasic = compileNamedSnapCircuit reifiedCircuit
      namedOpt   = compileOptimizedNamedSnapCircuit reifiedCircuit
  putStrLn $ "=== AFSM v0.3 Benchmark (" ++ show n ++ " ticks, 4-register pipeline + pure glue) ==="
  putStrLn "| Backend                      |     Time    |  Throughput  |   Allocated    | Checksum |"
  putStrLn "| ---------------------------- | ----------- | ------------ | -------------- | -------- |"
  runBench "PSM (explicit Para)"           n (evalPurePSM directPSM) xs
  runBench "SomePSM (closure-free Arrow)"  n (evalPureSomePSM existentialSomePSM) xs
  runBench "SnapPSM (JSON-snapshottable)"  n (evalPureSnapPSM serializableSnapPSM) xs
  runBench "NamedSnapPSM (basic)"          n (evalPureNamedSnapPSM namedBasic) xs
  runBench "NamedSnapPSM (optimized)"      n (evalPureNamedSnapPSM namedOpt) xs
  runBench "Legacy 2016 SF (closure)"      n (evalLegacySF legacyClosureSF) xs
  where
    evalLegacySF :: LegacySF.SF a b -> [a] -> [b]
    evalLegacySF = go []
      where
        go acc _ [] = reverse acc
        go acc (LegacySF.SF step) (x : zxs) =
          let (!sf', b) = step x
          in go (b : acc) sf' zxs
