-----------------------------------------------------------------------------
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016,
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
-----------------------------------------------------------------------------

-- {-# LANGUAGE Arrows #-}

module Main where

import Data.AFSM.SF
import Data.AFSM.ThreadSF

import Control.Concurrent
import Control.Concurrent.STM

{-
psMV = newMVar ()

safePutStrLn :: String -> IO()
safePutStrLn s = do
  m <- psMV
  takeMVar m
  putStrLn s
  putMVar m ()
-}

delayTChan :: Int -> TChan Int -> IO ()
delayTChan x ch = do
  threadDelay 1000000
  atomically $ writeTChan ch x
  delayTChan x ch

in2ret :: SF Int (Maybe Int)
in2ret = simpleSF (\s x -> (s + x, Just (s + x))) 0


main :: IO ()
main = do
  tc <- newBroadcastTChanIO
  tf <- sf2TSF in2ret
  (_, ret) <- tf tc

  tc1 <- newBroadcastTChanIO
  tf1 <- sf2TSF in2ret
  (_, ret1) <- tf1 tc1

  _ <- forkIO $ outputTChan ret (putStrLn . show)
  _ <- forkIO $ outputTChan ret1 (putStrLn . show)
  _ <- forkIO $ delayTChan 1 tc
  _ <- forkIO $ delayTChan 10000 tc1
  getContents >>= putStrLn
