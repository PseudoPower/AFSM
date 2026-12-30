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

import Data.AFSM.SFM
import Data.Time.Clock


timerSFM :: a -> Int -> IO (SFM IO () (Maybe a))
timerSFM a n = do
  t0 <- getCurrentTime
  simpleSFM f t0
  where
    f t () = do
      t' <- getCurrentTime
      if (truncate (diffUTCTime t' t) :: Int) < n then
        return (t, Nothing)
      else
        -- putStrLn $ show $ (diffUTCTime t' t)
        return (t', Just a)


main :: IO ()
main = return ()
