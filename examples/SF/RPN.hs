-----------------------------------------------------------------------------
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016,
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
-----------------------------------------------------------------------------
-- A simple calculator
-----------------------------------------------------------------------------

-- {-# LANGUAGE Arrows #-}

module Main where

import Control.Arrow

import Data.AFSM.SF
import Data.AFSM.ThreadSF
import Data.Maybe

import Control.Concurrent
import Control.Concurrent.STM

-- import Data.Map (fromList, (!))


data Op = Add | Sub | Mul | Div
  deriving (Eq)

instance Show Op where
  show Add = "+"
  show Sub = "-"
  show Mul = "*"
  show Div = "/"


data Token = Num Int | Op Op | L | R | End
  deriving (Eq)

instance Show Token where
  show (Num x) = show x
  show (Op op) = show op
  show L = "("
  show R = ")"
  show End = ""

-- 3 * (2 - 3) + (4 - 2 * 3)
test1 :: [Token]
test1 = [Num 3, Op Mul, L, Num 2, Op Sub, Num 3, R, Op Add, L, Num 4, Op Sub, Num 2, Op Mul, Num 3, R, End]

-- 3 + 4 * 2 / (1 - 5) * 2 + 3
test2 :: [Token]
test2 = [Num 3, Op Add, Num 4, Op Mul, Num 2, Op Div, L, Num 1, Op Sub, Num 5, R, Op Mul, Num 2, Op Add, Num 3, End]


-- State machines

trans0 :: [Token] -> Token -> ([Token], [Token])
trans0 xs End = ([End], xs)
trans0 xs (Num x) = (xs, [Num x])
trans0 xs L = (L:xs, [])
trans0 xs R = let (x0, x1) = span (L /=) xs in (drop 1 x1, x0)
trans0 xs op =
  (op:x1, x0)
  where
    f0 = (\x -> x == Op Mul || x == Op Div)
    (x0, x1) = span f0 xs


-- the SF converting infix to postfix
--
--   Token /---------\ [Token]
--  >----->| in2post |>------->
--         \---------/
--
in2post :: SF Token [Token]
in2post = simpleSF trans0 [End]

post1 :: [Token]
post1 = concat $ getRet in2post test1

post2 :: [Token]
post2 = concat $ getRet in2post test2

f :: Op -> Int -> Int -> Int
f Add x y = x + y
f Sub x y = x - y
f Mul x y = x * y
f Div x y = quot x y

trans1 :: [Int] -> Token -> ([Int], Maybe Int)
trans1 [] End        = ([], Just 0)
trans1 (x:_) End     = ([], Just x)
trans1 xs (Num x)    = (x:xs, Nothing)
trans1 (x:y:xs) (Op o) = (f o y x : xs, Nothing)
trans1 xs _          = (xs, Nothing)

-- the SF evaluating postfix expression
--
--   Token /-----------\ Maybe Int
--  >----->| post2ret' |>--------->
--         \-----------/
--
post2ret' :: SF Token (Maybe Int)
post2ret' = simpleSF trans1 []


--
--   [Token] /----------\ [Maybe Int]
--  >------->| post2ret |>----------->
--           \----------/
--
post2ret :: SF [Token] [Maybe Int]
post2ret = execSF post2ret'


-- an example to use Arrow notation
--   the SF composed of in2post and post2ret
--
--         /----------------------------\
--   Token |          [Token]           | [Maybe Int]
--  >----->| in2post >-------> post2ret |>----------->
--         |                            |
--         \----------------------------/
--                     in2ret
--
in2ret :: SF Token [Maybe Int]
in2ret = in2post >>> post2ret
{-
hg = hideStorage

in2ret :: SFH Token [Maybe Int]
in2ret = hg $ proc x -> do
   y <- (hg in2post) -< x
   (hg post2ret) -< y
-}

-- Parsing and evaluating

getRet :: SF a b -> [a] -> [b]
getRet sf xs = snd $ sfexec sf xs

calc :: [Token] -> [Int]
calc xs = catMaybes $ concat $ getRet in2ret xs

isNum :: Char -> Bool
isNum x = elem x "0123456789"

-- parseOp x = (fromList $ zip "()+-*/" [L, R, Op Add, Op Sub, Op Mul, Op Div])!x
parseOp :: Char -> Token
parseOp '(' = L
parseOp ')' = R
parseOp '+' = Op Add
parseOp '-' = Op Sub
parseOp '*' = Op Mul
parseOp '/' = Op Div
parseOp _   = End

parseStr :: String -> [Token]
parseStr = go False
  where
    go False [] = []
    go True  [] = [End]
    go hasTok (x:xs)
      | elem x ",\n" = if hasTok then End : go False xs else go False xs
      | x == ' '     = go hasTok xs
      | isNum x      = let (ys, zs) = span isNum xs in Num (read (x:ys)) : go True zs
      | elem x "()+-*/" = parseOp x : go True xs
      | otherwise    = go hasTok xs

{-
main = do
  getContents >>= (mapM_ putStrLn).(map show).(calc.parseStr)
-}

main :: IO ()
main = do
  s <- getContents
  let tokens  = parseStr s
      numEnds = length (filter (== End) tokens)
  tc <- newBroadcastTChanIO
  tsf <- sf2TSF in2ret
  (tids, ret) <- tsf tc
  myret <- atomically $ dupTChan ret
  done <- newEmptyMVar
  readerTid <- forkIO $ do
    let consume 0 = putMVar done ()
        consume n = do
          mx <- atomically $ readTChan myret
          case mx of
            Just a -> do
              putStrLn (show a)
              consume (n - 1)
            Nothing -> consume n
    consume numEnds
  writeList2TChan tc tokens
  takeMVar done
  mapM_ killThread (readerTid : tids)

-- input samples
-- 3 * (2 - 3) + (4 - 2 * 3), 3 + 4 * 2 / (1 - 5) * 2 + 3
