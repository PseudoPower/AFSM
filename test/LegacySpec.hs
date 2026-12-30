{-# LANGUAGE Arrows #-}
{-# LANGUAGE ExistentialQuantification #-}

module Main (main) where

import Control.Arrow
import Control.Category (Category(..))
import Control.Concurrent
import Control.Concurrent.STM
import Control.Monad (forM_, replicateM, unless)
import Data.IORef
import Data.List (sort)
import Data.Maybe (catMaybes)
import Data.Monoid (Sum(..))
import Data.Sequence (Seq, ViewL(..), empty, viewl, (|>))
import Prelude hiding (id, (.))
import System.Exit (exitFailure)

import Test.HUnit
import Test.QuickCheck

import qualified Control.AFSM as SM
import qualified Control.AFSM.ThreadSM as TSM
import Control.AFSM.Draft.SMMonoid ()
import Control.AFSM.Draft.SMP (SMNode(..), SMP, toSMP)
import qualified Control.AFSM.Draft.Pretty as Pretty

import qualified Data.AFSM as D
import qualified Data.AFSM.Auto as Auto
import qualified Data.AFSM.SFA as SFA
import qualified Data.AFSM.SF as SF
import qualified Data.AFSM.SF.Event as SFE
import qualified Data.AFSM.SFM as SFM
import qualified Data.AFSM.ThreadSF as TSF

--------------------------------------------------------------------------------
-- Helpers: RPN Calculator (SM and SF)
--------------------------------------------------------------------------------

data Op = Add | Sub | Mul | Div
  deriving (Eq, Show)

data Token = Num Int | Op Op | L | R | End
  deriving (Eq, Show)

evalOp :: Op -> Int -> Int -> Int
evalOp Add x y = x + y
evalOp Sub x y = x - y
evalOp Mul x y = x * y
evalOp Div x y = quot x y

rpnTrans0 :: [Token] -> Token -> ([Token], [Token])
rpnTrans0 xs End     = ([End], xs)
rpnTrans0 xs (Num x) = (xs, [Num x])
rpnTrans0 xs L       = (L : xs, [])
rpnTrans0 xs R       = let (x0, x1) = span (L /=) xs in (drop 1 x1, x0)
rpnTrans0 xs op      =
  let isHigh t = t == Op Mul || t == Op Div
      (x0, x1) = span isHigh xs
  in (op : x1, x0)

rpnTrans1 :: [Int] -> Token -> ([Int], Maybe Int)
rpnTrans1 [] End           = ([], Just 0)
rpnTrans1 (x:_) End        = ([], Just x)
rpnTrans1 xs (Num x)       = (x : xs, Nothing)
rpnTrans1 (x:y:xs) (Op op) = (evalOp op y x : xs, Nothing)
rpnTrans1 xs _             = (xs, Nothing)

parseRpnOp :: Char -> Token
parseRpnOp '(' = L
parseRpnOp ')' = R
parseRpnOp '+' = Op Add
parseRpnOp '-' = Op Sub
parseRpnOp '*' = Op Mul
parseRpnOp '/' = Op Div
parseRpnOp _   = End

parseRpnStr :: String -> [Token]
parseRpnStr = go False
  where
    isDigitChar c = c `elem` "0123456789"
    go False [] = []
    go True  [] = [End]
    go hasTok (x:xs)
      | x `elem` ",\n"    = if hasTok then End : go False xs else go False xs
      | x == ' '          = go hasTok xs
      | isDigitChar x     = let (ys, zs) = span isDigitChar xs
                            in Num (read (x : ys)) : go True zs
      | x `elem` "()+-*/" = parseRpnOp x : go True xs
      | otherwise         = go hasTok xs

calcSM :: String -> [Int]
calcSM str =
  let in2post = SM.simpleSM rpnTrans0 [End]
      post2ret = SM.execSM (SM.simpleSM rpnTrans1 [])
      in2ret = in2post SM.>>>> post2ret
  in catMaybes . concat . snd $ SM.exec in2ret (parseRpnStr str)

calcSF :: String -> [Int]
calcSF str =
  let in2post = SF.simpleSF rpnTrans0 [End]
      post2ret = SF.execSF (SF.simpleSF rpnTrans1 [])
      in2ret = in2post >>> post2ret
  in catMaybes . concat . snd $ SF.sfexec in2ret (parseRpnStr str)

--------------------------------------------------------------------------------
-- Helpers: Max-Stack (HelloWorld) & Toys (Fibs, Primes) & Elevator
--------------------------------------------------------------------------------

data StackOP
  = Push Int
  | Pop
  | Max
  deriving (Eq, Show)

instance Arbitrary StackOP where
  arbitrary = frequency
    [ (3, Push <$> arbitrary)
    , (2, pure Pop)
    , (2, pure Max)
    ]

maxStackStep :: ([Int], [Int]) -> StackOP -> (([Int], [Int]), Int)
maxStackStep (xs, []) (Push a)   = ((a : xs, [a]), a)
maxStackStep (xs, y:ys) (Push a) =
  if a >= y then ((a : xs, a : y : ys), a) else ((a : xs, y : ys), a)
maxStackStep ([], ys) Pop        = (([], ys), 0)
maxStackStep (x:xs, []) Pop      = ((xs, []), x)
maxStackStep (x:xs, y:ys) Pop    =
  if x == y then ((xs, ys), x) else ((xs, y : ys), x)
maxStackStep (xs, []) Max        = ((xs, []), 0)
maxStackStep (xs, y:ys) Max      = ((xs, y : ys), y)

naiveMaxStackStep :: [Int] -> StackOP -> ([Int], Int)
naiveMaxStackStep xs (Push a) = (a : xs, a)
naiveMaxStackStep [] Pop      = ([], 0)
naiveMaxStackStep (x:xs) Pop  = (xs, x)
naiveMaxStackStep [] Max      = ([], 0)
naiveMaxStackStep xs Max      = (xs, maximum xs)

maxSM :: SM.SM ([Int], [Int]) StackOP Int
maxSM = SM.simpleSM maxStackStep ([], [])

maxSF :: SF.SF StackOP Int
maxSF = SF.simpleSF maxStackStep ([], [])

fibsSM :: SM.SM (Int, Int) () Int
fibsSM = SM.simpleSM (\(a, b) () -> ((b, a + b), a)) (0, 1)

seqPrimeTest :: ViewL Int -> Int -> Bool
seqPrimeTest EmptyL _ = True
seqPrimeTest (x :< sq) a
  | mod a x == 0 = False
  | x * x > a    = True
  | otherwise    = seqPrimeTest (viewl sq) a

primeSM :: SM.SM (Seq Int) Int (SM.Event Int)
primeSM = SM.simpleSM stepPrime empty
  where
    stepPrime sq a =
      if seqPrimeTest (viewl sq) a
        then (sq |> a, SM.Event a)
        else (sq, SM.NoEvent)

-- Multi-state SM switching test machine (toggles between doubling and adding)
toggleEvenSM :: Int -> SM.SM Int Int Int
toggleEvenSM s0 = SM.newSM evenTF s0
  where
    evenTF s a =
      let s' = s + a
          next = if odd a then SM.newSM oddTF s' else SM.newSM evenTF s'
      in (next, s' * 2)
    oddTF s a =
      let s' = s + a
          next = if odd a then SM.newSM evenTF s' else SM.newSM oddTF s'
      in (next, s')

-- Custom Auto instance for testing Data.AFSM.Auto
newtype CounterAuto a b = CounterAuto (a -> (CounterAuto a b, b))

instance Auto.Auto CounterAuto where
  step (CounterAuto f) a = f a

mkCounterAuto :: Int -> Auto.AUTO Int Int
mkCounterAuto s0 = Auto.AUTO (go s0)
  where
    go s x =
      let s' = s + x
      in (CounterAuto (goCompat s'), s')
    goCompat s x =
      let s' = s + x
      in (CounterAuto (goCompat s'), s')

-- Helper to step TF repeatedly with explicit state
execTF :: SM.TF s a b -> s -> [a] -> (s, [b])
execTF tf0 s0 = go (SM.SM tf0 s0)
  where
    go sm [] = (SM.st sm, [])
    go sm (x:xs) =
      let (sm', y) = SM.step sm x
          (sFinal, ys) = go sm' xs
      in (sFinal, y : ys)

-- Helper to step STF repeatedly with explicit state
execSTF :: SF.STF s a b -> s -> [a] -> (s, [b])
execSTF _ s [] = (s, [])
execSTF (SF.STF f) s (x:xs) =
  let ((stf', s'), y) = f s x
      (sFinal, ys) = execSTF stf' s' xs
  in (sFinal, y : ys)

-- Helper to step SFM across a list
execSFM :: Monad m => SFM.SFM m a b -> [a] -> m (SFM.SFM m a b, [b])
execSFM sfm [] = return (sfm, [])
execSFM sfm (x:xs) = do
  (sfm', y) <- SFM.sfmstep sfm x
  (sfm'', ys) <- execSFM sfm' xs
  return (sfm'', y : ys)

--------------------------------------------------------------------------------
-- HUnit Tests
--------------------------------------------------------------------------------

testSMCore :: Test
testSMCore = TestList
  [ "idSM / constSM / arrSM" ~: do
      SM.smfmap SM.idSM [1, 2, 3 :: Int] @?= [1, 2, 3]
      SM.smfmap (SM.constSM (42 :: Int)) [1, 2, 3 :: Int] @?= [42, 42, 42]
      SM.smfmap (SM.arrSM (* 3)) [1, 2, 3 :: Int] @?= [3, 6, 9]

  , "delaySM / foldlSM / foldlDelaySM / buildSrc" ~: do
      let (sm1, out1) = SM.exec (SM.delaySM (0 :: Int)) [10, 20, 30]
      out1 @?= [0, 10, 20]
      SM.st sm1 @?= 30
      SM.smfmap (SM.foldlSM (+) (0 :: Int)) [1, 2, 3, 4] @?= [1, 3, 6, 10]
      SM.smfmap (SM.foldlDelaySM (+) (0 :: Int)) [1, 2, 3, 4] @?= [0, 1, 3, 6]
      take 6 (SM.buildSrc (SM.foldlDelaySM (const (+ 1)) (0 :: Int))) @?= [0, 1, 2, 3, 4, 5]
      take 5 (SM.buildSrc (SM.foldlDelaySM (+) (1 :: Int))) @?= [1, 2, 4, 8, 16]

  , "SM composition, absorb, product, fanout, choice, concatSM" ~: do
      let sumM = SM.foldlSM (+) (0 :: Int)
          mul2 = SM.arrSM (* (2 :: Int))
          composed = mul2 SM.>>>> sumM
          (composed', outs) = SM.exec composed [1, 2, 3, 4]
      outs @?= [2, 6, 12, 20]
      SM.st composed' @?= ((), 20)

      let absorbed = ((+ 1) SM.^>>> sumM) SM.>>>^ (* 10)
      SM.smfmap absorbed [1, 2, 3 :: Int] @?= [20, 50, 90]

      let prodM = sumM SM.**** SM.foldlSM (*) (1 :: Int)
      SM.smfmap prodM [(1, 2), (3, 4), (5, 2)] @?= [(1, 2), (4, 8), (9, 16)]

      let fanM = SM.arrSM (+ 1) SM.&&&& SM.arrSM (* 2)
      SM.smfmap fanM [1, 2, 3 :: Int] @?= [(2, 2), (3, 4), (4, 6)]

      let choiceM = sumM SM.|||| SM.foldlSM (-) (100 :: Int)
          (choiceM', choiceOut) = SM.exec choiceM [Left 5, Right 10, Left 7, Right 25]
      choiceOut @?= [5, 90, 12, 65]
      SM.st choiceM' @?= (12, 65)

      let listM = SM.arrSM (\n -> [[n], [n * 10]])
      SM.smfmap (SM.concatSM listM) [1, 2 :: Int] @?= [[1, 10], [2, 20]]

  , "Multi-state TF switching in SM" ~: do
      -- Starts in evenTF (doubles sum):
      -- a=2 (even): s'=2, stays evenTF, out=4
      -- a=3 (odd):  s'=5, switches oddTF, out=10
      -- a=4 (even): s'=9, stays oddTF, out=9
      -- a=1 (odd):  s'=10, switches evenTF, out=10
      -- a=2 (even): s'=12, stays evenTF, out=24
      SM.smfmap (toggleEvenSM 0) [2, 3, 4, 1, 2] @?= [4, 10, 9, 10, 24]
  ]

testSMHAndTF :: Test
testSMHAndTF = TestList
  [ "SMH hideStorage, Arrow, ArrowChoice, ArrowApply" ~: do
      let accH :: SM.SMH Int Int
          accH = SM.hideStorage (SM.foldlSM (+) 0)
          pipeline = arr (+ 1) >>> accH >>> arr (* 2)
      SM.smfmap pipeline [1, 2, 3] @?= [4, 10, 18]

      let branchH = left accH >>> (arr (+ 100) ||| arr negate)
      SM.smfmap branchH [Left 3, Right 7, Left 4] @?= [103, -7, 107]

      let dynApply :: SM.SMH (Int, Int) Int
          dynApply = proc (mode, x) -> do
            let chosen = if mode == 0 then arr (+ 10) else arr (* 10)
            app -< (chosen, x)
      SM.smfmap dynApply [(0, 5), (1, 5)] @?= [15, 50]

  , "SMH absorbRSM / absorbLSM" ~: do
      let m0 = SM.foldlSM (+) (0 :: Int)
          m1 = SM.foldlSM (*) (1 :: Int)
          (rM, rOut) = SM.exec (SM.absorbRSM m0 m1) [1, 2, 3]
          (lM, lOut) = SM.exec (SM.absorbLSM m0 m1) [1, 2, 3]
      rOut @?= [1, 3, 18]
      SM.st rM @?= 6
      lOut @?= [1, 3, 18]
      SM.st lM @?= 18

  , "TF shared-storage composition and transSM2TF" ~: do
      -- Stage 1 adds input to shared storage and outputs updated storage;
      -- Stage 2 multiplies shared storage by 2 and outputs old+input
      let tfAdd :: SM.TF Int Int Int
          tfAdd = SM.TF f
            where f s a = let s' = s + a in (SM.newSM f s', s')
          tfMul :: SM.TF Int Int Int
          tfMul = SM.TF f
            where f s b = let s' = s * 2 in (SM.newSM f s', s + b)
          (finalS, outs) = execTF (tfAdd >>> tfMul) 1 [2, 3]
      -- Tick 1: s=1 -> tfAdd: s'=3, b=3 -> tfMul: s''=6, c=3+3=6
      -- Tick 2: s=6 -> tfAdd: s'=9, b=9 -> tfMul: s''=18, c=9+9=18
      outs @?= [6, 18]
      finalS @?= 18

      -- transSM2TF bridges SM with local state t and shared state s
      let localSM :: SM.SM Int (Int, Int) (Int, Int)
          localSM = SM.simpleSM (\t (s, a) -> (t + 1, (s + a, t + s + a))) 100
          bridged = SM.transSM2TF localSM
      execTF bridged 0 [5, 10] @?= (15, [105, 116])
  ]

testArrowLoopAllSix :: Test
testArrowLoopAllSix = TestList
  [ "ArrowLoop on SM (loopSM: post-delay, pre-delay, 2-wire Fibonacci, state-switching)" ~: do
      let addDup = SM.arrSM (\(x, c) -> let y = x + c in (y, y))
          loopPost = SM.loopSM (addDup SM.>>>> SM.secondSM (SM.delaySM (0 :: Int)))
          loopPre  = SM.loopSM (SM.secondSM (SM.delaySM (0 :: Int)) SM.>>>> addDup)
      SM.smfmap loopPost [1, 2, 3, 4, 5] @?= [1, 3, 6, 10, 15]
      SM.smfmap loopPre  [1, 2, 3, 4, 5] @?= [1, 3, 6, 10, 15]

      -- 2-wire product delay inside loopSM (requires lazy tuple matching in productSM/secondSM/loopSM!)
      let fibLoopSM =
            SM.loopSM
              ( SM.secondSM (SM.delaySM (0 :: Int) SM.**** SM.delaySM (1 :: Int))
                  SM.>>>> SM.arrSM (\((), (a, b)) -> (a, (b, a + b)))
              )
      take 8 (SM.simpleSrc fibLoopSM) @?= [0, 1, 1, 2, 3, 5, 8, 13]

  , "ArrowLoop on SMH (proc/rec notation)" ~: do
      let delayH :: Int -> SM.SMH Int Int
          delayH x0 = SM.hideStorage (SM.delaySM x0)
          accSMH :: SM.SMH Int Int
          accSMH = proc x -> do
            rec let y = x + prev
                prev <- delayH 0 -< y
            returnA -< y
      SM.smfmap accSMH [1, 2, 3, 4, 5] @?= [1, 3, 6, 10, 15]

  , "ArrowLoop on TF (Bug A regression: state updates persist across ticks without <<loop>>)" ~: do
      -- TF that updates shared state s -> s + a AND uses delayed feedback wire c!
      let delayLocalTF :: Int -> SM.TF Int Int Int
          delayLocalTF c0 = SM.TF (go c0)
            where
              go prev s cNext = (SM.newSM (go cNext) s, prev)
          statefulStep :: SM.TF Int (Int, Int) (Int, Int)
          statefulStep = SM.TF go
            where
              go s (a, prev) =
                let s' = s + a
                    y  = s' + prev
                in (SM.newSM go s', (y, y))
          loopedTF :: SM.TF Int Int Int
          loopedTF = loop (second (delayLocalTF 0) >>> statefulStep)
          (finalStorage, outputs) = execTF loopedTF 0 [10, 20, 30]
      -- Tick 1: s: 0 -> 10, prev=0  => y=10
      -- Tick 2: s: 10 -> 30, prev=10 => y=40
      -- Tick 3: s: 30 -> 60, prev=40 => y=100
      finalStorage @?= 60
      outputs @?= [10, 40, 100]

  , "ArrowLoop on SF (loopSF, proc/rec, and 2-wire Fibonacci)" ~: do
      let accSF :: SF.SF Int Int
          accSF = proc x -> do
            rec let y = x + prev
                prev <- SF.delaySF 0 -< y
            returnA -< y
      SF.sfmap accSF [1, 2, 3, 4, 5] @?= [1, 3, 6, 10, 15]

      let fibSF :: SF.SF () Int
          fibSF = proc () -> do
            rec a <- SF.delaySF 0 -< b
                b <- SF.delaySF 1 -< a + b
            returnA -< a
      take 8 (SF.simpleSrc fibSF) @?= [0, 1, 1, 2, 3, 5, 8, 13]

  , "ArrowLoop on STF (Bug A regression: state updates persist across ticks without <<loop>>)" ~: do
      let delayLocalSTF :: Int -> SF.STF Int Int Int
          delayLocalSTF c0 = SF.STF (go c0)
            where
              go prev s cNext = ((SF.STF (go cNext), s), prev)
          statefulSTF :: SF.STF Int (Int, Int) (Int, Int)
          statefulSTF = SF.STF go
            where
              go s (a, prev) =
                let s' = s + a
                    y  = s' + prev
                in ((SF.STF go, s'), (y, y))
          loopedSTF :: SF.STF Int Int Int
          loopedSTF = loop (second (delayLocalSTF 0) >>> statefulSTF)
          (finalS, outs) = execSTF loopedSTF 0 [10, 20, 30]
      finalS @?= 60
      outs @?= [10, 40, 100]
      -- Also verify via transSTF2SF
      SF.sfmap (SF.transSTF2SF loopedSTF 0) [10, 20, 30] @?= [10, 40, 100]

  , "ArrowLoop on SFM IO (MonadFix IO feedback loop with persistent state & IO side effects)" ~: do
      ticksRef <- newIORef (0 :: Int)
      effectAdd <- SFM.simpleSFM
        (\count (x, prev) -> do
          modifyIORef' ticksRef (+ 1)
          let count' = count + 1
              y = x + prev
          return (count', (y + count' * 100, y)))
        (0 :: Int)
      let loopedSFM :: SFM.SFM IO Int Int
          loopedSFM = proc x -> do
            rec (outVal, nextPrev) <- effectAdd -< (x, prev)
                prev <- SFM.delaySFM 0 -< nextPrev
            returnA -< outVal
      (_, outs) <- execSFM loopedSFM [1, 2, 3, 4]
      -- y sequence: [1, 3, 6, 10], count' * 100: [100, 200, 300, 400]
      outs @?= [101, 203, 306, 410]
      ticks <- readIORef ticksRef
      ticks @?= 4

      -- 2-wire product delay inside loopSFM in IO
      let fibSFM :: SFM.SFM IO () Int
          fibSFM =
            loop (second (SFM.delaySFM 0 *** SFM.delaySFM 1)
              >>> arr (\((), (a, b)) -> (a, (b, a + b))))
      (_, fibOuts) <- execSFM fibSFM (replicate 8 ())
      fibOuts @?= [0, 1, 1, 2, 3, 5, 8, 13]
  ]

testSFAndVariants :: Test
testSFAndVariants = TestList
  [ "SF Functor, Applicative, Semigroup, Monoid, Num, ArrowChoice, ArrowApply" ~: do
      let s1 = SF.foldlSF (+) (0 :: Int)
          s2 = SF.constSF (10 :: Int)
          numCombined = s1 * 2 + s2
      SF.sfmap numCombined [1, 2, 3] @?= [12, 16, 22]

      let m1 = fmap Sum (SF.foldlSF (+) (0 :: Int))
          m2 = fmap Sum (SF.arrSF (* 10))
      map getSum (SF.sfmap (m1 <> m2 <> mempty) [1, 2, 3]) @?= [11, 23, 36]

      let dynSF :: SF.SF (Bool, Int) Int
          dynSF = proc (flag, x) -> do
            let f = if flag then arr (+ 5) else arr (* 5)
            app -< (f, x)
      SF.sfmap dynSF [(True, 4), (False, 4)] @?= [9, 20]

  , "STF <-> SF roundtrip" ~: do
      let sfOrig :: SF.SF (Int, Int) (Int, Int)
          sfOrig = SF.simpleSF (\cnt (s, a) -> (cnt + 1, (s + a, s + a + cnt))) 0
          stf = SF.transSF2STF sfOrig
          sfRound = SF.transSTF2SF stf 10
      -- Tick 1: cnt=0, s=10, a=5 -> cnt'=1, s'=15, b=15
      -- Tick 2: cnt=1, s=15, a=3 -> cnt'=2, s'=18, b=19
      SF.sfmap sfRound [5, 3] @?= [15, 19]

  , "SFA safe Category and sfaexec (Bug B regression)" ~: do
      let sfa1 = SFA.simpleSFA (\s a -> (s + a, [s, a])) (0 :: Int)
      snd (SFA.sfaexec sfa1 [1, 2, 3]) @?= [0, 1, 1, 2, 3, 3]

      -- Category identity & composition on SFA
      let sfaDup = SFA.simpleSFA (\() x -> ((), [x, x + 1])) ()
          sfaComposed = sfaDup . id . sfa1
      snd (SFA.sfaexec (id . sfa1) [1, 2, 3]) @?= [0, 1, 1, 2, 3, 3]
      snd (SFA.sfaexec sfaComposed [1, 2]) @?= [0, 1, 1, 2, 1, 2, 2, 3]

  , "Auto existential stepping" ~: do
      let a0 = mkCounterAuto 0
          (a1, y1) = Auto.step a0 5
          (a2, y2) = Auto.step a1 7
          (_,  y3) = Auto.step a2 3
      [y1, y2, y3] @?= [5, 12, 15]

  , "SFM pure Maybe and IO ArrowChoice" ~: do
      let mSfm = SFM.simpleSFM
            (\s x -> if x < 0 then Nothing else Just (s + x, s + x))
            (0 :: Int)
      case mSfm of
        Nothing -> assertFailure "Expected Just SFM"
        Just sfmMay -> do
          fmap snd (execSFM sfmMay [3, 4]) @?= Just [3, 7]
          fmap snd (execSFM sfmMay [3, -1, 4]) @?= Nothing

      sfmL <- SFM.simpleSFM (\s a -> return (s + a, s + a)) (0 :: Int)
      sfmR <- SFM.simpleSFM (\s b -> return (s * b, s * b)) (1 :: Int)
      (_, choiceOuts) <- execSFM (sfmL ||| sfmR) [Left 3, Right 4, Left 5, Right 2]
      choiceOuts @?= [3, 4, 8, 8]
  ]

testFunctorsAndEvents :: Test
testFunctorsAndEvents = TestList
  [ "SMFunctor instances ([], Maybe, Either, (,), (->), Event)" ~: do
      let acc = SM.foldlSM (+) (10 :: Int)
      SM.smfmap acc (Just 5) @?= Just 15
      SM.smfmap acc (Nothing :: Maybe Int) @?= Nothing
      SM.smfmap acc (Right 5 :: Either String Int) @?= Right 15
      SM.smfmap acc (Left "err" :: Either String Int) @?= Left "err"
      SM.smfmap acc ("tag", 5 :: Int) @?= ("tag", 15)
      (SM.smfmap acc (* 2)) (4 :: Int) @?= 18
      SM.smfmap acc (SM.Event 5) @?= SM.Event 15
      SM.smfmap acc (SM.NoEvent :: SM.Event Int) @?= SM.NoEvent

  , "FunctorSF instances & Kleisli-like operators (>>>=, >==>)" ~: do
      let acc = SF.foldlSF (+) (0 :: Int)
      SF.sfmap acc (Just 7) @?= Just 7
      SF.sfmap acc (Right 8 :: Either String Int) @?= Right 8
      SF.sfmap acc ("k", 9 :: Int) @?= ("k", 9)

      let posOnly :: SF.SF Int (Maybe Int)
          posOnly = SF.arrSF (\x -> if x > 0 then Just (x * 2) else Nothing)
          addHistory :: SF.SF Int (Maybe Int)
          addHistory = fmap Just (SF.foldlSF (+) 0)
          kleisliSF = posOnly SF.>==> addHistory
      (Just 3 SF.>>>= posOnly) @?= Just 6
      ([1, 2] SF.>>>= SF.arrSF (\x -> [x, x * 10 :: Int])) @?= [1, 10, 2, 20]
      SF.sfmap kleisliSF [1, -5, 3, 2] @?= [Just 2, Nothing, Just 8, Just 12]

  , "Control.AFSM Event instances & combinators (Bug D)" ~: do
      -- Applicative / Monad / extractEvents
      (pure (+ 10) <*> SM.Event (5 :: Int)) @?= SM.Event 15
      (SM.ErrEvent "e1" <*> (SM.ErrEvent "e2" :: SM.Event Int)) @?= (SM.ErrEvent "e1,e2" :: SM.Event Int)
      (SM.Event (3 :: Int) >>= \x -> SM.Event (x * 4)) @?= SM.Event 12
      SM.extractEvents [SM.Event 1, SM.NoEvent, SM.Event 2, SM.ExitEvent, SM.Event 3] @?= [1, 2 :: Int]
      SM.extractEvents [SM.Event 1, SM.ErrEvent "boom", SM.Event 2] @?= [1 :: Int]

      -- holdSM, filterSM, dropSM, edgeSM, eventSM, slowdownSM
      SM.smfmap (SM.holdSM (0 :: Int))
        [SM.NoEvent, SM.Event 4, SM.NoEvent, SM.ErrEvent "x", SM.Event 9, SM.ExitEvent]
        @?= [0, 4, 4, 4, 9, 9]
      SM.smfmap (SM.filterSM even) [1, 2, 3, 4 :: Int]
        @?= [SM.NoEvent, SM.Event 2, SM.NoEvent, SM.Event 4]
      SM.smfmap SM.dropSM [1, 1, 2, 2, 2, 3, 1 :: Int]
        @?= [SM.Event 1, SM.NoEvent, SM.Event 2, SM.NoEvent, SM.NoEvent, SM.Event 3, SM.Event 1]
      SM.smfmap SM.edgeSM [False, True, True, False, True]
        @?= [SM.NoEvent, SM.Event (), SM.NoEvent, SM.NoEvent, SM.Event ()]

      let evAcc = SM.eventSM (SM.foldlSM (+) (0 :: Int))
      SM.smfmap evAcc [SM.Event 3, SM.NoEvent, SM.ErrEvent "bad", SM.Event 7, SM.ExitEvent]
        @?= [SM.Event 3, SM.NoEvent, SM.ErrEvent "bad", SM.Event 10, SM.ExitEvent]

      let burstSM = SM.arrSM (\xs -> xs :: [Int])
      SM.smfmap (SM.slowdownSM burstSM) [[10, 20], [], [30], [], []]
        @?= [SM.Event 10, SM.Event 20, SM.Event 30, SM.NoEvent, SM.NoEvent]

  , "Data.AFSM.SF.Event instances & combinators (Bug D)" ~: do
      (fmap (* 3) (SFE.Event (4 :: Int))) @?= SFE.Event 12
      (pure (+ 1) <*> SFE.Event (4 :: Int)) @?= SFE.Event 5
      (SFE.NoEvent <*> SFE.Event (4 :: Int)) @?= (SFE.NoEvent :: SFE.Event Int)
      (SFE.Event (5 :: Int) >>= \x -> SFE.Event (x + 2)) @?= SFE.Event 7
      SFE.isEvent (SFE.Event (1 :: Int)) @?= True
      SFE.isNoEvent (SFE.NoEvent :: SFE.Event Int) @?= True
      SFE.fromEvent 99 SFE.NoEvent @?= (99 :: Int)
      SFE.eventToMaybe (SFE.Event (7 :: Int)) @?= Just 7
      SFE.maybeToEvent (Just (7 :: Int)) @?= SFE.Event 7

      SF.sfmap SFE.extractEventsSF [[SFE.Event 1, SFE.NoEvent, SFE.Event 2], [SFE.NoEvent]]
        @?= [[1, 2 :: Int], []]
      SF.sfmap (SF.holdSF (0 :: Int)) [SFE.NoEvent, SFE.Event 5, SFE.NoEvent, SFE.Event 8]
        @?= [0, 5, 5, 8]
      SF.sfmap SF.dropSF [1, 1, 2, 2, 3 :: Int]
        @?= [SFE.Event 1, SFE.NoEvent, SFE.Event 2, SFE.NoEvent, SFE.Event 3]
      SF.sfmap (SF.filterSF (> 0)) [-1, 2, 0, 5 :: Int]
        @?= [SFE.NoEvent, SFE.Event 2, SFE.NoEvent, SFE.Event 5]
      SF.sfmap SFE.edgeSF [False, True, True, False, True]
        @?= [SFE.NoEvent, SFE.Event (), SFE.NoEvent, SFE.NoEvent, SFE.Event ()]
      SF.sfmap (SFE.eventSF (SF.foldlSF (+) (0 :: Int)))
        [SFE.Event 4, SFE.NoEvent, SFE.Event 6]
        @?= [SFE.Event 4, SFE.NoEvent, SFE.Event 10]
      SF.sfmap (SFE.slowdownSF (SF.arrSF id)) [[1, 2], [], [3], [] :: [Int]]
        @?= [SFE.Event 1, SFE.Event 2, SFE.Event 3, SFE.NoEvent]
      SF.sfmap (SFE.accumSF (10 :: Int)) [SFE.NoEvent, SFE.Event (+ 5), SFE.NoEvent, SFE.Event (* 2)]
        @?= [SFE.NoEvent, SFE.Event 15, SFE.NoEvent, SFE.Event 30]
  ]

testSMPAndPretty :: Test
testSMPAndPretty = TestList
  [ "SMP AST reification and persistence across steps (Bug C regression)" ~: do
      let incP :: SMP Int Int
          incP = toSMP "inc" (SM.simpleSM (\s a -> (s + 1, a + s)) 1)
          dblP :: SMP Int Int
          dblP = toSMP "dbl" (SM.arrSM (* 2))
          compP :: SMP (Int, Int) ((Int, Int), Int)
          compP = first (incP >>> dblP) &&& arr snd
          expectedAST = SMFano (SMFst (SMComp (SMName "inc") (SMName "dbl"))) SMArr
      SM.st compP @?= expectedAST
      let (compP', outs) = SM.exec compP [(10, 99), (10, 88), (10, 77)]
      -- inc outputs: 10+1=11, 10+2=12, 10+3=13; dbl outputs: 22, 24, 26
      outs @?= [((22, 99), 99), ((24, 88), 88), ((26, 77), 77)]
      -- Critical Bug C check: AST in st must NOT lose SMFst/SMComp after stepping!
      SM.st compP' @?= expectedAST

      -- Also test proc notation on SMP (as in examples/SM/Clock.hs)
      let procP :: SMP Int (Int, Int)
          procP = proc x -> do
            y <- incP -< x
            z <- dblP -< y
            returnA -< (y, z)
      SM.smfmap procP [5, 5] @?= [(6, 12), (7, 14)]

  , "Pretty diagram combinators & total handling of empty/edge cases (Bug C regression)" ~: do
      -- Normal composition & stepping preserves non-empty diagram state
      let (ttAfter, ttOuts) = SM.exec Pretty.ttSM [1, 2, 3]
      ttOuts @?= [2, 6, 12]
      assertBool "Pretty diagram non-empty" (not (null (SM.st Pretty.ttSM)))
      assertBool "Pretty diagram preserved after stepping" (not (null (SM.st ttAfter)))

      -- Edge cases that previously crashed with head [] or non-exhaustive patterns
      Pretty.ppsid 1 "" @?= "\n"
      Pretty.ppsid 2 "" @?= "\n"
      Pretty.ppsid 99 "abc" @?= "abc"
      Pretty.ppsa 1 "" "" @?= ""
      Pretty.ppsa 99 "a" "b" @?= "a b"
      Pretty.solvePipesHelper [] @?= ([], [])
      Pretty.solvePipesHelper [(0, 0)] @?= ([], [])
      Pretty.findInputs ["", "- a -", ""] @?= [1]
  ]

testClassicExamples :: Test
testClassicExamples = TestList
  [ "RPN Calculator expressions (SM and SF)" ~: do
      calcSM "3 * (2 - 3) + (4 - 2 * 3)" @?= [-5]
      calcSM "3 + 4 * 2 / (1 - 5) * 2 + 3" @?= [2]
      calcSM "3 * (2 - 3) + (4 - 2 * 3), 3 + 4 * 2 / (1 - 5) * 2 + 3\n" @?= [-5, 2]

      calcSF "3 * (2 - 3) + (4 - 2 * 3)" @?= [-5]
      calcSF "3 + 4 * 2 / (1 - 5) * 2 + 3" @?= [2]
      calcSF "3 * (2 - 3) + (4 - 2 * 3), 3 + 4 * 2 / (1 - 5) * 2 + 3\n" @?= [-5, 2]

  , "Max-Stack (HelloWorld SM and SF)" ~: do
      let ops = [Push 5, Push 3, Push 2, Max, Push 7, Max, Pop, Max]
      SM.smfmap maxSM ops @?= [5, 3, 2, 5, 7, 7, 7, 5]
      SF.sfmap  maxSF ops @?= [5, 3, 2, 5, 7, 7, 7, 5]

  , "Fibonacci & Primes (Toys)" ~: do
      take 15 (SM.simpleSrc fibsSM)
        @?= [0, 1, 1, 2, 3, 5, 8, 13, 21, 34, 55, 89, 144, 233, 377]
      take 25 (SM.extractEvents (SM.smfmap primeSM [2..]))
        @?= [2, 3, 5, 7, 11, 13, 17, 19, 23, 29, 31, 37, 41, 43, 47, 53, 59, 61, 67, 71, 73, 79, 83, 89, 97]
  ]

testConcurrentThreadSF :: Test
testConcurrentThreadSF = TestList
  [ "ThreadSF IOSF composed concurrent pipeline" ~: do
      let stage1 :: SF.SF Int [Int]
          stage1 = SF.arrSF (\x -> [x * 2])
          stage2 :: SF.SF Int [Int]
          stage2 = fmap (: []) (SF.foldlSF (+) 0)
      tsf1 <- TSF.sf2TSF stage1
      tsf2 <- TSF.sf2TSF stage2
      let pipeline = TSF.composeTSF tsf2 (TSF.composeTSF tsf1 TSF.idTSF)
      inCh <- newBroadcastTChanIO
      (tids, outCh) <- pipeline inCh
      readerCh <- atomically $ dupTChan outCh
      TSF.writeList2TChan inCh [1, 2, 3, 4, 5]
      results <- replicateM 5 (atomically $ readTChan readerCh)
      mapM_ killThread tids
      results @?= [2, 6, 12, 20, 30]

  , "ThreadSM basic channel helpers" ~: do
      ch <- newBroadcastTChanIO
      (_, ch') <- TSM.composeTSM TSM.idTSM TSM.idTSM ch
      dupCh <- atomically $ dupTChan ch'
      TSM.writeList2TChan ch [10, 20, 30 :: Int]
      xs <- replicateM 3 (atomically $ readTChan dupCh)
      xs @?= [10, 20, 30]

  , "ThreadSF IOSFM concurrent multi-producer thread safety (Bug E regression)" ~: do
      -- Shared stateful SFM IO counter stepped concurrently from 4 input channels!
      -- Yielding inside the IO transition deliberately widens the race window that
      -- previously clobbered state under readIORef -> sf a -> writeIORef.
      counterSFM <- SFM.simpleSFM
        (\s dx -> do
          yield
          let s' = s + dx
          return (s', [s']))
        (0 :: Int)
      tsf <- TSF.sfm2TSF counterSFM

      let numWorkers = 4
          itemsPerWorker = 50
          totalItems = numWorkers * itemsPerWorker

      inChans <- replicateM numWorkers newBroadcastTChanIO
      attached <- mapM tsf inChans
      outChan <- case attached of
        (_, ch) : _ -> pure ch
        []          -> assertFailure "expected at least one attached worker" >> error "unreachable"
      let workerTids = concatMap fst attached
          -- All calls to the same `tsf` share the same underlying broadcast output TChan

      readerCh <- atomically $ dupTChan outChan

      -- Launch 4 concurrent producers writing simultaneously
      dones <- replicateM numWorkers newEmptyMVar
      forM_ (zip inChans dones) $ \(ch, doneVar) ->
        forkIO $ do
          TSF.writeList2TChan ch (replicate itemsPerWorker 1)
          putMVar doneVar ()

      mapM_ takeMVar dones
      outputs <- replicateM totalItems (atomically $ readTChan readerCh)
      mapM_ killThread workerTids

      -- With proper MVar serialization, outputs on outChan are strictly [1..200]
      -- with zero duplicate or lost increments!
      sort outputs @?= [1 .. totalItems]
      outputs @?= [1 .. totalItems]
  ]

--------------------------------------------------------------------------------
-- QuickCheck Properties: Arrow Laws, ArrowChoice Laws, Max-Stack Equivalence
--------------------------------------------------------------------------------

prop_sfArrowIdentity :: [Int] -> Bool
prop_sfArrowIdentity xs =
  let f = SF.foldlSF (+) 0 >>> SF.arrSF (* 3)
  in SF.sfmap (id >>> f) xs == SF.sfmap f xs
     && SF.sfmap (f >>> id) xs == SF.sfmap f xs

prop_sfArrowAssoc :: [Int] -> Bool
prop_sfArrowAssoc xs =
  let f = SF.foldlSF (+) 1
      g = SF.delaySF 0
      h = SF.foldlSF (-) 100
  in SF.sfmap ((f >>> g) >>> h) xs == SF.sfmap (f >>> (g >>> h)) xs

prop_sfArrowFirstFunctor :: [(Int, Int)] -> Bool
prop_sfArrowFirstFunctor pairs =
  let f = SF.foldlSF (+) 0
      g = SF.delaySF 5 >>> SF.arrSF (* 2)
  in SF.sfmap (first (f >>> g)) pairs == SF.sfmap (first f >>> first g) pairs

prop_sfArrowFirstExchange :: [(Int, Int)] -> Bool
prop_sfArrowFirstExchange pairs =
  let f = SF.foldlSF (+) 0
      h = (+ 7)
  in SF.sfmap (first f >>> arr (id *** h)) pairs
       == SF.sfmap (arr (id *** h) >>> first f) pairs

prop_sfArrowChoiceFunctor :: [Either Int Int] -> Bool
prop_sfArrowChoiceFunctor xs =
  let f = SF.foldlSF (+) 0
      g = SF.delaySF 1 >>> SF.arrSF (* 2)
  in SF.sfmap (left (f >>> g)) xs == SF.sfmap (left f >>> left g) xs

prop_smhArrowLaws :: [Int] -> Bool
prop_smhArrowLaws xs =
  let f = SM.hideStorage (SM.foldlSM (+) 0)
      g = SM.hideStorage (SM.delaySM 1)
      h = arr (* 2)
  in SM.smfmap ((f >>> g) >>> h) xs == SM.smfmap (f >>> (g >>> h)) xs
     && SM.smfmap (id >>> f) xs == SM.smfmap f xs
     && SM.smfmap (f >>> id) xs == SM.smfmap f xs

prop_tfSharedArrowAssoc :: Int -> [Int] -> Bool
prop_tfSharedArrowAssoc s0 xs =
  let f :: SM.TF Int Int Int
      f = SM.TF go where go s a = (SM.newSM go (s + a), s + a)
      g :: SM.TF Int Int Int
      g = SM.TF go where go s a = (SM.newSM go (s - 1), a * 2)
      h :: SM.TF Int Int Int
      h = arr (+ 3)
  in execTF ((f >>> g) >>> h) s0 xs == execTF (f >>> (g >>> h)) s0 xs

prop_maxStackMatchesNaive :: [StackOP] -> Bool
prop_maxStackMatchesNaive ops =
  let naiveSM = SM.simpleSM naiveMaxStackStep []
  in SM.smfmap maxSM ops == SM.smfmap naiveSM ops
     && SF.sfmap maxSF ops == SM.smfmap naiveSM ops

runQuickCheckProps :: IO Bool
runQuickCheckProps = do
  results <- sequence
    [ quickCheckResult (withMaxSuccess 100 prop_sfArrowIdentity)
    , quickCheckResult (withMaxSuccess 100 prop_sfArrowAssoc)
    , quickCheckResult (withMaxSuccess 100 prop_sfArrowFirstFunctor)
    , quickCheckResult (withMaxSuccess 100 prop_sfArrowFirstExchange)
    , quickCheckResult (withMaxSuccess 100 prop_sfArrowChoiceFunctor)
    , quickCheckResult (withMaxSuccess 100 prop_smhArrowLaws)
    , quickCheckResult (withMaxSuccess 100 prop_tfSharedArrowAssoc)
    , quickCheckResult (withMaxSuccess 100 prop_maxStackMatchesNaive)
    ]
  return (all isSuccess results)

--------------------------------------------------------------------------------
-- Main Runner
--------------------------------------------------------------------------------

allHUnitTests :: Test
allHUnitTests = TestList
  [ TestLabel "SM Core"               testSMCore
  , TestLabel "SMH & TF"              testSMHAndTF
  , TestLabel "ArrowLoop (All 6)"     testArrowLoopAllSix
  , TestLabel "SF, STF, SFA, Auto, SFM" testSFAndVariants
  , TestLabel "Functors & Events"     testFunctorsAndEvents
  , TestLabel "SMP & Pretty"          testSMPAndPretty
  , TestLabel "Classic Examples"      testClassicExamples
  , TestLabel "Concurrent ThreadSF"   testConcurrentThreadSF
  ]

main :: IO ()
main = do
  -- Touch Data.AFSM umbrella export to verify re-exports
  let _ = D.idSF
  testCounts <- runTestTT allHUnitTests
  qcOk <- runQuickCheckProps
  unless (errors testCounts == 0 && failures testCounts == 0 && qcOk) exitFailure
