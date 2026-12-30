{-# LANGUAGE TypeFamilies #-}

-- Intentionally uses default Prelude (no `Prelude hiding`) alongside
-- unqualified `import AFSM` and `import AFSM.Para.Arrow` to verify at compile
-- time that AFSM.Para.Arrow introduces zero name collisions with Prelude or AFSM.
module ParaArrowSpec
  ( paraArrowUnitTests
  , paraArrowQuickCheckProps
  ) where

import Data.Functor.Identity (Identity(..))
import Data.IORef (modifyIORef', newIORef, readIORef)

import Test.HUnit
import Test.QuickCheck

import AFSM
import AFSM.Para.Arrow
import qualified Control.AFSM as LegacySM

--------------------------------------------------------------------------------
-- Generic Polymorphic Pipelines (shared across PSM, legacy SM, and SnapPSM!)
--------------------------------------------------------------------------------

-- | A polymorphic ParaArrow pipeline combining two stateful accumulators using
-- standard 3-character operators.
polyFanoutAndTransform
  :: ParaArrow p
  => p s0 Int Int
  -> p s1 Int Int
  -> p (Combine p s0 s1) Int (Int, Int)
polyFanoutAndTransform m0 m1 =
  (+ 1) ^>> (m0 &&& m1) >>^ (\(x, y) -> (x * 2, y))

-- | A polymorphic ParaArrowChoice pipeline routing Left/Right branches independently.
polyChoiceRoute
  :: ParaArrowChoice p
  => p s0 Int Int
  -> p s1 Int Int
  -> p (Combine p s0 s1) (Either Int Int) Int
polyChoiceRoute onLeft onRight =
  (onLeft +++ onRight) >>^ either (* 10) negate

-- | A polymorphic ParaArrowLoop pipeline constructing a running sum from a
-- unit-delay component and pure wiring.
polyFeedbackSum
  :: ParaArrowLoop p
  => p s Int Int
  -> p s Int Int
polyFeedbackSum unitDelay =
  loop (second unitDelay >>^ (\(x, prev) -> let s = x + prev in (s, s)))

--------------------------------------------------------------------------------
-- Unit Tests
--------------------------------------------------------------------------------

paraArrowUnitTests :: Test
paraArrowUnitTests = TestLabel "AFSM.Para.Arrow" $ TestList
  [ TestCase $ do
      -- PSM Identity: ParaCategory + ParaArrow + exact state preservation on ^>> / >>^
      let m :: PSM Identity (Int, Int) Int Int
          m = (* 2) ^>> (foldlPSM (+) 0 &&& foldlPSM max 0) >>^ uncurry (+)
          (m', outs) = execPurePSM m [3, 1, 5]
      -- inputs after (*2): [6, 2, 10]
      -- sums:  [6, 8, 18], maxes: [6, 6, 10] -> sum+max: [12, 14, 28]
      assertEqual "PSM ^>> &&& >>^ outputs" [12, 14, 28] outs
      assertEqual "PSM exact composite state preserved without ()" (18, 10) (getState m')

      -- Mirror operators (^<<, <<^, <<<, >>>, pid, arr, returnA, dimapPara)
      let seqLR :: PSM Identity (Int, Int) Int Int
          seqLR = foldlPSM (+) 0 >>> delayPSM 100
          seqRL :: PSM Identity (Int, Int) Int Int
          seqRL = delayPSM 100 <<< foldlPSM (+) 0
          (sLR, outLR) = execPurePSM seqLR [1, 2, 3]
          (sRL, outRL) = execPurePSM seqRL [1, 2, 3]
      assertEqual "PSM >>> and <<< outputs match" [100, 1, 3] outLR
      assertEqual "PSM >>> equals <<< outputs" outLR outRL
      assertEqual "PSM >>> and <<< state order matches" (6, 6) (getState sLR)
      assertEqual "PSM >>> equals <<< state" (getState sLR) (getState sRL)

      let mirrored :: PSM Identity Int Int Int
          mirrored = (+ 10) ^<< (foldlPSM (+) 0 <<^ (* 2))
          dimapped :: PSM Identity Int Int Int
          dimapped = dimapPara (* 2) (+ 10) (foldlPSM (+) 0)
      assertEqual "PSM ^<< / <<^ matches dimapPara"
        (evalPurePSM mirrored [1, 2, 3])
        (evalPurePSM dimapped [1, 2, 3])
      assertEqual "PSM pid & returnA identity"
        [1, 2, 3 :: Int]
        (evalPurePSM (pid >>> returnA >>> arr (+ (0 :: Int))) [1, 2, 3])

  , TestCase $ do
      -- PSM: first, second, ***, left, right, +++, |||
      let prodM :: PSM Identity (Int, Int) (Int, Int) (Int, Int)
          prodM = first (foldlPSM (+) 0) >>> second (foldlPSM (*) 1)
          (prodM', prodOuts) = execPurePSM prodM [(1, 2), (3, 4), (5, 2)]
      assertEqual "PSM first >>> second outputs" [(1, 2), (4, 8), (9, 16)] prodOuts
      assertEqual "PSM first >>> second state" (9, 16) (getState prodM')

      let parM :: PSM Identity (Int, Int) (Int, Int) (Int, Int)
          parM = foldlPSM (+) 0 *** foldlPSM (*) 1
          (parM', parOuts) = execPurePSM parM [(1, 2), (3, 4), (5, 2)]
      assertEqual "PSM *** outputs" prodOuts parOuts
      assertEqual "PSM *** state" (9, 16) (getState parM')

      let choiceM :: PSM Identity (Int, Int) (Either Int Int) (Either Int Int)
          choiceM = foldlPSM (+) 0 +++ foldlPSM max 0
          (choiceM', choiceOuts) =
            execPurePSM choiceM [Left 4, Right 9, Left 6, Right 3]
      assertEqual "PSM +++ outputs" [Left 4, Right 9, Left 10, Right 9] choiceOuts
      assertEqual "PSM +++ isolates branch states" (10, 9) (getState choiceM')

      let faninM :: PSM Identity (Int, Int) (Either Int Int) Int
          faninM = foldlPSM (+) 0 ||| foldlPSM max 0
          (_, faninOuts) = execPurePSM faninM [Left 4, Right 9, Left 6, Right 3]
      assertEqual "PSM ||| outputs" [4, 9, 10, 9] faninOuts

      let lrM :: PSM Identity (Int, Int) (Either Int Int) (Either Int Int)
          lrM = left (foldlPSM (+) 0) >>> right (foldlPSM max 0)
          (lrM', lrOuts) = execPurePSM lrM [Left 4, Right 9, Left 6, Right 3]
      assertEqual "PSM left >>> right outputs" choiceOuts lrOuts
      assertEqual "PSM left >>> right state" (10, 9) (getState lrM')

  , TestCase $ do
      -- PSM: ParaArrowLoop in Identity and IO (MonadFix)
      let fbPure :: PSM Identity Int Int Int
          fbPure = polyFeedbackSum (delayPSM 0)
          (fbPure', pureOuts) = execPurePSM fbPure [1, 2, 3, 4, 5]
      assertEqual "PSM Identity loop outputs" [1, 3, 6, 10, 15] pureOuts
      assertEqual "PSM Identity loop state" 15 (getState fbPure')

      logRef <- newIORef ([] :: [Int])
      let loggedDelay :: PSM IO Int Int Int
          loggedDelay = mkPSM (\s a -> modifyIORef' logRef (s :) >> pure (a, s)) 0
          fbIO :: PSM IO Int Int Int
          fbIO = polyFeedbackSum loggedDelay
      (fbIO', ioOuts) <- execPSM fbIO [10, 20, 30]
      logged <- reverse <$> readIORef logRef
      assertEqual "PSM IO loop outputs" [10, 30, 60] ioOuts
      assertEqual "PSM IO loop state" 60 (getState fbIO')
      assertEqual "PSM IO loop recorded previous delayed states" [0, 10, 30] logged

  , TestCase $ do
      -- Legacy 2016 SM: full ParaCategory / ParaArrow / ParaArrowChoice / ParaArrowLoop
      let smPipe :: LegacySM.SM (Int, Int) Int Int
          smPipe = (* 2) ^>> (LegacySM.foldlSM (+) 0 &&& LegacySM.foldlSM max 0) >>^ uncurry (+)
          (smPipe', smOuts) = LegacySM.exec smPipe [3, 1, 5]
      assertEqual "Legacy SM ^>> &&& >>^ outputs" [12, 14, 28] smOuts
      assertEqual "Legacy SM exact composite state" (18, 10) (LegacySM.st smPipe')

      let smSeqLR :: LegacySM.SM (Int, Int) Int Int
          smSeqLR = LegacySM.foldlSM (+) 0 >>> LegacySM.delaySM 100
          smSeqRL :: LegacySM.SM (Int, Int) Int Int
          smSeqRL = LegacySM.delaySM 100 <<< LegacySM.foldlSM (+) 0
      assertEqual "Legacy SM >>> equals <<<"
        (snd (LegacySM.exec smSeqLR [1, 2, 3]))
        (snd (LegacySM.exec smSeqRL [1, 2, 3]))

      let smProd :: LegacySM.SM (Int, Int) (Int, Int) (Int, Int)
          smProd = LegacySM.foldlSM (+) 0 *** LegacySM.foldlSM (*) 1
          (smProd', smProdOuts) = LegacySM.exec smProd [(1, 2), (3, 4), (5, 2)]
      assertEqual "Legacy SM *** outputs" [(1, 2), (4, 8), (9, 16)] smProdOuts
      assertEqual "Legacy SM *** state" (9, 16) (LegacySM.st smProd')

      let smChoice :: LegacySM.SM (Int, Int) (Either Int Int) Int
          smChoice = LegacySM.foldlSM (+) 0 ||| LegacySM.foldlSM max 0
          (smChoice', smChoiceOuts) =
            LegacySM.exec smChoice [Left 4, Right 9, Left 6, Right 3]
      assertEqual "Legacy SM ||| outputs" [4, 9, 10, 9] smChoiceOuts
      assertEqual "Legacy SM ||| state" (10, 9) (LegacySM.st smChoice')

      let smLoop :: LegacySM.SM Int Int Int
          smLoop = polyFeedbackSum (LegacySM.delaySM 0)
          (smLoop', smLoopOuts) = LegacySM.exec smLoop [1, 2, 3, 4, 5]
      assertEqual "Legacy SM loop outputs" [1, 3, 6, 10, 15] smLoopOuts
      assertEqual "Legacy SM loop state" 15 (LegacySM.st smLoop')

  , TestCase $ do
      -- Polymorphic reuse across PSM Identity, legacy SM, and StatelessArrow SnapPSM!
      let xs = [2, 5, 1, 4 :: Int]
          viaPSM = evalPurePSM
            (polyFanoutAndTransform (foldlPSM (+) 0) (foldlPSM max 0))
            xs
          viaSM = snd $ LegacySM.exec
            (polyFanoutAndTransform (LegacySM.foldlSM (+) 0) (LegacySM.foldlSM max 0))
            xs
          viaSnap = evalPureSnapPSM
            (runStatelessArrow $
              polyFanoutAndTransform
                (StatelessArrow (snapFoldl (+) 0))
                (StatelessArrow (snapFoldl max 0)))
            xs
      assertEqual "Polymorphic ParaArrow matches across PSM and SM" viaPSM viaSM
      assertEqual "Polymorphic ParaArrow matches across PSM and StatelessArrow SnapPSM" viaPSM viaSnap

      let eXs = [Left 2, Right 5, Left 3, Right 1 :: Either Int Int]
          choicePSM = evalPurePSM
            (polyChoiceRoute (foldlPSM (+) 0) (foldlPSM max 0))
            eXs
          choiceSM = snd $ LegacySM.exec
            (polyChoiceRoute (LegacySM.foldlSM (+) 0) (LegacySM.foldlSM max 0))
            eXs
          choiceSnap = evalPureSnapPSM
            (runStatelessArrow $
              polyChoiceRoute
                (StatelessArrow (snapFoldl (+) 0))
                (StatelessArrow (snapFoldl max 0)))
            eXs
      assertEqual "Polymorphic ParaArrowChoice matches across PSM and SM" choicePSM choiceSM
      assertEqual "Polymorphic ParaArrowChoice matches across PSM and SnapPSM" choicePSM choiceSnap

      let loopSnap = evalPureSnapPSM
            (runStatelessArrow $ polyFeedbackSum (StatelessArrow (snapDelay 0)))
            [1, 2, 3, 4, 5 :: Int]
      assertEqual "Polymorphic ParaArrowLoop works on StatelessArrow SnapPSM"
        [1, 3, 6, 10, 15]
        loopSnap

      -- StatelessArrow (->) sanity check
      let pureFn :: Int -> (Int, Int)
          pureFn = runStatelessArrow (arr (+ 1) >>> (arr (* 2) &&& arr (* 3)))
      assertEqual "StatelessArrow (->)" (8, 12) (pureFn 3)
  ]

--------------------------------------------------------------------------------
-- QuickCheck Properties
--------------------------------------------------------------------------------

-- | Verify AFSM.Para.Arrow operators agree bit-for-bit with explicit 4-char
-- operators on both modern PSM and legacy SM.
prop_paraArrowMatchesFourCharOps :: [Int] -> [Either Int Int] -> Property
prop_paraArrowMatchesFourCharOps xs eXs =
  let psmShort =
        (* 3) ^>> (foldlPSM (+) (0 :: Int) >>> (delayPSM 0 &&& foldlPSM max 0)) >>^ uncurry (-)
      psmLong =
        lmapPSM (* 3) (rmapPSM (uncurry (-)) (foldlPSM (+) (0 :: Int) >>>> (delayPSM 0 &&&& foldlPSM max 0)))
      smShort =
        (* 3) ^>> (LegacySM.foldlSM (+) (0 :: Int) >>> (LegacySM.delaySM 0 &&& LegacySM.foldlSM max 0)) >>^ uncurry (-)
      smLong =
        ((* 3) LegacySM.^>>> (LegacySM.foldlSM (+) (0 :: Int) LegacySM.>>>> (LegacySM.delaySM 0 LegacySM.&&&& LegacySM.foldlSM max 0))) LegacySM.>>>^ uncurry (-)

      (pS, outPS) = execPurePSM psmShort xs
      (pL, outPL) = execPurePSM psmLong xs
      (sS, outSS) = LegacySM.exec smShort xs
      (sL, outSL) = LegacySM.exec smLong xs

      cPsmShort = foldlPSM (+) (0 :: Int) ||| foldlPSM max 0
      cPsmLong  = foldlPSM (+) (0 :: Int) |||| foldlPSM max 0
      cSmShort  = LegacySM.foldlSM (+) (0 :: Int) ||| LegacySM.foldlSM max 0
      cSmLong   = LegacySM.foldlSM (+) (0 :: Int) LegacySM.|||| LegacySM.foldlSM max 0
  in (outPS === outPL)
       .&&. (getState pS === getState pL)
       .&&. (outSS === outSL)
       .&&. (LegacySM.st sS === LegacySM.st sL)
       .&&. (outPS === outSS)
       .&&. (evalPurePSM cPsmShort eXs === evalPurePSM cPsmLong eXs)
       .&&. (snd (LegacySM.exec cSmShort eXs) === snd (LegacySM.exec cSmLong eXs))

paraArrowQuickCheckProps :: [IO Result]
paraArrowQuickCheckProps =
  [ quickCheckResult prop_paraArrowMatchesFourCharOps
  ]
