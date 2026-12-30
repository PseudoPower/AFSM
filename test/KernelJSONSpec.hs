{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the Kernel JSON IR ("AFSM.Kernel.JSON").
module KernelJSONSpec
  ( kernelJSONUnitTests
  , kernelJSONQuickCheckProps
  ) where

import Control.Monad (forM_)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Int (Int32, Int64)
import Data.List (isInfixOf, nub)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)

import Test.HUnit
import Test.QuickCheck

import AFSM
import V5Spec (orderPricerKernel, riskBreakerKernel, tortureKernel)

--------------------------------------------------------------------------------
-- Bit-exact structural comparison (NaN payloads compared by bits)
--------------------------------------------------------------------------------

-- | Replace every f64 literal by its IEEE-754 bit pattern so that '(==)'
-- becomes bit-exact (NaN /= NaN under the derived instance).
normSpec :: KernelSpec -> KernelSpec
normSpec spec = spec
  { ksRegs    = [ r { krInit = nv (krInit r), krNext = ne (krNext r) } | r <- ksRegs spec ]
  , ksWires   = [ w { kwExpr = ne (kwExpr w) } | w <- ksWires spec ]
  , ksOutputs = [ o { koExpr = ne (koExpr o) } | o <- ksOutputs spec ]
  }
  where
    nv (VF64 d) = VI64 (fromIntegral (castDoubleToWord64 d))
    nv v        = v
    ne (ELit v)         = ELit (nv v)
    ne (EUnOp op x)     = EUnOp op (ne x)
    ne (EBinOp op a b)  = EBinOp op (ne a) (ne b)
    ne (EIf c t f)      = EIf (ne c) (ne t) (ne f)
    ne (EClamp x l h)   = EClamp (ne x) (ne l) (ne h)
    ne e                = e

roundTripPretty, roundTripCompact :: KernelSpec -> Either String KernelSpec
roundTripPretty  = decodeKernelJSON . encodeKernelJSONPretty
roundTripCompact = decodeKernelJSON . encodeKernelJSON

assertRoundTrip :: String -> KernelSpec -> Assertion
assertRoundTrip lbl spec =
  forM_ [("pretty", roundTripPretty), ("compact", roundTripCompact)] $ \(mode, rt) ->
    case rt spec of
      Left err -> assertFailure (lbl ++ " (" ++ mode ++ "): decode failed: " ++ err)
      Right s' -> assertEqual (lbl ++ " (" ++ mode ++ ") round trip") (normSpec spec) (normSpec s')

expectDecodeError :: String -> String -> BLC.ByteString -> Assertion
expectDecodeError lbl needle doc =
  case decodeKernelJSON doc of
    Right _  -> assertFailure (lbl ++ ": expected decode error mentioning " ++ show needle)
    Left err -> assertBool (lbl ++ ": error " ++ show err ++ " should mention " ++ show needle)
                           (needle `isInfixOf` err)

minimalDoc :: String -> BLC.ByteString
minimalDoc extra = BLC.pack $
  "{\"afsm\":\"kernel/1\",\"name\":\"K\"" ++ extra ++ "}"

--------------------------------------------------------------------------------
-- Unit tests
--------------------------------------------------------------------------------

kernelJSONUnitTests :: Test
kernelJSONUnitTests = TestLabel "AFSM.Kernel.JSON" $ TestList
  [ TestLabel "round trip: fixtures" $ TestCase $ do
      assertRoundTrip "torture" tortureKernel
      assertRoundTrip "orderPricer" orderPricerKernel
      assertRoundTrip "riskBreaker" riskBreakerKernel
      case composeKernels "TradingRiskGate" orderPricerKernel riskBreakerKernel [("notional", "notional")] of
        Left errs -> assertFailure (show errs)
        Right k   -> assertRoundTrip "composed" k

  , TestLabel "decoded kernels validate and emit identically" $ TestCase $ do
      k' <- either (assertFailure' "decode") pure (roundTripPretty tortureKernel)
      assertEqual "validateKernel agrees" (fmap normSpec (validateKernel tortureKernel)) (fmap normSpec (validateKernel k'))
      assertEqual "C99 output identical" (emitC99 tortureKernel) (emitC99 k')

  , TestLabel "FromJSON / ToJSON instances" $ TestCase $
      assertEqual "aeson instances round trip"
        (Right (normSpec riskBreakerKernel))
        (normSpec <$> Aeson.eitherDecode (Aeson.encode riskBreakerKernel))

  , TestLabel "enum literals encode by constructor name" $ TestCase $ do
      let doc = BLC.unpack (encodeKernelJSON riskBreakerKernel)
      assertBool "ctor name present" ("\"ctor\":\"Tripped\"" `isInfixOf` doc)

  , TestLabel "large 64-bit integers are strings; small ones numbers" $ TestCase $ do
      let k = KernelSpec "Big" [] [] [ KRegDecl "r" KI64 (VI64 maxBound) (kReg "r")
                                     , KRegDecl "s" KI64 (VI64 42) (kReg "s") ] [] []
          doc = BLC.unpack (encodeKernelJSON k)
      assertBool "maxBound as string" ("\"9223372036854775807\"" `isInfixOf` doc)
      assertBool "42 as number" ("{\"i64\":42}" `isInfixOf` doc)
      assertRoundTrip "big" k

  , TestLabel "non-finite and negative-zero f64 use bit patterns" $ TestCase $ do
      let nanPayload = castWord64ToDouble 0x7ff8000000000abc
          k = KernelSpec "F" [] []
                [ KRegDecl "a" KF64 (VF64 nanPayload) (kReg "a")
                , KRegDecl "b" KF64 (VF64 (-0.0)) (kReg "b")
                , KRegDecl "c" KF64 (VF64 (1 / 0)) (kReg "c")
                , KRegDecl "d" KF64 (VF64 0.1) (kReg "d")
                ] [] []
          doc = BLC.unpack (encodeKernelJSON k)
      assertBool "NaN payload bits" ("7ff8000000000abc" `isInfixOf` doc)
      assertBool "-0.0 bits" ("8000000000000000" `isInfixOf` doc)
      assertRoundTrip "f64 specials" k

  , TestLabel "missing sections default to empty; $-keys ignored" $ TestCase $
      case decodeKernelJSON (minimalDoc ",\"$schema\":\"x\",\"$comment\":\"hi\"") of
        Left err -> assertFailure err
        Right k  -> assertEqual "empty kernel" (KernelSpec "K" [] [] [] [] []) k

  , TestLabel "strict decoding errors" $ TestCase $ do
      expectDecodeError "unknown top-level key" "ouputs" (minimalDoc ",\"ouputs\":[]")
      expectDecodeError "wrong version" "unsupported" "{\"afsm\":\"kernel/9\",\"name\":\"K\"}"
      expectDecodeError "missing version" "afsm" "{\"name\":\"K\"}"
      expectDecodeError "unknown op" "frobnicate"
        (minimalDoc ",\"outputs\":[{\"name\":\"o\",\"type\":\"i32\",\"expr\":{\"op\":\"frobnicate\",\"a\":{\"in\":\"x\"},\"b\":{\"in\":\"x\"}}}]")
      expectDecodeError "bad enum ctor" "Nope"
        (minimalDoc ",\"enums\":[{\"name\":\"E\",\"ctors\":[\"A\"]}],\"regs\":[{\"name\":\"r\",\"type\":{\"enum\":\"E\"},\"init\":{\"enum\":\"E\",\"ctor\":\"Nope\"},\"next\":{\"reg\":\"r\"}}]")
      expectDecodeError "i32 out of range" "out of range"
        (minimalDoc ",\"regs\":[{\"name\":\"r\",\"type\":\"i32\",\"init\":{\"i32\":4294967296},\"next\":{\"reg\":\"r\"}}]")
      expectDecodeError "error path names the declaration" "register #0"
        (minimalDoc ",\"regs\":[{\"name\":\"r\",\"type\":\"i33\",\"init\":{\"i32\":0},\"next\":{\"reg\":\"r\"}}]")
      expectDecodeError "extra key inside expression" "unknown key"
        (minimalDoc ",\"outputs\":[{\"name\":\"o\",\"type\":\"i32\",\"expr\":{\"in\":\"x\",\"typo\":1}}]")

  , TestLabel "undeclared enum type is caught by validateKernel" $ TestCase $
      case decodeKernelJSON (minimalDoc ",\"inputs\":[{\"name\":\"m\",\"type\":{\"enum\":\"Ghost\"}}]") of
        Left err -> assertFailure err
        Right k  -> case validateKernel k of
          Left errs -> assertBool "mentions Ghost" (any ("Ghost" `isInfixOf`) errs)
          Right _   -> assertFailure "expected validation failure"
  ]
  where
    assertFailure' ctx err = assertFailure (ctx ++ ": " ++ err) >> error "unreachable"

--------------------------------------------------------------------------------
-- QuickCheck: random (structurally arbitrary) kernels round trip bit-exactly
--------------------------------------------------------------------------------

newtype AnyKernel = AnyKernel KernelSpec deriving Show

genIdent :: Gen String
genIdent = do
  c  <- elements ['a' .. 'z']
  cs <- resize 6 (listOf (elements (['a' .. 'z'] ++ ['0' .. '9'] ++ "_")))
  pure (c : cs)

genInt64 :: Gen Int64
genInt64 = oneof
  [ arbitrary
  , elements [minBound, maxBound, 0, -1, 9007199254740991, 9007199254740992, -9007199254740992]
  , choose (-1000, 1000)
  ]

genF64 :: Gen Double
genF64 = oneof
  [ arbitrary
  , elements [0 / 0, 1 / 0, -1 / 0, -0.0, 0.0, 5e-324, 1.7976931348623157e308, 0.1]
  , castWord64ToDouble <$> arbitrary  -- arbitrary NaN payloads and subnormals
  ]

genType :: [(String, [String])] -> Gen KType
genType enums = oneof $
  [ pure KBool, pure KI32, pure KI64, pure KF64, KFixed64 <$> choose (1, 2147483647) ]
  ++ [ elements [ KEnum n cs | (n, cs) <- enums ] | not (null enums) ]

genVal :: [(String, [String])] -> Gen KVal
genVal enums = oneof $
  [ VBool <$> arbitrary
  , VI32 <$> (arbitrary :: Gen Int32)
  , VI64 <$> genInt64
  , VFixed64 <$> choose (1, 2147483647) <*> genInt64
  , VF64 <$> genF64
  ]
  ++ [ do (n, cs) <- elements enums
          t <- choose (0, fromIntegral (length cs - 1))
          pure (VEnum n t)
     | not (null enums) ]

genExpr :: [(String, [String])] -> Int -> Gen KExpr
genExpr enums 0 = oneof
  [ ELit <$> genVal enums, EIn <$> genIdent, EReg <$> genIdent, EVar <$> genIdent ]
genExpr enums n = frequency
  [ (2, genExpr enums 0)
  , (2, EUnOp <$> elements [OpNot, OpNegWrap, OpNegSat, OpAbsSat, OpI32ToI64, OpI64ToI32, OpI64ToF64, OpEnumTag] <*> sub)
  , (4, EBinOp <$> genBinOp <*> sub <*> sub)
  , (1, EIf <$> sub <*> sub <*> sub)
  , (1, EClamp <$> sub <*> sub <*> sub)
  ]
  where
    sub = genExpr enums (n `div` 2)
    genBinOp = oneof
      [ elements [ OpAddWrap, OpSubWrap, OpMulWrap, OpAddSat, OpSubSat, OpMulSat, OpSafeQuot, OpSafeRem
                 , OpBitAnd, OpBitOr, OpBitXor, OpShl, OpShrLogical, OpShrArith
                 , OpFAdd, OpFSub, OpFMul, OpFDiv, OpMin, OpMax
                 , OpEq, OpNe, OpLt, OpLe, OpGt, OpGe, OpAnd, OpOr ]
      , OpFixedMulSat <$> choose (1, 2147483647)
      ]

instance Arbitrary AnyKernel where
  arbitrary = sized $ \sz -> do
    nEnums <- choose (0, 3)
    enumNames <- nub <$> vectorOf nEnums genIdent
    enums <- mapM (\nm -> do k <- choose (1, 4); cs <- nub <$> vectorOf k genIdent; pure (nm, cs)) enumNames
    let d = min 6 sz
        decls g = resize 4 (listOf g)
    name    <- genIdent
    inputs  <- decls (KField <$> genIdent <*> genType enums)
    regs    <- decls (KRegDecl <$> genIdent <*> genType enums <*> genVal enums <*> genExpr enums d)
    wires   <- decls (KWireDecl <$> genIdent <*> genType enums <*> genExpr enums d)
    outputs <- decls (KOutDecl <$> genIdent <*> genType enums <*> genExpr enums d)
    pure (AnyKernel (KernelSpec name enums inputs regs wires outputs))

prop_kernelJSONRoundTrip :: AnyKernel -> Property
prop_kernelJSONRoundTrip (AnyKernel k) =
  conjoin
    [ counterexample "pretty"  (fmap normSpec (roundTripPretty k)  === Right (normSpec k))
    , counterexample "compact" (fmap normSpec (roundTripCompact k) === Right (normSpec k))
    ]

kernelJSONQuickCheckProps :: [IO Result]
kernelJSONQuickCheckProps =
  [ quickCheckWithResult stdArgs { maxSuccess = 300 } prop_kernelJSONRoundTrip ]
