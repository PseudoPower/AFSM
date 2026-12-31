{-# LANGUAGE OverloadedStrings #-}

-- | Tests for the Kernel JSON IR ("AFSM.Kernel.JSON", kernel/1 and kernel/2).
module KernelJSONSpec
  ( kernelJSONUnitTests
  , kernelJSONQuickCheckProps
  ) where

import Control.Monad (forM_, when)
import qualified Data.Aeson as Aeson
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Int (Int32, Int64)
import Data.List (isInfixOf, nub)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import System.Directory (doesFileExist, findExecutable)
import System.Environment (lookupEnv)
import System.Exit (ExitCode(..))
import System.Process (readProcessWithExitCode)

import Test.HUnit
import Test.QuickCheck

import AFSM
import V5Spec
  ( arrayEdgeCasesKernel
  , largeMemKernel
  , microStepSortKernel
  , orderPricerKernel
  , ringBufferAvgKernel
  , riskBreakerKernel
  , tortureKernel
  )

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
  , ksMems    = [ m { kmInit = ni (kmInit m), kmDefault = nv (kmDefault m) } | m <- ksMems spec ]
  , ksRoms    = [ r { kroValues = map nv (kroValues r), kroDefault = nv (kroDefault r) } | r <- ksRoms spec ]
  , ksWrites  = [ p { kpIdx = ne (kpIdx p), kpVal = ne (kpVal p), kpWhen = ne (kpWhen p) } | p <- ksWrites spec ]
  }
  where
    nv (VF64 d) = VI64 (fromIntegral (castDoubleToWord64 d))
    nv v        = v
    ni (KMemFill v)  = KMemFill (nv v)
    ni (KMemList vs) = KMemList (map nv vs)
    ne (ELit v)                   = ELit (nv v)
    ne (EUnOp op x)               = EUnOp op (ne x)
    ne (EBinOp op a b)            = EBinOp op (ne a) (ne b)
    ne (EIf c t f)                = EIf (ne c) (ne t) (ne f)
    ne (EClamp x l h)             = EClamp (ne x) (ne l) (ne h)
    ne (EMemRead m ix)            = EMemRead m (ne ix)
    ne (ERomRead r ix)            = ERomRead r (ne ix)
    ne (EFold rng acc ty ini bod) = EFold rng acc ty (ne ini) (ne bod)
    ne e                          = e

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

minimalDocV2 :: String -> BLC.ByteString
minimalDocV2 extra = BLC.pack $
  "{\"afsm\":\"kernel/2\",\"name\":\"K\"" ++ extra ++ "}"

--------------------------------------------------------------------------------
-- Unit tests
--------------------------------------------------------------------------------

kernelJSONUnitTests :: Test
kernelJSONUnitTests = TestLabel "AFSM.Kernel.JSON" $ TestList
  [ TestLabel "round trip: v1 fixtures keep kernel/1 encoding" $ TestCase $ do
      forM_ [("torture", tortureKernel), ("orderPricer", orderPricerKernel), ("riskBreaker", riskBreakerKernel)] $ \(lbl, k) -> do
        let doc = BLC.unpack (encodeKernelJSON k)
        assertBool (lbl ++ " emits kernel/1") ("\"afsm\":\"kernel/1\"" `isInfixOf` doc)
        assertBool (lbl ++ " omits mems") (not ("\"mems\"" `isInfixOf` doc))
        assertBool (lbl ++ " omits roms") (not ("\"roms\"" `isInfixOf` doc))
        assertBool (lbl ++ " omits writes") (not ("\"writes\"" `isInfixOf` doc))
        assertRoundTrip lbl k
      case composeKernels "TradingRiskGate" orderPricerKernel riskBreakerKernel [("notional", "notional")] of
        Left errs -> assertFailure (show errs)
        Right k   -> assertRoundTrip "composed" k

  , TestLabel "round trip: v2 fixtures emit kernel/2" $ TestCase $ do
      forM_ [ ("arrayEdgeCases", arrayEdgeCasesKernel)
            , ("ringBufferAvg", ringBufferAvgKernel)
            , ("microStepSort", microStepSortKernel)
            , ("largeMem", largeMemKernel)
            ] $ \(lbl, k) -> do
        let doc = BLC.unpack (encodeKernelJSON k)
        assertBool (lbl ++ " emits kernel/2") ("\"afsm\":\"kernel/2\"" `isInfixOf` doc)
        assertRoundTrip lbl k

  , TestLabel "decoded kernels validate and emit identically (v1 & v2)" $ TestCase $ do
      k1' <- either (assertFailure' "decode v1") pure (roundTripPretty tortureKernel)
      assertEqual "validateKernel v1 agrees" (fmap normSpec (validateKernel tortureKernel)) (fmap normSpec (validateKernel k1'))
      assertEqual "C99 output v1 identical" (emitC99 tortureKernel) (emitC99 k1')
      k2' <- either (assertFailure' "decode v2") pure (roundTripPretty arrayEdgeCasesKernel)
      assertEqual "validateKernel v2 agrees" (fmap normSpec (validateKernel arrayEdgeCasesKernel)) (fmap normSpec (validateKernel k2'))
      assertEqual "C99 output v2 identical" (emitC99 arrayEdgeCasesKernel) (emitC99 k2')
      assertEqual "Rust output v2 identical" (emitRust defaultRustOptions arrayEdgeCasesKernel) (emitRust defaultRustOptions k2')
      assertEqual "Wasm output v2 identical" (emitWasm arrayEdgeCasesKernel) (emitWasm k2')

  , TestLabel "FromJSON / ToJSON instances" $ TestCase $ do
      assertEqual "aeson v1 round trip"
        (Right (normSpec riskBreakerKernel))
        (normSpec <$> Aeson.eitherDecode (Aeson.encode riskBreakerKernel))
      assertEqual "aeson v2 round trip"
        (Right (normSpec ringBufferAvgKernel))
        (normSpec <$> Aeson.eitherDecode (Aeson.encode ringBufferAvgKernel))

  , TestLabel "enum literals encode by constructor name" $ TestCase $ do
      let doc = BLC.unpack (encodeKernelJSON riskBreakerKernel)
      assertBool "ctor name present" ("\"ctor\":\"Tripped\"" `isInfixOf` doc)
      let doc2 = BLC.unpack (encodeKernelJSON arrayEdgeCasesKernel)
      assertBool "enum array element ctor name present" ("\"White\"" `isInfixOf` doc2)

  , TestLabel "large 64-bit integers are strings; small ones numbers" $ TestCase $ do
      let k = (emptyKernel "Big")
                { ksRegs =
                    [ KRegDecl "r" KI64 (VI64 maxBound) (kReg "r")
                    , KRegDecl "s" KI64 (VI64 42) (kReg "s")
                    ]
                }
          doc = BLC.unpack (encodeKernelJSON k)
      assertBool "maxBound as string" ("\"9223372036854775807\"" `isInfixOf` doc)
      assertBool "42 as number" ("{\"i64\":42}" `isInfixOf` doc)
      assertRoundTrip "big" k

  , TestLabel "non-finite and negative-zero f64 use bit patterns" $ TestCase $ do
      let nanPayload = castWord64ToDouble 0x7ff8000000000abc
          k = (emptyKernel "F")
                { ksRegs =
                    [ KRegDecl "a" KF64 (VF64 nanPayload) (kReg "a")
                    , KRegDecl "b" KF64 (VF64 (-0.0)) (kReg "b")
                    , KRegDecl "c" KF64 (VF64 (1 / 0)) (kReg "c")
                    , KRegDecl "d" KF64 (VF64 0.1) (kReg "d")
                    ]
                }
          doc = BLC.unpack (encodeKernelJSON k)
      assertBool "NaN payload bits" ("7ff8000000000abc" `isInfixOf` doc)
      assertBool "-0.0 bits" ("8000000000000000" `isInfixOf` doc)
      assertRoundTrip "f64 specials" k

  , TestLabel "missing sections default to empty; $-keys ignored" $ TestCase $ do
      case decodeKernelJSON (minimalDoc ",\"$schema\":\"x\",\"$comment\":\"hi\"") of
        Left err -> assertFailure err
        Right k  -> assertEqual "empty v1 kernel" (emptyKernel "K") k
      -- v2 optional mem init/default, rom default, and write when
      let docOpt = minimalDocV2
            ( ",\"mems\":[{\"name\":\"m\",\"type\":\"i32\",\"size\":4}]"
            ++ ",\"roms\":[{\"name\":\"r\",\"type\":\"i64\",\"values\":[\"9223372036854775807\",{\"i64\":7}]}]"
            ++ ",\"writes\":[{\"mem\":\"m\",\"idx\":{\"lit\":{\"i32\":0}},\"val\":{\"lit\":{\"i32\":9}}}]"
            )
      case decodeKernelJSON docOpt of
        Left err -> assertFailure err
        Right k  -> do
          assertEqual "mem default init & default"
            [KMemDecl "m" KI32 4 (KMemFill (VI32 0)) (VI32 0)] (ksMems k)
          assertEqual "rom values (string + full literal) & zero default"
            [KRomDecl "r" KI64 [VI64 maxBound, VI64 7] (VI64 0)] (ksRoms k)
          assertEqual "write default when == true"
            [kWrite "m" (litI32 0) (litI32 9) (litBool True)] (ksWrites k)

  , TestLabel "kernel/1 rejects v2 sections and v2 expressions" $ TestCase $ do
      expectDecodeError "v1 mems" "kernel/2" (minimalDoc ",\"mems\":[]")
      expectDecodeError "v1 roms" "kernel/2" (minimalDoc ",\"roms\":[]")
      expectDecodeError "v1 writes" "kernel/2" (minimalDoc ",\"writes\":[]")
      expectDecodeError "v1 mem read" "kernel/2"
        (minimalDoc ",\"outputs\":[{\"name\":\"o\",\"type\":\"i32\",\"expr\":{\"mem\":\"m\",\"idx\":{\"lit\":{\"i32\":0}}}}]")
      expectDecodeError "v1 rom read" "kernel/2"
        (minimalDoc ",\"outputs\":[{\"name\":\"o\",\"type\":\"i32\",\"expr\":{\"rom\":\"r\",\"idx\":{\"lit\":{\"i32\":0}}}}]")
      expectDecodeError "v1 local" "kernel/2"
        (minimalDoc ",\"outputs\":[{\"name\":\"o\",\"type\":\"i32\",\"expr\":{\"local\":\"i\"}}]")
      expectDecodeError "v1 fold" "kernel/2"
        (minimalDoc ",\"outputs\":[{\"name\":\"o\",\"type\":\"i32\",\"expr\":{\"fold\":\"i\",\"from\":0,\"to\":2,\"acc\":\"s\",\"type\":\"i32\",\"init\":{\"lit\":{\"i32\":0}},\"body\":{\"local\":\"s\"}}}]")

  , TestLabel "strict decoding errors (v1 & v2)" $ TestCase $ do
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
      expectDecodeError "from/to without forall" "only allowed together with \"forall\""
        (minimalDocV2 ",\"writes\":[{\"from\":0,\"to\":2,\"mem\":\"m\",\"idx\":{\"lit\":{\"i32\":0}},\"val\":{\"lit\":{\"i32\":1}}}]")
      expectDecodeError "unknown key in mem" "unknown key"
        (minimalDocV2 ",\"mems\":[{\"name\":\"m\",\"type\":\"i32\",\"size\":2,\"typo\":1}]")
      expectDecodeError "unknown key in fold" "unknown key"
        (minimalDocV2 ",\"outputs\":[{\"name\":\"o\",\"type\":\"i32\",\"expr\":{\"fold\":\"i\",\"from\":0,\"to\":2,\"acc\":\"s\",\"type\":\"i32\",\"init\":{\"lit\":{\"i32\":0}},\"body\":{\"local\":\"s\"},\"extra\":1}}]")

  , TestLabel "undeclared enum type is caught by validateKernel" $ TestCase $
      case decodeKernelJSON (minimalDoc ",\"inputs\":[{\"name\":\"m\",\"type\":{\"enum\":\"Ghost\"}}]") of
        Left err -> assertFailure err
        Right k  -> case validateKernel k of
          Left errs -> assertBool "mentions Ghost" (any ("Ghost" `isInfixOf`) errs)
          Right _   -> assertFailure "expected validation failure"

  , TestLabel "JSON Schema validation (kernel/1 & kernel/2)" $ TestCase $ do
      reqAll <- (== Just "1") <$> lookupEnv "AFSM_REQUIRE_ALL_BACKENDS"
      mPy    <- findExecutable "python3"
      s1Ok   <- doesFileExist "schema/afsm-kernel-1.schema.json"
      s2Ok   <- doesFileExist "schema/afsm-kernel-2.schema.json"
      when (s1Ok && s2Ok) $ case mPy of
        Nothing -> when reqAll $ assertFailure "python3 not found while AFSM_REQUIRE_ALL_BACKENDS=1"
        Just py -> do
          (ecCheck, _, _) <- readProcessWithExitCode py ["-c", "import jsonschema"] ""
          case ecCheck of
            ExitFailure _ -> when reqAll $ assertFailure "python3 jsonschema not installed while AFSM_REQUIRE_ALL_BACKENDS=1"
            ExitSuccess -> do
              let validateWith schemaPath doc = do
                    let script = unlines
                          [ "import json, sys, jsonschema"
                          , "schema = json.load(open(sys.argv[1]))"
                          , "jsonschema.Draft202012Validator.check_schema(schema)"
                          , "doc = json.loads(sys.stdin.read())"
                          , "jsonschema.Draft202012Validator(schema).validate(doc)"
                          ]
                    (ec, out, err) <- readProcessWithExitCode py ["-c", script, schemaPath] (BLC.unpack doc)
                    case ec of
                      ExitSuccess   -> pure ()
                      ExitFailure c -> assertFailure ("Schema validation (" ++ schemaPath ++ ") failed (" ++ show c ++ "):\n" ++ out ++ err)
              forM_ [tortureKernel, orderPricerKernel, riskBreakerKernel] $ \k ->
                validateWith "schema/afsm-kernel-1.schema.json" (encodeKernelJSONPretty k)
              forM_ [arrayEdgeCasesKernel, ringBufferAvgKernel, microStepSortKernel, largeMemKernel] $ \k ->
                validateWith "schema/afsm-kernel-2.schema.json" (encodeKernelJSONPretty k)
              -- Also validate a hand-authored v2 doc using optional fields and full literal fallback
              validateWith "schema/afsm-kernel-2.schema.json" $
                BL.fromStrict $ BLC.toStrict $ minimalDocV2
                  ( ",\"mems\":[{\"name\":\"m\",\"type\":\"i32\",\"size\":4}]"
                  ++ ",\"roms\":[{\"name\":\"r\",\"type\":\"i64\",\"values\":[\"9223372036854775807\",{\"i64\":7}]}]"
                  ++ ",\"writes\":[{\"mem\":\"m\",\"idx\":{\"lit\":{\"i32\":0}},\"val\":{\"lit\":{\"i32\":9}}}]"
                  )
  ]
  where
    assertFailure' ctx err = assertFailure (ctx ++ ": " ++ err) >> error "unreachable"

--------------------------------------------------------------------------------
-- QuickCheck: random (structurally arbitrary) v1 & v2 kernels round trip bit-exactly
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

genValOfType :: KType -> Gen KVal
genValOfType KBool          = VBool <$> arbitrary
genValOfType KI32           = VI32 <$> (arbitrary :: Gen Int32)
genValOfType KI64           = VI64 <$> genInt64
genValOfType (KFixed64 sc)  = VFixed64 sc <$> genInt64
genValOfType KF64           = VF64 <$> genF64
genValOfType (KEnum nm cs)
  | null cs   = VEnum nm <$> choose (0, 3)
  | otherwise = VEnum nm <$> choose (0, fromIntegral (length cs - 1))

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

genRange :: Gen KRange
genRange = do
  v  <- genIdent
  lo <- oneof [choose (-10, 10), arbitrary :: Gen Int32]
  hi <- oneof [choose (lo, max lo (min 20 (lo + 10))), arbitrary :: Gen Int32]
  pure (KRange v lo hi)

genExpr :: Bool -> [(String, [String])] -> Int -> Gen KExpr
genExpr allowV2 enums 0 = oneof $
  [ ELit <$> genVal enums, EIn <$> genIdent, EReg <$> genIdent, EVar <$> genIdent ]
  ++ [ ELocal <$> genIdent | allowV2 ]
genExpr allowV2 enums n = frequency $
  [ (2, genExpr allowV2 enums 0)
  , (2, EUnOp <$> elements [OpNot, OpNegWrap, OpNegSat, OpAbsSat, OpI32ToI64, OpI64ToI32, OpI64ToF64, OpEnumTag] <*> sub)
  , (4, EBinOp <$> genBinOp <*> sub <*> sub)
  , (1, EIf <$> sub <*> sub <*> sub)
  , (1, EClamp <$> sub <*> sub <*> sub)
  ]
  ++ if not allowV2 then [] else
  [ (2, EMemRead <$> genIdent <*> sub)
  , (2, ERomRead <$> genIdent <*> sub)
  , (1, ELocal <$> genIdent)
  , (1, EFold <$> genRange <*> genIdent <*> genType enums <*> sub <*> sub)
  ]
  where
    sub = genExpr allowV2 enums (n `div` 2)
    genBinOp = oneof
      [ elements [ OpAddWrap, OpSubWrap, OpMulWrap, OpAddSat, OpSubSat, OpMulSat, OpSafeQuot, OpSafeRem
                 , OpBitAnd, OpBitOr, OpBitXor, OpShl, OpShrLogical, OpShrArith
                 , OpFAdd, OpFSub, OpFMul, OpFDiv, OpMin, OpMax
                 , OpEq, OpNe, OpLt, OpLe, OpGt, OpGe, OpAnd, OpOr ]
      , OpFixedMulSat <$> choose (1, 2147483647)
      ]

genElemVal :: [(String, [String])] -> KType -> Gen KVal
genElemVal enums ty = frequency
  [ (5, genValOfType ty)   -- matches declared element type (exercises compact encoding)
  , (1, genVal enums)      -- arbitrary mismatched value (exercises full literal fallback)
  ]

genMemDecl :: [(String, [String])] -> Gen KMemDecl
genMemDecl enums = do
  nm   <- genIdent
  ty   <- genType enums
  sz   <- choose (1, 6)
  ini  <- oneof
            [ KMemFill <$> genElemVal enums ty
            , KMemList <$> vectorOf sz (genElemVal enums ty)
            ]
  dflt <- genElemVal enums ty
  pure (KMemDecl nm ty sz ini dflt)

genRomDecl :: [(String, [String])] -> Gen KRomDecl
genRomDecl enums = do
  nm   <- genIdent
  ty   <- genType enums
  sz   <- choose (1, 6)
  vals <- vectorOf sz (genElemVal enums ty)
  dflt <- genElemVal enums ty
  pure (KRomDecl nm ty vals dflt)

genWritePort :: [(String, [String])] -> Int -> Gen KWritePort
genWritePort enums d = do
  m   <- genIdent
  rng <- frequency [(2, pure Nothing), (1, Just <$> genRange)]
  ix  <- genExpr True enums d
  val <- genExpr True enums d
  en  <- genExpr True enums d
  pure (KWritePort m rng ix val en)

instance Arbitrary AnyKernel where
  arbitrary = sized $ \sz -> do
    isV2   <- frequency [(1, pure False), (3, pure True)]
    nEnums <- choose (0, 3)
    enumNames <- nub <$> vectorOf nEnums genIdent
    enums <- mapM (\nm -> do k <- choose (1, 4); cs <- nub <$> vectorOf k genIdent; pure (nm, cs)) enumNames
    let d = min 6 sz
        decls g = resize 4 (listOf g)
    name    <- genIdent
    inputs  <- decls (KField <$> genIdent <*> genType enums)
    regs    <- decls (KRegDecl <$> genIdent <*> genType enums <*> genVal enums <*> genExpr isV2 enums d)
    wires   <- decls (KWireDecl <$> genIdent <*> genType enums <*> genExpr isV2 enums d)
    outputs <- decls (KOutDecl <$> genIdent <*> genType enums <*> genExpr isV2 enums d)
    mems    <- if isV2 then resize 3 (listOf (genMemDecl enums)) else pure []
    roms    <- if isV2 then resize 3 (listOf (genRomDecl enums)) else pure []
    writes  <- if isV2 then resize 3 (listOf (genWritePort enums d)) else pure []
    pure (AnyKernel (KernelSpec name enums inputs regs wires outputs mems roms writes))

prop_kernelJSONRoundTrip :: AnyKernel -> Property
prop_kernelJSONRoundTrip (AnyKernel k) =
  conjoin
    [ counterexample "pretty"  (fmap normSpec (roundTripPretty k)  === Right (normSpec k))
    , counterexample "compact" (fmap normSpec (roundTripCompact k) === Right (normSpec k))
    ]

kernelJSONQuickCheckProps :: [IO Result]
kernelJSONQuickCheckProps =
  [ quickCheckWithResult stdArgs { maxSuccess = 300 } prop_kernelJSONRoundTrip ]
