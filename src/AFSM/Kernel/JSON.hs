{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Kernel.JSON
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Versioned, language-neutral JSON interchange format (\"Kernel JSON IR\") for
-- 'KernelSpec', so that kernels can be authored, generated, and consumed by
-- non-Haskell tools (TypeScript / Python builders, LLMs, the @afsm@ CLI).
--
-- The machine-readable JSON Schema lives in @schema/afsm-kernel-1.schema.json@.
--
-- === Format overview (@\"afsm\": \"kernel/1\"@)
--
-- @
-- { \"afsm\": \"kernel/1\",
--   \"name\": \"RiskBreaker\",
--   \"enums\":   [ { \"name\": \"BreakerState\", \"ctors\": [\"Armed\", \"Tripped\"] } ],
--   \"inputs\":  [ { \"name\": \"limit\", \"type\": { \"fixed64\": 10000 } } ],
--   \"regs\":    [ { \"name\": \"state_flag\", \"type\": { \"enum\": \"BreakerState\" },
--                  \"init\": { \"enum\": \"BreakerState\", \"ctor\": \"Armed\" },
--                  \"next\": { \"reg\": \"state_flag\" } } ],
--   \"wires\":   [ { \"name\": \"w\", \"type\": \"bool\", \"expr\": { \"op\": \"gt\", \"a\": ..., \"b\": ... } } ],
--   \"outputs\": [ { \"name\": \"o\", \"type\": \"bool\", \"expr\": { \"wire\": \"w\" } } ] }
-- @
--
-- * __Types__: @\"bool\"@, @\"i32\"@, @\"i64\"@, @\"f64\"@, @{\"fixed64\": scale}@,
--   @{\"enum\": \"Name\"}@ (constructors are resolved from @\"enums\"@).
-- * __Literals__: @{\"bool\": b}@, @{\"i32\": n}@, @{\"i64\": n}@,
--   @{\"fixed64\": raw, \"scale\": s}@, @{\"f64\": x}@ or @{\"f64\": {\"bits\": \"hex16\"}}@
--   (non-finite values and @-0.0@), @{\"enum\": \"Name\", \"ctor\": \"C\"}@ (or @\"tag\"@).
--   64-bit integers outside the IEEE-754 safe range @±(2^53 - 1)@ are emitted
--   as decimal strings so JavaScript consumers never lose precision; both
--   numbers and strings are accepted on input.
-- * __Expressions__: @{\"lit\": literal}@, @{\"in\": n}@, @{\"reg\": n}@,
--   @{\"wire\": n}@, @{\"op\": unop, \"x\": e}@, @{\"op\": binop, \"a\": e, \"b\": e}@
--   (@\"fixedMulSat\"@ additionally carries @\"scale\"@),
--   @{\"if\": c, \"then\": t, \"else\": f}@, @{\"clamp\": x, \"lo\": l, \"hi\": h}@.
-- * Decoding is __strict__: unknown keys are rejected (catching typos such as
--   @\"ouputs\"@), except keys beginning with @$@ (e.g. @\"$schema\"@,
--   @\"$comment\"@), which are ignored everywhere.
-- * Decoding is purely structural; call 'validateKernel' afterwards for
--   identifier, typing, and acyclicity checks.
-----------------------------------------------------------------------------

module AFSM.Kernel.JSON
  ( -- * Format version
    kernelIRVersion
    -- * Whole-kernel encoding / decoding
  , kernelSpecToValue
  , kernelSpecFromValue
  , encodeKernelJSON
  , encodeKernelJSONPretty
  , decodeKernelJSON
    -- * Fragment encoding / decoding (enum environment aware)
  , EnumEnv
  , kTypeToValue
  , kTypeFromValue
  , kValToValue
  , kValFromValue
  , kExprToValue
  , kExprFromValue
    -- * Operator names
  , unOpName
  , binOpName
  , unOpFromName
  , binOpFromName
  ) where

import Control.Monad (forM, when)
import Data.Aeson (FromJSON(..), ToJSON(..), Value(..))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Encode.Pretty as AP
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString.Lazy as BL
import Data.Int (Int64)
import Data.List (elemIndex)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Scientific (Scientific, floatingOrInteger, toBoundedInteger)
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Numeric (readHex, showHex)
import Text.Read (readMaybe)

import AFSM.Kernel

-- | Current Kernel JSON IR format tag (value of the top-level @\"afsm\"@ key).
kernelIRVersion :: T.Text
kernelIRVersion = "kernel/1"

-- | Enum environment: enum name to constructor names (as in 'ksEnums').
type EnumEnv = Map String [String]

--------------------------------------------------------------------------------
-- Orphan instances (KernelSpec only; fragments need an enum environment)
--------------------------------------------------------------------------------

instance ToJSON KernelSpec where
  toJSON = kernelSpecToValue

instance FromJSON KernelSpec where
  parseJSON v = either fail pure (kernelSpecFromValue v)

--------------------------------------------------------------------------------
-- Small helpers
--------------------------------------------------------------------------------

obj :: [(T.Text, Value)] -> Value
obj kvs = Object (KM.fromList [ (Key.fromText k, v) | (k, v) <- kvs ])

str :: String -> Value
str = String . T.pack

-- | Largest integer magnitude exactly representable in an IEEE-754 double.
jsSafeMax :: Integer
jsSafeMax = 9007199254740991

int64ToValue :: Int64 -> Value
int64ToValue n
  | abs (toInteger n) <= jsSafeMax = toJSON n
  | otherwise                      = String (T.pack (show n))

type Decode a = Either String a

withCtx :: String -> Decode a -> Decode a
withCtx ctx (Left e)  = Left (ctx ++ ": " ++ e)
withCtx _   (Right x) = Right x

asObject :: String -> Value -> Decode Aeson.Object
asObject _ (Object o) = Right o
asObject what v       = Left ("expected object for " ++ what ++ ", got " ++ describe v)

asArray :: String -> Value -> Decode [Value]
asArray _ (Array a) = Right (V.toList a)
asArray what v      = Left ("expected array for " ++ what ++ ", got " ++ describe v)

asString :: String -> Value -> Decode String
asString _ (String t) = Right (T.unpack t)
asString what v       = Left ("expected string for " ++ what ++ ", got " ++ describe v)

asBool :: String -> Value -> Decode Bool
asBool _ (Bool b) = Right b
asBool what v     = Left ("expected boolean for " ++ what ++ ", got " ++ describe v)

describe :: Value -> String
describe (Object _) = "object"
describe (Array _)  = "array"
describe (String s) = "string " ++ show s
describe (Number n) = "number " ++ show n
describe (Bool b)   = "boolean " ++ (if b then "true" else "false")
describe Null       = "null"

-- | Keys of an object, ignoring @$@-prefixed annotation keys.
realKeys :: Aeson.Object -> [String]
realKeys o = [ k | k <- map Key.toString (KM.keys o), take 1 k /= "$" ]

-- | Reject any non-annotation key outside the allowed set.
onlyKeys :: String -> [String] -> Aeson.Object -> Decode ()
onlyKeys what allowed o =
  case [ k | k <- realKeys o, k `notElem` allowed ] of
    []   -> Right ()
    bad  -> Left ("unknown key(s) in " ++ what ++ ": " ++ show bad ++ " (allowed: " ++ show allowed ++ ")")

field :: String -> String -> Aeson.Object -> Decode Value
field what k o = case KM.lookup (Key.fromString k) o of
  Just v  -> Right v
  Nothing -> Left ("missing key " ++ show k ++ " in " ++ what)

optField :: String -> Aeson.Object -> Maybe Value
optField k o = KM.lookup (Key.fromString k) o

hasKey :: String -> Aeson.Object -> Bool
hasKey k o = KM.member (Key.fromString k) o

integerFrom :: String -> Value -> Decode Integer
integerFrom what (Number s) = case floatingOrInteger s :: Either Double Integer of
  Right i -> Right i
  Left _  -> Left ("expected integer for " ++ what ++ ", got " ++ show s)
integerFrom what (String t) = case readMaybe (T.unpack (T.strip t)) of
  Just i  -> Right i
  Nothing -> Left ("expected decimal integer string for " ++ what ++ ", got " ++ show t)
integerFrom what v = Left ("expected integer for " ++ what ++ ", got " ++ describe v)

boundedFrom :: forall a. (Integral a, Bounded a) => String -> Value -> Decode a
boundedFrom what v = do
  i <- integerFrom what v
  let lo = toInteger (minBound :: a)
      hi = toInteger (maxBound :: a)
  if i < lo || i > hi
    then Left (what ++ " out of range [" ++ show lo ++ ".." ++ show hi ++ "]: " ++ show i)
    else Right (fromInteger i)

--------------------------------------------------------------------------------
-- Types
--------------------------------------------------------------------------------

-- | Encode a 'KType'.
kTypeToValue :: KType -> Value
kTypeToValue KBool          = "bool"
kTypeToValue KI32           = "i32"
kTypeToValue KI64           = "i64"
kTypeToValue KF64           = "f64"
kTypeToValue (KFixed64 sc)  = obj [("fixed64", int64ToValue sc)]
kTypeToValue (KEnum nm _)   = obj [("enum", str nm)]

-- | Decode a 'KType', resolving enum constructors from the environment.
-- Undeclared enums decode with an empty constructor list (rejected later by
-- 'validateKernel' with a precise error).
kTypeFromValue :: EnumEnv -> Value -> Decode KType
kTypeFromValue _ (String t) = case t of
  "bool" -> Right KBool
  "i32"  -> Right KI32
  "i64"  -> Right KI64
  "f64"  -> Right KF64
  other  -> Left ("unknown scalar type " ++ show other ++ " (expected bool | i32 | i64 | f64 | {fixed64} | {enum})")
kTypeFromValue env v@(Object o)
  | hasKey "fixed64" o = do
      onlyKeys "fixed64 type" ["fixed64"] o
      KFixed64 <$> (field "type" "fixed64" o >>= boundedFrom "fixed64 scale")
  | hasKey "enum" o = do
      onlyKeys "enum type" ["enum"] o
      nm <- field "type" "enum" o >>= asString "enum type name"
      Right (KEnum nm (Map.findWithDefault [] nm env))
  | otherwise = Left ("unknown type object " ++ show (realKeys o) ++ " in " ++ describe v)
kTypeFromValue _ v = Left ("expected type, got " ++ describe v)

--------------------------------------------------------------------------------
-- Literal values
--------------------------------------------------------------------------------

hex16 :: Word64 -> String
hex16 w = let h = showHex w "" in replicate (max 0 (16 - length h)) '0' ++ h

-- | Encode a 'KVal' literal (enum constructors rendered by name when known).
kValToValue :: EnumEnv -> KVal -> Value
kValToValue _ (VBool b)          = obj [("bool", Bool b)]
kValToValue _ (VI32 n)           = obj [("i32", toJSON n)]
kValToValue _ (VI64 n)           = obj [("i64", int64ToValue n)]
kValToValue _ (VFixed64 sc raw)  = obj [("fixed64", int64ToValue raw), ("scale", int64ToValue sc)]
kValToValue _ (VF64 d)
  | isNaN d || isInfinite d || isNegativeZero d
      = obj [("f64", obj [("bits", str (hex16 (castDoubleToWord64 d)))])]
  | otherwise = obj [("f64", toJSON d)]
kValToValue env (VEnum nm tag) =
  case Map.lookup nm env of
    Just ctors | tag >= 0, fromIntegral tag < length ctors
      -> obj [("enum", str nm), ("ctor", str (ctors !! fromIntegral tag))]
    _ -> obj [("enum", str nm), ("tag", toJSON tag)]

-- | Decode a 'KVal' literal.
kValFromValue :: EnumEnv -> Value -> Decode KVal
kValFromValue env v = do
  o <- asObject "literal" v
  case realKeys o of
    ks | "bool" `elem` ks -> do
           onlyKeys "bool literal" ["bool"] o
           VBool <$> (field "literal" "bool" o >>= asBool "bool literal")
       | "i32" `elem` ks -> do
           onlyKeys "i32 literal" ["i32"] o
           VI32 <$> (field "literal" "i32" o >>= boundedFrom "i32 literal")
       | "i64" `elem` ks -> do
           onlyKeys "i64 literal" ["i64"] o
           VI64 <$> (field "literal" "i64" o >>= boundedFrom "i64 literal")
       | "fixed64" `elem` ks -> do
           onlyKeys "fixed64 literal" ["fixed64", "scale"] o
           raw <- field "fixed64 literal" "fixed64" o >>= boundedFrom "fixed64 raw value"
           sc  <- field "fixed64 literal" "scale" o >>= boundedFrom "fixed64 scale"
           Right (VFixed64 sc raw)
       | "f64" `elem` ks -> do
           onlyKeys "f64 literal" ["f64"] o
           field "f64 literal" "f64" o >>= f64From
       | "enum" `elem` ks -> do
           onlyKeys "enum literal" ["enum", "ctor", "tag"] o
           nm <- field "enum literal" "enum" o >>= asString "enum name"
           case (optField "ctor" o, optField "tag" o) of
             (Just c, Nothing) -> do
               ctor <- asString "enum ctor" c
               case Map.lookup nm env of
                 Nothing    -> Left ("enum literal refers to undeclared enum " ++ show nm)
                 Just ctors -> case elemIndex ctor ctors of
                   Just i  -> Right (VEnum nm (fromIntegral i))
                   Nothing -> Left ("enum " ++ show nm ++ " has no constructor " ++ show ctor ++ " (constructors: " ++ show ctors ++ ")")
             (Nothing, Just t) -> VEnum nm <$> boundedFrom "enum tag" t
             _ -> Left ("enum literal for " ++ show nm ++ " needs exactly one of \"ctor\" or \"tag\"")
       | otherwise -> Left ("unknown literal object with keys " ++ show ks)
  where
    f64From (Number s) = Right (VF64 (sciToDouble s))
    f64From (Object o) = do
      onlyKeys "f64 bits literal" ["bits"] o
      hx <- field "f64 literal" "bits" o >>= asString "f64 bits"
      case readHex hx of
        [(w, "")] | length hx <= 16 -> Right (VF64 (castWord64ToDouble w))
        _ -> Left ("invalid f64 bits hex string " ++ show hx)
    f64From other = Left ("expected number or {\"bits\": hex} for f64 literal, got " ++ describe other)

sciToDouble :: Scientific -> Double
sciToDouble s = case floatingOrInteger s :: Either Double Integer of
  Left d  -> d
  Right i -> case toBoundedInteger s :: Maybe Int64 of
    Just n  -> fromIntegral n
    Nothing -> fromIntegral i

--------------------------------------------------------------------------------
-- Operators
--------------------------------------------------------------------------------

unOpTable :: [(KUnOp, String)]
unOpTable =
  [ (OpNot, "not"), (OpNegWrap, "negWrap"), (OpNegSat, "negSat"), (OpAbsSat, "absSat")
  , (OpI32ToI64, "i32ToI64"), (OpI64ToI32, "i64ToI32"), (OpI64ToF64, "i64ToF64")
  , (OpEnumTag, "enumTag")
  ]

binOpTable :: [(KBinOp, String)]
binOpTable =
  [ (OpAddWrap, "addWrap"), (OpSubWrap, "subWrap"), (OpMulWrap, "mulWrap")
  , (OpAddSat, "addSat"), (OpSubSat, "subSat"), (OpMulSat, "mulSat")
  , (OpSafeQuot, "safeQuot"), (OpSafeRem, "safeRem")
  , (OpBitAnd, "bitAnd"), (OpBitOr, "bitOr"), (OpBitXor, "bitXor")
  , (OpShl, "shl"), (OpShrLogical, "shrLogical"), (OpShrArith, "shrArith")
  , (OpFAdd, "fAdd"), (OpFSub, "fSub"), (OpFMul, "fMul"), (OpFDiv, "fDiv")
  , (OpMin, "min"), (OpMax, "max")
  , (OpEq, "eq"), (OpNe, "ne"), (OpLt, "lt"), (OpLe, "le"), (OpGt, "gt"), (OpGe, "ge")
  , (OpAnd, "and"), (OpOr, "or")
  ]

-- | Canonical JSON name of a unary operator.
unOpName :: KUnOp -> String
unOpName op = maybe (show op) id (lookup op unOpTable)

-- | Canonical JSON name of a binary operator (@\"fixedMulSat\"@ for
-- 'OpFixedMulSat'; its scale is carried separately).
binOpName :: KBinOp -> String
binOpName (OpFixedMulSat _) = "fixedMulSat"
binOpName op                = maybe (show op) id (lookup op binOpTable)

-- | Inverse of 'unOpName'.
unOpFromName :: String -> Maybe KUnOp
unOpFromName nm = lookup nm [ (n, o) | (o, n) <- unOpTable ]

-- | Inverse of 'binOpName' (excluding @\"fixedMulSat\"@, which needs a scale).
binOpFromName :: String -> Maybe KBinOp
binOpFromName nm = lookup nm [ (n, o) | (o, n) <- binOpTable ]

--------------------------------------------------------------------------------
-- Expressions
--------------------------------------------------------------------------------

-- | Encode a 'KExpr'.
kExprToValue :: EnumEnv -> KExpr -> Value
kExprToValue env = go
  where
    go (ELit v)          = obj [("lit", kValToValue env v)]
    go (EIn nm)          = obj [("in", str nm)]
    go (EReg nm)         = obj [("reg", str nm)]
    go (EVar nm)         = obj [("wire", str nm)]
    go (EUnOp op x)      = obj [("op", str (unOpName op)), ("x", go x)]
    go (EBinOp (OpFixedMulSat sc) a b) =
      obj [("op", "fixedMulSat"), ("scale", int64ToValue sc), ("a", go a), ("b", go b)]
    go (EBinOp op a b)   = obj [("op", str (binOpName op)), ("a", go a), ("b", go b)]
    go (EIf c t f)       = obj [("if", go c), ("then", go t), ("else", go f)]
    go (EClamp x lo hi)  = obj [("clamp", go x), ("lo", go lo), ("hi", go hi)]

-- | Decode a 'KExpr'.
kExprFromValue :: EnumEnv -> Value -> Decode KExpr
kExprFromValue env = go
  where
    go v = do
      o <- asObject "expression" v
      let ks = realKeys o
          one k ctor = do
            onlyKeys (k ++ " reference") [k] o
            ctor <$> (field "expression" k o >>= asString (k ++ " name"))
      case () of
        _ | "lit" `elem` ks -> do
              onlyKeys "literal expression" ["lit"] o
              ELit <$> (field "expression" "lit" o >>= kValFromValue env)
          | "in" `elem` ks   -> one "in" EIn
          | "reg" `elem` ks  -> one "reg" EReg
          | "wire" `elem` ks -> one "wire" EVar
          | "if" `elem` ks -> do
              onlyKeys "if expression" ["if", "then", "else"] o
              EIf <$> sub "if" o <*> sub "then" o <*> sub "else" o
          | "clamp" `elem` ks -> do
              onlyKeys "clamp expression" ["clamp", "lo", "hi"] o
              EClamp <$> sub "clamp" o <*> sub "lo" o <*> sub "hi" o
          | "op" `elem` ks -> do
              opName <- field "expression" "op" o >>= asString "op"
              case (unOpFromName opName, binOpFromName opName, opName) of
                (Just u, _, _) -> do
                  onlyKeys ("unary op " ++ show opName) ["op", "x"] o
                  EUnOp u <$> sub "x" o
                (_, Just b, _) -> do
                  onlyKeys ("binary op " ++ show opName) ["op", "a", "b"] o
                  EBinOp b <$> sub "a" o <*> sub "b" o
                (_, _, "fixedMulSat") -> do
                  onlyKeys "binary op \"fixedMulSat\"" ["op", "scale", "a", "b"] o
                  sc <- field "fixedMulSat" "scale" o >>= boundedFrom "fixedMulSat scale"
                  EBinOp (OpFixedMulSat sc) <$> sub "a" o <*> sub "b" o
                _ -> Left ("unknown operator " ++ show opName)
          | otherwise -> Left ("unrecognised expression object with keys " ++ show ks)

    sub k o = withCtx k (field "expression" k o >>= go)

--------------------------------------------------------------------------------
-- Whole kernel
--------------------------------------------------------------------------------

-- | Encode a 'KernelSpec' as a Kernel JSON IR document.
kernelSpecToValue :: KernelSpec -> Value
kernelSpecToValue spec = obj
  [ ("afsm",    String kernelIRVersion)
  , ("name",    str (ksName spec))
  , ("enums",   toJSON [ obj [("name", str nm), ("ctors", toJSON ctors)] | (nm, ctors) <- ksEnums spec ])
  , ("inputs",  toJSON [ obj [("name", str (kfName f)), ("type", kTypeToValue (kfType f))] | f <- ksInputs spec ])
  , ("regs",    toJSON [ obj [ ("name", str (krName r)), ("type", kTypeToValue (krType r))
                             , ("init", kValToValue env (krInit r)), ("next", kExprToValue env (krNext r)) ]
                       | r <- ksRegs spec ])
  , ("wires",   toJSON [ obj [ ("name", str (kwName w)), ("type", kTypeToValue (kwType w))
                             , ("expr", kExprToValue env (kwExpr w)) ]
                       | w <- ksWires spec ])
  , ("outputs", toJSON [ obj [ ("name", str (koName o)), ("type", kTypeToValue (koType o))
                             , ("expr", kExprToValue env (koExpr o)) ]
                       | o <- ksOutputs spec ])
  ]
  where
    env = Map.fromList (ksEnums spec)

-- | Decode a Kernel JSON IR document (structural only; see 'validateKernel').
kernelSpecFromValue :: Value -> Decode KernelSpec
kernelSpecFromValue v = do
  o <- asObject "kernel document" v
  onlyKeys "kernel document" ["afsm", "name", "enums", "inputs", "regs", "wires", "outputs"] o
  ver <- field "kernel document" "afsm" o >>= asString "\"afsm\" version tag"
  when (T.pack ver /= kernelIRVersion) $
    Left ("unsupported Kernel JSON IR version " ++ show ver ++ " (this build reads " ++ show kernelIRVersion ++ ")")
  name <- field "kernel document" "name" o >>= asString "kernel name"
  enums <- withCtx "enums" $ listOf "enums" o $ \i e -> withCtx ("#" ++ show i) $ do
    eo <- asObject "enum declaration" e
    onlyKeys "enum declaration" ["name", "ctors"] eo
    nm <- field "enum declaration" "name" eo >>= asString "enum name"
    cs <- field "enum declaration" "ctors" eo >>= asArray "enum ctors" >>= mapM (asString "enum constructor")
    Right (nm, cs)
  let env = Map.fromList enums
      decl what i x keys k = withCtx (what ++ " #" ++ show i) $ do
        d <- asObject what x
        onlyKeys what keys d
        nm <- field what "name" d >>= asString (what ++ " name")
        withCtx (show nm) $ do
          ty <- field what "type" d >>= kTypeFromValue env
          k d nm ty
  inputs <- listOf "inputs" o $ \i x -> decl "input" i x ["name", "type"] $ \_ nm ty ->
    Right (KField nm ty)
  regs <- listOf "regs" o $ \i x -> decl "register" i x ["name", "type", "init", "next"] $ \d nm ty -> do
    ini <- withCtx "init" (field "register" "init" d >>= kValFromValue env)
    nxt <- withCtx "next" (field "register" "next" d >>= kExprFromValue env)
    Right (KRegDecl nm ty ini nxt)
  wires <- listOf "wires" o $ \i x -> decl "wire" i x ["name", "type", "expr"] $ \d nm ty -> do
    e <- withCtx "expr" (field "wire" "expr" d >>= kExprFromValue env)
    Right (KWireDecl nm ty e)
  outputs <- listOf "outputs" o $ \i x -> decl "output" i x ["name", "type", "expr"] $ \d nm ty -> do
    e <- withCtx "expr" (field "output" "expr" d >>= kExprFromValue env)
    Right (KOutDecl nm ty e)
  Right KernelSpec
    { ksName    = name
    , ksEnums   = enums
    , ksInputs  = inputs
    , ksRegs    = regs
    , ksWires   = wires
    , ksOutputs = outputs
    }
  where
    -- Missing list sections default to empty.
    listOf :: String -> Aeson.Object -> (Int -> Value -> Decode a) -> Decode [a]
    listOf k o f = case optField k o of
      Nothing -> Right []
      Just x  -> do
        xs <- asArray k x
        forM (zip [0 ..] xs) (uncurry f)

-- | Compact single-line encoding.
encodeKernelJSON :: KernelSpec -> BL.ByteString
encodeKernelJSON = Aeson.encode . kernelSpecToValue

-- | Human-friendly, stably ordered, 2-space indented encoding (trailing newline).
encodeKernelJSONPretty :: KernelSpec -> BL.ByteString
encodeKernelJSONPretty spec =
  AP.encodePretty' cfg (kernelSpecToValue spec) <> "\n"
  where
    cfg = AP.defConfig
      { AP.confIndent  = AP.Spaces 2
      , AP.confCompare = AP.keyOrder keyOrderList <> compare
      }
    keyOrderList =
      [ "afsm", "name", "enums", "inputs", "regs", "wires", "outputs"
      , "type", "init", "next", "expr", "ctors"
      , "op", "scale", "x", "a", "b", "if", "then", "else", "clamp", "lo", "hi"
      , "enum", "ctor", "tag", "fixed64"
      ]

-- | Decode a Kernel JSON IR document from bytes (structural only).
decodeKernelJSON :: BL.ByteString -> Either String KernelSpec
decodeKernelJSON bytes = do
  v <- Aeson.eitherDecode bytes
  kernelSpecFromValue v
