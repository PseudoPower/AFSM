{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Kernel
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Two-level deeply embedded synchronous circuit IR ('KernelSpec') designed for
-- __bit-exact multi-backend compilation__ across Haskell, C99, Rust, and
-- WebAssembly (+ TypeScript wrapper).
--
-- === Semantic Guarantees (Zero UB Across All 4 Backends)
--
-- * __Explicit integer overflow__: Distinguishes wrapping ('OpAddWrap',
--   'OpSubWrap', 'OpMulWrap', 'OpNegWrap') from saturating ('OpAddSat',
--   'OpSubSat', 'OpMulSat', 'OpNegSat', 'OpAbsSat') — never emits UB signed
--   overflow in C99.
-- * __Total safe division__: 'OpSafeQuot' and 'OpSafeRem' truncate toward zero,
--   return @0@ on division by zero, and saturate @INT_MIN / -1@ to @INT_MAX@
--   (remainder @0@), preventing C99 UB, Rust panics, and Wasm traps.
-- * __Deterministic fixed-point__: 'KFixed64' stores scaled 'Int64' values and
--   implements 'OpFixedMulSat' using pure 64-bit exact quotient/remainder
--   decomposition (zero @__int128@, zero floating-point drift).
-- * __Canonical floating-point__: 'OpMin'/'OpMax' compile to explicit
--   @if a < b then a else b@ (avoiding C @fmin@ / Rust @f64::min@ / Wasm
--   @f64.min@ NaN divergences) and C99 emits @#pragma STDC FP_CONTRACT OFF@.
-- * __Two-phase synchronous registers__: Every 'EReg' reads the /previous/
--   tick's committed register state while 'ksWires' is statically proved
--   acyclic, eliminating feedback cycle hazards across all backends.
-----------------------------------------------------------------------------

module AFSM.Kernel
  ( -- * Canonical Value & Type Universe
    KType(..)
  , KVal(..)
  , kValType
  , kValBitEq
  , fixedMulSatExact

    -- * First-Order Zero-UB Expressions
  , KUnOp(..)
  , KBinOp(..)
  , KExpr(..)

    -- * Synchronous Kernel Specification
  , KField(..)
  , KRegDecl(..)
  , KWireDecl(..)
  , KOutDecl(..)
  , KernelSpec(..)

    -- * Validation, Topological Sorting & Composition
  , validateKernel
  , typecheckExpr
  , composeKernels

    -- * Canonical Reference Interpreter & AFSM Bridge
  , kernelInitState
  , evalKernelStep
  , evalKernelStream
  , kernelToPSM
  , kernelToSnapCircuit

    -- * Ergonomic Host-Haskell Builder Combinators
  , litBool, litI32, litI64, litFixed, litF64, litEnum
  , kIn, kReg, kWire
  , kNot, kNegWrap, kNegSat, kAbsSat, kI32ToI64, kI64ToI32, kI64ToF64, kEnumTag
  , (.+), (.-), (.*), (.+|), (.-|), (.*|), (./?), (.%?)
  , kFixedMul, kFAdd, kFSub, kFMul, kFDiv
  , kBitAnd, kBitOr, kBitXor, kShl, kShrLogical, kShrArith
  , kMin, kMax, kClamp
  , (.==), (./=), (.<), (.<=), (.>), (.>=), (.&&), (.||)
  , kIf
  ) where

import Control.Monad (foldM)
import Data.Aeson (FromJSON(..), ToJSON(..), (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import Data.Bits (Bits(..))
import Data.Char (isAlpha, isAlphaNum)
import Data.Functor.Identity (Identity)
import Data.Int (Int32, Int64)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32, Word64)
import GHC.Float (castDoubleToWord64)
import GHC.Generics (Generic)

import AFSM.Circuit
import AFSM.Para

--------------------------------------------------------------------------------
-- Canonical Types & Values
--------------------------------------------------------------------------------

-- | First-order scalar types natively supported across Haskell, C99, Rust,
-- and WebAssembly.
data KType
  = KBool
  | KI32
  | KI64
  | KFixed64 !Int64           -- ^ Scaled 'Int64' fixed-point (@1 <= scale <= 2^31 - 1@)
  | KF64
  | KEnum !String ![String]   -- ^ Finite enumeration @(enumName, constructorNames)@
  deriving (Eq, Ord, Show, Generic)

-- | Runtime value belonging to a 'KType'.
data KVal
  = VBool    !Bool
  | VI32     !Int32
  | VI64     !Int64
  | VFixed64 !Int64 !Int64    -- ^ @(scale, rawInt64)@
  | VF64     !Double
  | VEnum    !String !Int32   -- ^ @(enumName, tag)@
  deriving (Eq, Show, Generic)

instance ToJSON KVal where
  toJSON (VBool b)         = Aeson.object [Key.fromString "t" .= ("bool" :: String), Key.fromString "v" .= b]
  toJSON (VI32 n)          = Aeson.object [Key.fromString "t" .= ("i32" :: String), Key.fromString "v" .= n]
  toJSON (VI64 n)          = Aeson.object [Key.fromString "t" .= ("i64" :: String), Key.fromString "v" .= n]
  toJSON (VFixed64 sc raw) = Aeson.object [Key.fromString "t" .= ("fixed64" :: String), Key.fromString "s" .= sc, Key.fromString "v" .= raw]
  toJSON (VF64 d)          = Aeson.object [Key.fromString "t" .= ("f64" :: String), Key.fromString "v" .= d]
  toJSON (VEnum nm tag)    = Aeson.object [Key.fromString "t" .= ("enum" :: String), Key.fromString "e" .= nm, Key.fromString "v" .= tag]

instance FromJSON KVal where
  parseJSON = Aeson.withObject "KVal" $ \obj -> do
    tag <- obj .: Key.fromString "t"
    case (tag :: String) of
      "bool"    -> VBool <$> obj .: Key.fromString "v"
      "i32"     -> VI32 <$> obj .: Key.fromString "v"
      "i64"     -> VI64 <$> obj .: Key.fromString "v"
      "fixed64" -> VFixed64 <$> obj .: Key.fromString "s" <*> obj .: Key.fromString "v"
      "f64"     -> VF64 <$> obj .: Key.fromString "v"
      "enum"    -> VEnum <$> obj .: Key.fromString "e" <*> obj .: Key.fromString "v"
      other     -> fail ("Unknown KVal tag: " ++ other)

-- | Extract the 'KType' of a 'KVal' given the kernel's enum environment.
kValType :: Map String [String] -> KVal -> Either String KType
kValType _ (VBool _)        = Right KBool
kValType _ (VI32 _)         = Right KI32
kValType _ (VI64 _)         = Right KI64
kValType _ (VFixed64 sc _)
  | sc >= 1 && sc <= 2147483647 = Right (KFixed64 sc)
  | otherwise                   = Left ("KFixed64 scale out of valid range [1..2147483647]: " ++ show sc)
kValType _ (VF64 _)         = Right KF64
kValType enums (VEnum nm t) =
  case Map.lookup nm enums of
    Nothing -> Left ("Unknown enum '" ++ nm ++ "'")
    Just ctors
      | t >= 0 && fromIntegral t < length ctors -> Right (KEnum nm ctors)
      | otherwise -> Left ("Enum '" ++ nm ++ "' tag out of range: " ++ show t)

-- | Bit-exact equality for 'KVal' (distinguishes @-0.0@ vs @+0.0@ via IEEE-754
-- bits, and treats any two @NaN@s as equal for cross-backend validation).
kValBitEq :: KVal -> KVal -> Bool
kValBitEq (VF64 a) (VF64 b)
  | isNaN a && isNaN b = True
  | otherwise          = castDoubleToWord64 a == castDoubleToWord64 b
kValBitEq a b = a == b

--------------------------------------------------------------------------------
-- First-Order Zero-UB Expression Language
--------------------------------------------------------------------------------

-- | Unary operators with canonical cross-backend semantics.
data KUnOp
  = OpNot
  | OpNegWrap
  | OpNegSat
  | OpAbsSat
  | OpI32ToI64
  | OpI64ToI32
  | OpI64ToF64
  | OpEnumTag
  deriving (Eq, Ord, Show)

-- | Binary operators with canonical cross-backend semantics.
data KBinOp
  = OpAddWrap | OpSubWrap | OpMulWrap
  | OpAddSat  | OpSubSat  | OpMulSat
  | OpSafeQuot | OpSafeRem
  | OpBitAnd | OpBitOr | OpBitXor | OpShl | OpShrLogical | OpShrArith
  | OpFixedMulSat !Int64
  | OpFAdd | OpFSub | OpFMul | OpFDiv
  | OpMin | OpMax
  | OpEq | OpNe | OpLt | OpLe | OpGt | OpGe
  | OpAnd | OpOr
  deriving (Eq, Ord, Show)

-- | Acyclic combinational expression node.
data KExpr
  = ELit   !KVal
  | EIn    !String
  | EReg   !String
  | EVar   !String
  | EUnOp  !KUnOp !KExpr
  | EBinOp !KBinOp !KExpr !KExpr
  | EIf    !KExpr !KExpr !KExpr
  | EClamp !KExpr !KExpr !KExpr
  deriving (Eq, Show)

--------------------------------------------------------------------------------
-- Synchronous Kernel Specification
--------------------------------------------------------------------------------

-- | Named typed input field.
data KField = KField
  { kfName :: !String
  , kfType :: !KType
  } deriving (Eq, Show)

-- | Explicit synchronous register (reads previous tick via 'EReg', commits
-- 'krNext' atomically at end of tick).
data KRegDecl = KRegDecl
  { krName :: !String
  , krType :: !KType
  , krInit :: !KVal
  , krNext :: !KExpr
  } deriving (Eq, Show)

-- | Shared acyclic combinational wire binding (evaluated in topological order).
data KWireDecl = KWireDecl
  { kwName :: !String
  , kwType :: !KType
  , kwExpr :: !KExpr
  } deriving (Eq, Show)

-- | Named output field computed each tick.
data KOutDecl = KOutDecl
  { koName :: !String
  , koType :: !KType
  , koExpr :: !KExpr
  } deriving (Eq, Show)

-- | Complete self-contained synchronous circuit specification ready for
-- Haskell verification, C99, Rust, and WebAssembly code generation.
data KernelSpec = KernelSpec
  { ksName    :: !String
  , ksEnums   :: ![(String, [String])]
  , ksInputs  :: ![KField]
  , ksRegs    :: ![KRegDecl]
  , ksWires   :: ![KWireDecl]
  , ksOutputs :: ![KOutDecl]
  } deriving (Eq, Show)

--------------------------------------------------------------------------------
-- Static Validation, Type Checking & Combinational Acyclicity
--------------------------------------------------------------------------------

reservedKeywords :: Set String
reservedKeywords = Set.fromList
  [ "int", "void", "return", "struct", "enum", "if", "else", "for", "while"
  , "switch", "case", "default", "const", "static", "extern", "typedef"
  , "fn", "let", "mut", "pub", "impl", "match", "self", "Self", "type", "mod"
  , "true", "false", "as", "in", "loop", "break", "continue", "class", "function"
  , "init", "step", "state", "input", "output", "memory"
  ]

isValidIdent :: String -> Bool
isValidIdent [] = False
isValidIdent s@(c : cs) =
  (isAlpha c || c == '_')
    && all (\x -> isAlphaNum x || x == '_') cs
    && not (Set.member s reservedKeywords)

data TypeEnv = TypeEnv
  { teEnums  :: !(Map String [String])
  , teInputs :: !(Map String KType)
  , teRegs   :: !(Map String KType)
  , teWires  :: !(Map String KType)
  }

isIntType :: KType -> Bool
isIntType KI32 = True
isIntType KI64 = True
isIntType _    = False

isIntOrFixedType :: KType -> Bool
isIntOrFixedType KI32         = True
isIntOrFixedType KI64         = True
isIntOrFixedType (KFixed64 _) = True
isIntOrFixedType _            = False

isNumericType :: KType -> Bool
isNumericType KF64 = True
isNumericType t    = isIntOrFixedType t

-- | Statically infer and verify the 'KType' of a 'KExpr' against a 'KernelSpec'.
typecheckExpr :: KernelSpec -> KExpr -> Either String KType
typecheckExpr spec = go env
  where
    env = TypeEnv
      { teEnums  = Map.fromList (ksEnums spec)
      , teInputs = Map.fromList [ (kfName f, kfType f) | f <- ksInputs spec ]
      , teRegs   = Map.fromList [ (krName r, krType r) | r <- ksRegs spec ]
      , teWires  = Map.fromList [ (kwName w, kwType w) | w <- ksWires spec ]
      }

    go :: TypeEnv -> KExpr -> Either String KType
    go e (ELit v)  = kValType (teEnums e) v
    go e (EIn nm)  = maybe (Left ("Unknown input '" ++ nm ++ "'")) Right (Map.lookup nm (teInputs e))
    go e (EReg nm) = maybe (Left ("Unknown register '" ++ nm ++ "'")) Right (Map.lookup nm (teRegs e))
    go e (EVar nm) = maybe (Left ("Unknown wire '" ++ nm ++ "'")) Right (Map.lookup nm (teWires e))
    go e (EUnOp op x) = do
      tx <- go e x
      case op of
        OpNot
          | tx == KBool -> Right KBool
          | otherwise   -> Left ("OpNot expects KBool, got " ++ show tx)
        OpNegWrap
          | isNumericType tx -> Right tx
          | otherwise        -> Left ("OpNegWrap expects numeric type, got " ++ show tx)
        OpNegSat
          | isNumericType tx -> Right tx
          | otherwise        -> Left ("OpNegSat expects numeric type, got " ++ show tx)
        OpAbsSat
          | isNumericType tx -> Right tx
          | otherwise        -> Left ("OpAbsSat expects numeric type, got " ++ show tx)
        OpI32ToI64
          | tx == KI32 -> Right KI64
          | otherwise  -> Left ("OpI32ToI64 expects KI32, got " ++ show tx)
        OpI64ToI32
          | tx == KI64 -> Right KI32
          | otherwise  -> Left ("OpI64ToI32 expects KI64, got " ++ show tx)
        OpI64ToF64
          | tx == KI64 -> Right KF64
          | otherwise  -> Left ("OpI64ToF64 expects KI64, got " ++ show tx)
        OpEnumTag ->
          case tx of
            KEnum _ _ -> Right KI32
            _         -> Left ("OpEnumTag expects KEnum, got " ++ show tx)
    go e (EBinOp op x y) = do
      tx <- go e x
      ty <- go e y
      if tx /= ty
        then Left ("Binary op " ++ show op ++ " operand type mismatch: " ++ show tx ++ " vs " ++ show ty)
        else case op of
          OpAddWrap | isIntOrFixedType tx -> Right tx
          OpSubWrap | isIntOrFixedType tx -> Right tx
          OpMulWrap | isIntType tx        -> Right tx
          OpAddSat  | isIntOrFixedType tx -> Right tx
          OpSubSat  | isIntOrFixedType tx -> Right tx
          OpMulSat  | isIntType tx        -> Right tx
          OpSafeQuot | isIntType tx       -> Right tx
          OpSafeRem  | isIntType tx       -> Right tx
          OpBitAnd   | isIntType tx       -> Right tx
          OpBitOr    | isIntType tx       -> Right tx
          OpBitXor   | isIntType tx       -> Right tx
          OpShl        | isIntType tx     -> Right tx
          OpShrLogical | isIntType tx     -> Right tx
          OpShrArith   | isIntType tx     -> Right tx
          OpFixedMulSat sc ->
            case tx of
              KFixed64 sc'
                | sc == sc' && sc >= 1 && sc <= 2147483647 -> Right tx
                | otherwise -> Left ("OpFixedMulSat scale mismatch or invalid: " ++ show sc ++ " vs " ++ show sc')
              _ -> Left ("OpFixedMulSat expects KFixed64, got " ++ show tx)
          OpFAdd | tx == KF64 -> Right KF64
          OpFSub | tx == KF64 -> Right KF64
          OpFMul | tx == KF64 -> Right KF64
          OpFDiv | tx == KF64 -> Right KF64
          OpMin  | isNumericType tx -> Right tx
          OpMax  | isNumericType tx -> Right tx
          OpEq   -> Right KBool
          OpNe   -> Right KBool
          OpLt   | isNumericType tx -> Right KBool
          OpLe   | isNumericType tx -> Right KBool
          OpGt   | isNumericType tx -> Right KBool
          OpGe   | isNumericType tx -> Right KBool
          OpAnd  | tx == KBool -> Right KBool
          OpOr   | tx == KBool -> Right KBool
          _      -> Left ("Operator " ++ show op ++ " does not support type " ++ show tx)
    go e (EIf c t f) = do
      tc <- go e c
      tt <- go e t
      tf <- go e f
      if tc /= KBool
        then Left ("EIf condition must be KBool, got " ++ show tc)
        else if tt /= tf
          then Left ("EIf branch mismatch: " ++ show tt ++ " vs " ++ show tf)
          else Right tt
    go e (EClamp x lo hi) = do
      tx  <- go e x
      tlo <- go e lo
      thi <- go e hi
      if not (isNumericType tx)
        then Left ("EClamp requires numeric type, got " ++ show tx)
        else if tx /= tlo || tx /= thi
          then Left ("EClamp type mismatch: " ++ show (tx, tlo, thi))
          else Right tx

exprWireDeps :: KExpr -> Set String
exprWireDeps (ELit _)        = Set.empty
exprWireDeps (EIn _)         = Set.empty
exprWireDeps (EReg _)        = Set.empty
exprWireDeps (EVar v)        = Set.singleton v
exprWireDeps (EUnOp _ x)     = exprWireDeps x
exprWireDeps (EBinOp _ x y)  = Set.union (exprWireDeps x) (exprWireDeps y)
exprWireDeps (EIf c t f)     = Set.unions [exprWireDeps c, exprWireDeps t, exprWireDeps f]
exprWireDeps (EClamp x l h)  = Set.unions [exprWireDeps x, exprWireDeps l, exprWireDeps h]

topoSortWires :: [KWireDecl] -> Either String [KWireDecl]
topoSortWires wires =
  let wireMap = Map.fromList [ (kwName w, w) | w <- wires ]
      names   = map kwName wires
      dfs :: Set String -> Set String -> [String] -> [String] -> Either String (Set String, [String])
      dfs _ visited acc [] = Right (visited, acc)
      dfs visiting visited acc (nm : rest)
        | Set.member nm visited  = dfs visiting visited acc rest
        | Set.member nm visiting = Left ("Combinational wire cycle detected involving '" ++ nm ++ "'")
        | otherwise =
            case Map.lookup nm wireMap of
              Nothing -> Left ("Unknown wire referenced: '" ++ nm ++ "'")
              Just wd -> do
                let deps = Set.toAscList (exprWireDeps (kwExpr wd))
                (visited1, acc1) <- dfs (Set.insert nm visiting) visited acc deps
                dfs visiting (Set.insert nm visited1) (nm : acc1) rest
  in do
       (_, revOrder) <- dfs Set.empty Set.empty [] names
       let orderedNames = reverse revOrder
       Right [ w | nm <- orderedNames, Just w <- [Map.lookup nm wireMap] ]

-- | Validate identifiers, uniqueness, enum bounds, fixed-point scales, static
-- expression types, and combinational wire acyclicity, returning a
-- topologically sorted 'KernelSpec'.
validateKernel :: KernelSpec -> Either [String] KernelSpec
validateKernel spec =
  let errs0 =
        [ "Invalid kernel name '" ++ ksName spec ++ "'" | not (isValidIdent (ksName spec)) ]
        ++ checkEnums (ksEnums spec)
        ++ checkUnique "input" (map kfName (ksInputs spec))
        ++ checkUnique "register" (map krName (ksRegs spec))
        ++ checkUnique "wire" (map kwName (ksWires spec))
        ++ checkUnique "output" (map koName (ksOutputs spec))
        ++ checkTypesValid
      enumMap = Map.fromList (ksEnums spec)
      checkTypesValid =
        concatMap (checkType enumMap . kfType) (ksInputs spec)
        ++ concatMap (checkType enumMap . krType) (ksRegs spec)
        ++ concatMap (checkType enumMap . kwType) (ksWires spec)
        ++ concatMap (checkType enumMap . koType) (ksOutputs spec)
        ++ concatMap (checkRegInit enumMap) (ksRegs spec)
        ++ concatMap checkWireType (ksWires spec)
        ++ concatMap checkRegNext (ksRegs spec)
        ++ concatMap checkOutType (ksOutputs spec)
  in if not (null errs0)
       then Left errs0
       else case topoSortWires (ksWires spec) of
         Left cycErr       -> Left [cycErr]
         Right sortedWires -> Right spec { ksWires = sortedWires }
  where
    checkEnums es =
      checkUnique "enum" (map fst es)
      ++ concat
           [ [ "Enum '" ++ nm ++ "' must have at least one constructor" | null ctors ]
             ++ checkUnique ("enum " ++ nm ++ " constructor") ctors
           | (nm, ctors) <- es
           ]

    checkUnique kind xs =
      let badIdents = [ "Invalid " ++ kind ++ " identifier '" ++ x ++ "'" | x <- xs, not (isValidIdent x) ]
          dups = findDups Set.empty [] xs
      in badIdents ++ [ "Duplicate " ++ kind ++ " name '" ++ d ++ "'" | d <- dups ]

    findDups _ acc [] = reverse acc
    findDups seen acc (x : xs)
      | Set.member x seen = findDups seen (x : acc) xs
      | otherwise         = findDups (Set.insert x seen) acc xs

    checkType _ (KFixed64 sc)
      | sc >= 1 && sc <= 2147483647 = []
      | otherwise = ["KFixed64 scale must be in [1..2147483647], got " ++ show sc]
    checkType em (KEnum nm ctors) =
      case Map.lookup nm em of
        Nothing -> ["Enum '" ++ nm ++ "' is not declared in ksEnums"]
        Just declCtors
          | declCtors == ctors -> []
          | otherwise -> ["Enum '" ++ nm ++ "' constructors do not match declaration"]
    checkType _ _ = []

    checkRegInit em r =
      case kValType em (krInit r) of
        Left e -> ["Register '" ++ krName r ++ "' init error: " ++ e]
        Right t
          | t == krType r -> []
          | otherwise -> ["Register '" ++ krName r ++ "' init type " ++ show t ++ " /= declared " ++ show (krType r)]

    checkWireType w =
      case typecheckExpr spec (kwExpr w) of
        Left e -> ["Wire '" ++ kwName w ++ "': " ++ e]
        Right t
          | t == kwType w -> []
          | otherwise -> ["Wire '" ++ kwName w ++ "' expr type " ++ show t ++ " /= declared " ++ show (kwType w)]

    checkRegNext r =
      case typecheckExpr spec (krNext r) of
        Left e -> ["Register '" ++ krName r ++ "' next expr: " ++ e]
        Right t
          | t == krType r -> []
          | otherwise -> ["Register '" ++ krName r ++ "' next type " ++ show t ++ " /= declared " ++ show (krType r)]

    checkOutType o =
      case typecheckExpr spec (koExpr o) of
        Left e -> ["Output '" ++ koName o ++ "': " ++ e]
        Right t
          | t == koType o -> []
          | otherwise -> ["Output '" ++ koName o ++ "' expr type " ++ show t ++ " /= declared " ++ show (koType o)]

--------------------------------------------------------------------------------
-- Host-Level Kernel Composition (Staging Elaboration)
--------------------------------------------------------------------------------

-- | Sequentially compose two 'KernelSpec's into a single flat 'KernelSpec' by
-- wiring @(upstreamOutputName, downstreamInputName)@ pairs and automatically
-- prefixing internal registers and wires to avoid collisions.
composeKernels
  :: String             -- ^ Composite kernel name
  -> KernelSpec         -- ^ Upstream kernel
  -> KernelSpec         -- ^ Downstream kernel
  -> [(String, String)] -- ^ Wiring pairs @(upOutputName, downInputName)@
  -> Either [String] KernelSpec
composeKernels newName k1 k2 wiring = do
  v1 <- validateKernel k1
  v2 <- validateKernel k2
  let wiredDownIns = Set.fromList (map snd wiring)
      upOutMap     = Map.fromList [ (koName o, o) | o <- ksOutputs v1 ]
      downInMap    = Map.fromList [ (kfName f, f) | f <- ksInputs v2 ]
      wireErrs     = concat
        [ case (Map.lookup uo upOutMap, Map.lookup di downInMap) of
            (Nothing, _) -> ["composeKernels: unknown upstream output '" ++ uo ++ "'"]
            (_, Nothing) -> ["composeKernels: unknown downstream input '" ++ di ++ "'"]
            (Just o, Just f)
              | koType o == kfType f -> []
              | otherwise -> ["composeKernels: type mismatch wiring '" ++ uo ++ "' (" ++ show (koType o) ++ ") -> '" ++ di ++ "' (" ++ show (kfType f) ++ ")"]
        | (uo, di) <- wiring
        ]
  if not (null wireErrs)
    then Left wireErrs
    else
      let p1 s = "s1_" ++ s
          p2 s = "s2_" ++ s
          bridgeName di = "bridge_" ++ di
          -- Prefix registers/wires of k1 & k2; keep exposed inputs/outputs clean
          rew1 = rewriteExpr Right p1 p1
          rew2 = rewriteExpr (\inNm -> if Set.member inNm wiredDownIns then Left (bridgeName inNm) else Right inNm) p2 p2
          wires1 = [ KWireDecl (p1 (kwName w)) (kwType w) (rew1 (kwExpr w)) | w <- ksWires v1 ]
          bridgeWires =
            [ KWireDecl (bridgeName di) (koType o) (rew1 (koExpr o))
            | (uo, di) <- wiring
            , Just o <- [Map.lookup uo upOutMap]
            ]
          wires2 = [ KWireDecl (p2 (kwName w)) (kwType w) (rew2 (kwExpr w)) | w <- ksWires v2 ]
          regs1  = [ KRegDecl (p1 (krName r)) (krType r) (krInit r) (rew1 (krNext r)) | r <- ksRegs v1 ]
          regs2  = [ KRegDecl (p2 (krName r)) (krType r) (krInit r) (rew2 (krNext r)) | r <- ksRegs v2 ]
          outs2  = [ KOutDecl (koName o) (koType o) (rew2 (koExpr o)) | o <- ksOutputs v2 ]
          unwiredDownIns = [ f | f <- ksInputs v2, not (Set.member (kfName f) wiredDownIns) ]
          mergedEnums = List.nubBy (\a b -> fst a == fst b) (ksEnums v1 ++ ksEnums v2)
      in validateKernel KernelSpec
           { ksName    = newName
           , ksEnums   = mergedEnums
           , ksInputs  = ksInputs v1 ++ unwiredDownIns
           , ksRegs    = regs1 ++ regs2
           , ksWires   = wires1 ++ bridgeWires ++ wires2
           , ksOutputs = outs2
           }
  where
    rewriteExpr :: (String -> Either String String) -> (String -> String) -> (String -> String) -> KExpr -> KExpr
    rewriteExpr fIn fReg fVar = go
      where
        go e@(ELit _)    = e
        go (EIn nm)      = case fIn nm of Left w -> EVar w; Right i -> EIn i
        go (EReg nm)     = EReg (fReg nm)
        go (EVar nm)     = EVar (fVar nm)
        go (EUnOp op x)  = EUnOp op (go x)
        go (EBinOp o x y) = EBinOp o (go x) (go y)
        go (EIf c t f)   = EIf (go c) (go t) (go f)
        go (EClamp x l h) = EClamp (go x) (go l) (go h)

--------------------------------------------------------------------------------
-- Canonical Reference Semantics (Bit-Exact Oracle)
--------------------------------------------------------------------------------

clampI32 :: Integer -> Int32
clampI32 n
  | n < fromIntegral (minBound :: Int32) = minBound
  | n > fromIntegral (maxBound :: Int32) = maxBound
  | otherwise                            = fromIntegral n

clampI64 :: Integer -> Int64
clampI64 n
  | n < fromIntegral (minBound :: Int64) = minBound
  | n > fromIntegral (maxBound :: Int64) = maxBound
  | otherwise                            = fromIntegral n

-- | Exact saturating fixed-point multiply @trunc((a * b) / scale)@ matching
-- the 64-bit quotient/remainder decomposition emitted in C99, Rust, and Wasm.
fixedMulSatExact :: Int64 -> Int64 -> Int64 -> Int64
fixedMulSatExact scale a b
  | scale <= 0 = 0
  | otherwise  = clampI64 (quot (toInteger a * toInteger b) (toInteger scale))

evalUnOp :: KUnOp -> KVal -> Either String KVal
evalUnOp OpNot (VBool b) = Right (VBool (not b))
evalUnOp OpNegWrap (VI32 x) = Right (VI32 (0 - x))
evalUnOp OpNegWrap (VI64 x) = Right (VI64 (0 - x))
evalUnOp OpNegWrap (VFixed64 sc x) = Right (VFixed64 sc (0 - x))
evalUnOp OpNegWrap (VF64 x) = Right (VF64 (negate x))
evalUnOp OpNegSat (VI32 x) = Right (VI32 (if x == minBound then maxBound else negate x))
evalUnOp OpNegSat (VI64 x) = Right (VI64 (if x == minBound then maxBound else negate x))
evalUnOp OpNegSat (VFixed64 sc x) = Right (VFixed64 sc (if x == minBound then maxBound else negate x))
evalUnOp OpNegSat (VF64 x) = Right (VF64 (negate x))
evalUnOp OpAbsSat (VI32 x) = Right (VI32 (if x < 0 then (if x == minBound then maxBound else negate x) else x))
evalUnOp OpAbsSat (VI64 x) = Right (VI64 (if x < 0 then (if x == minBound then maxBound else negate x) else x))
evalUnOp OpAbsSat (VFixed64 sc x) = Right (VFixed64 sc (if x < 0 then (if x == minBound then maxBound else negate x) else x))
evalUnOp OpAbsSat (VF64 x) = Right (VF64 (abs x))
evalUnOp OpI32ToI64 (VI32 x) = Right (VI64 (fromIntegral x))
evalUnOp OpI64ToI32 (VI64 x) = Right (VI32 (fromIntegral x))
evalUnOp OpI64ToF64 (VI64 x) = Right (VF64 (fromIntegral x))
evalUnOp OpEnumTag (VEnum _ t) = Right (VI32 t)
evalUnOp op v = Left ("evalUnOp type error: " ++ show op ++ " on " ++ show v)

evalBinOp :: KBinOp -> KVal -> KVal -> Either String KVal
evalBinOp OpAddWrap (VI32 a) (VI32 b) = Right (VI32 (a + b))
evalBinOp OpAddWrap (VI64 a) (VI64 b) = Right (VI64 (a + b))
evalBinOp OpAddWrap (VFixed64 sc a) (VFixed64 _ b) = Right (VFixed64 sc (a + b))
evalBinOp OpSubWrap (VI32 a) (VI32 b) = Right (VI32 (a - b))
evalBinOp OpSubWrap (VI64 a) (VI64 b) = Right (VI64 (a - b))
evalBinOp OpSubWrap (VFixed64 sc a) (VFixed64 _ b) = Right (VFixed64 sc (a - b))
evalBinOp OpMulWrap (VI32 a) (VI32 b) = Right (VI32 (a * b))
evalBinOp OpMulWrap (VI64 a) (VI64 b) = Right (VI64 (a * b))
evalBinOp OpAddSat (VI32 a) (VI32 b) = Right (VI32 (clampI32 (toInteger a + toInteger b)))
evalBinOp OpAddSat (VI64 a) (VI64 b) = Right (VI64 (clampI64 (toInteger a + toInteger b)))
evalBinOp OpAddSat (VFixed64 sc a) (VFixed64 _ b) = Right (VFixed64 sc (clampI64 (toInteger a + toInteger b)))
evalBinOp OpSubSat (VI32 a) (VI32 b) = Right (VI32 (clampI32 (toInteger a - toInteger b)))
evalBinOp OpSubSat (VI64 a) (VI64 b) = Right (VI64 (clampI64 (toInteger a - toInteger b)))
evalBinOp OpSubSat (VFixed64 sc a) (VFixed64 _ b) = Right (VFixed64 sc (clampI64 (toInteger a - toInteger b)))
evalBinOp OpMulSat (VI32 a) (VI32 b) = Right (VI32 (clampI32 (toInteger a * toInteger b)))
evalBinOp OpMulSat (VI64 a) (VI64 b) = Right (VI64 (clampI64 (toInteger a * toInteger b)))
evalBinOp OpSafeQuot (VI32 a) (VI32 b)
  | b == 0                  = Right (VI32 0)
  | a == minBound && b == -1 = Right (VI32 maxBound)
  | otherwise               = Right (VI32 (quot a b))
evalBinOp OpSafeQuot (VI64 a) (VI64 b)
  | b == 0                  = Right (VI64 0)
  | a == minBound && b == -1 = Right (VI64 maxBound)
  | otherwise               = Right (VI64 (quot a b))
evalBinOp OpSafeRem (VI32 a) (VI32 b)
  | b == 0                  = Right (VI32 0)
  | a == minBound && b == -1 = Right (VI32 0)
  | otherwise               = Right (VI32 (rem a b))
evalBinOp OpSafeRem (VI64 a) (VI64 b)
  | b == 0                  = Right (VI64 0)
  | a == minBound && b == -1 = Right (VI64 0)
  | otherwise               = Right (VI64 (rem a b))
evalBinOp OpBitAnd (VI32 a) (VI32 b) = Right (VI32 (a .&. b))
evalBinOp OpBitAnd (VI64 a) (VI64 b) = Right (VI64 (a .&. b))
evalBinOp OpBitOr (VI32 a) (VI32 b)  = Right (VI32 (a .|. b))
evalBinOp OpBitOr (VI64 a) (VI64 b)  = Right (VI64 (a .|. b))
evalBinOp OpBitXor (VI32 a) (VI32 b) = Right (VI32 (a `xor` b))
evalBinOp OpBitXor (VI64 a) (VI64 b) = Right (VI64 (a `xor` b))
evalBinOp OpShl (VI32 a) (VI32 b)    = Right (VI32 (shiftL a (fromIntegral (b .&. 31))))
evalBinOp OpShl (VI64 a) (VI64 b)    = Right (VI64 (shiftL a (fromIntegral (b .&. 63))))
evalBinOp OpShrLogical (VI32 a) (VI32 b) =
  let k = fromIntegral (b .&. 31)
      u = fromIntegral a :: Word32
  in Right (VI32 (fromIntegral (shiftR u k)))
evalBinOp OpShrLogical (VI64 a) (VI64 b) =
  let k = fromIntegral (b .&. 63)
      u = fromIntegral a :: Word64
  in Right (VI64 (fromIntegral (shiftR u k)))
evalBinOp OpShrArith (VI32 a) (VI32 b) = Right (VI32 (shiftR a (fromIntegral (b .&. 31))))
evalBinOp OpShrArith (VI64 a) (VI64 b) = Right (VI64 (shiftR a (fromIntegral (b .&. 63))))
evalBinOp (OpFixedMulSat sc) (VFixed64 _ a) (VFixed64 _ b) =
  Right (VFixed64 sc (fixedMulSatExact sc a b))
evalBinOp OpFAdd (VF64 a) (VF64 b) = Right (VF64 (a + b))
evalBinOp OpFSub (VF64 a) (VF64 b) = Right (VF64 (a - b))
evalBinOp OpFMul (VF64 a) (VF64 b) = Right (VF64 (a * b))
evalBinOp OpFDiv (VF64 a) (VF64 b) = Right (VF64 (a / b))
-- Canonical explicit branch min/max matching all backends (including NaN / -0.0)
evalBinOp OpMin (VI32 a) (VI32 b) = Right (VI32 (if a < b then a else b))
evalBinOp OpMin (VI64 a) (VI64 b) = Right (VI64 (if a < b then a else b))
evalBinOp OpMin (VFixed64 sc a) (VFixed64 _ b) = Right (VFixed64 sc (if a < b then a else b))
evalBinOp OpMin (VF64 a) (VF64 b) = Right (VF64 (if a < b then a else b))
evalBinOp OpMax (VI32 a) (VI32 b) = Right (VI32 (if a > b then a else b))
evalBinOp OpMax (VI64 a) (VI64 b) = Right (VI64 (if a > b then a else b))
evalBinOp OpMax (VFixed64 sc a) (VFixed64 _ b) = Right (VFixed64 sc (if a > b then a else b))
evalBinOp OpMax (VF64 a) (VF64 b) = Right (VF64 (if a > b then a else b))
evalBinOp OpEq a b = Right (VBool (a == b))
evalBinOp OpNe a b = Right (VBool (a /= b))
evalBinOp OpLt (VI32 a) (VI32 b) = Right (VBool (a < b))
evalBinOp OpLt (VI64 a) (VI64 b) = Right (VBool (a < b))
evalBinOp OpLt (VFixed64 _ a) (VFixed64 _ b) = Right (VBool (a < b))
evalBinOp OpLt (VF64 a) (VF64 b) = Right (VBool (a < b))
evalBinOp OpLe (VI32 a) (VI32 b) = Right (VBool (a <= b))
evalBinOp OpLe (VI64 a) (VI64 b) = Right (VBool (a <= b))
evalBinOp OpLe (VFixed64 _ a) (VFixed64 _ b) = Right (VBool (a <= b))
evalBinOp OpLe (VF64 a) (VF64 b) = Right (VBool (a <= b))
evalBinOp OpGt (VI32 a) (VI32 b) = Right (VBool (a > b))
evalBinOp OpGt (VI64 a) (VI64 b) = Right (VBool (a > b))
evalBinOp OpGt (VFixed64 _ a) (VFixed64 _ b) = Right (VBool (a > b))
evalBinOp OpGt (VF64 a) (VF64 b) = Right (VBool (a > b))
evalBinOp OpGe (VI32 a) (VI32 b) = Right (VBool (a >= b))
evalBinOp OpGe (VI64 a) (VI64 b) = Right (VBool (a >= b))
evalBinOp OpGe (VFixed64 _ a) (VFixed64 _ b) = Right (VBool (a >= b))
evalBinOp OpGe (VF64 a) (VF64 b) = Right (VBool (a >= b))
evalBinOp OpAnd (VBool a) (VBool b) = Right (VBool (a && b))
evalBinOp OpOr  (VBool a) (VBool b) = Right (VBool (a || b))
evalBinOp op a b = Left ("evalBinOp type error: " ++ show op ++ " on " ++ show (a, b))

evalExpr :: Map String KVal -> Map String KVal -> Map String KVal -> KExpr -> Either String KVal
evalExpr ins regs wires = go
  where
    go (ELit v)  = Right v
    go (EIn nm)  = maybe (Left ("Missing runtime input '" ++ nm ++ "'")) Right (Map.lookup nm ins)
    go (EReg nm) = maybe (Left ("Missing runtime register '" ++ nm ++ "'")) Right (Map.lookup nm regs)
    go (EVar nm) = maybe (Left ("Missing runtime wire '" ++ nm ++ "'")) Right (Map.lookup nm wires)
    go (EUnOp op x) = go x >>= evalUnOp op
    go (EBinOp op x y) = do
      vx <- go x
      vy <- go y
      evalBinOp op vx vy
    go (EIf c t f) = do
      vc <- go c
      case vc of
        VBool True  -> go t
        VBool False -> go f
        other       -> Left ("EIf expected VBool, got " ++ show other)
    go (EClamp x lo hi) = do
      vx  <- go x
      vlo <- go lo
      vhi <- go hi
      m1  <- evalBinOp OpMax vx vlo
      evalBinOp OpMin m1 vhi

-- | Initial register state map for a 'KernelSpec'.
kernelInitState :: KernelSpec -> Map String KVal
kernelInitState spec = Map.fromList [ (krName r, krInit r) | r <- ksRegs spec ]

-- | Execute one canonical two-phase synchronous tick on a validated 'KernelSpec'.
evalKernelStep
  :: KernelSpec
  -> Map String KVal -- ^ Previous register state
  -> Map String KVal -- ^ Current tick inputs
  -> Either String (Map String KVal, Map String KVal) -- ^ @(nextRegs, outputs)@
evalKernelStep spec prevRegs inputs = do
  -- Phase 1: evaluate acyclic wires in topological order
  wireVals <- foldM evalWire Map.empty (ksWires spec)
  -- Phase 2a: compute outputs from inputs, prevRegs, and wires
  outs <- foldM (evalOut wireVals) Map.empty (ksOutputs spec)
  -- Phase 2b: compute next register values synchronously from inputs, prevRegs, and wires
  nextRegs <- foldM (evalReg wireVals) Map.empty (ksRegs spec)
  Right (nextRegs, outs)
  where
    evalWire acc w = do
      v <- evalExpr inputs prevRegs acc (kwExpr w)
      Right (Map.insert (kwName w) v acc)
    evalOut wv acc o = do
      v <- evalExpr inputs prevRegs wv (koExpr o)
      Right (Map.insert (koName o) v acc)
    evalReg wv acc r = do
      v <- evalExpr inputs prevRegs wv (krNext r)
      Right (Map.insert (krName r) v acc)

-- | Execute a stream of input maps on a validated 'KernelSpec', returning the
-- final register state and all tick outputs.
evalKernelStream
  :: KernelSpec
  -> [Map String KVal]
  -> Either [String] (Map String KVal, [Map String KVal])
evalKernelStream rawSpec inputs = do
  spec <- validateKernel rawSpec
  let st0 = kernelInitState spec
  case go spec st0 inputs [] of
    Left err  -> Left [err]
    Right res -> Right res
  where
    go _ !st [] acc = Right (st, reverse acc)
    go spec !st (x : xs) acc =
      case evalKernelStep spec st x of
        Left err       -> Left err
        Right (st', y) -> go spec st' xs (y : acc)

-- | Lower a validated 'KernelSpec' directly into an explicit-state 'PSM'
-- (bridging into "AFSM.Para", "AFSM.Verify", "AFSM.Rollback", etc.).
kernelToPSM
  :: KernelSpec
  -> Either [String] (PSM Identity (Map String KVal) (Map String KVal) (Map String KVal))
kernelToPSM rawSpec = do
  spec <- validateKernel rawSpec
  Right $ mkPSM
    (\st inpMap ->
      case evalKernelStep spec st inpMap of
        Left err  -> error ("AFSM.Kernel runtime error in '" ++ ksName spec ++ "': " ++ err)
        Right res -> pure res)
    (kernelInitState spec)

-- | Lower a validated 'KernelSpec' directly into a JSON-snapshottable
-- 'SnapCircuit' (immediately unlocking "AFSM.Verify", "AFSM.Trace",
-- "AFSM.Debug.HTML", "AFSM.Migrate", "AFSM.Durable", and
-- "AFSM.Circuit.Concurrent").
kernelToSnapCircuit
  :: KernelSpec
  -> Either [String] (SnapCircuit Identity (Map String KVal) (Map String KVal))
kernelToSnapCircuit rawSpec = do
  psm <- kernelToPSM rawSpec
  Right (snapComponent (ksName rawSpec) psm)

--------------------------------------------------------------------------------
-- Ergonomic Host-Haskell Expression Builders
--------------------------------------------------------------------------------

litBool :: Bool -> KExpr
litBool = ELit . VBool

litI32 :: Int32 -> KExpr
litI32 = ELit . VI32

litI64 :: Int64 -> KExpr
litI64 = ELit . VI64

litFixed :: Int64 -> Int64 -> KExpr
litFixed sc raw = ELit (VFixed64 sc raw)

litF64 :: Double -> KExpr
litF64 = ELit . VF64

litEnum :: String -> Int32 -> KExpr
litEnum nm tag = ELit (VEnum nm tag)

kIn, kReg, kWire :: String -> KExpr
kIn   = EIn
kReg  = EReg
kWire = EVar

kNot, kNegWrap, kNegSat, kAbsSat, kI32ToI64, kI64ToI32, kI64ToF64, kEnumTag :: KExpr -> KExpr
kNot       = EUnOp OpNot
kNegWrap   = EUnOp OpNegWrap
kNegSat    = EUnOp OpNegSat
kAbsSat    = EUnOp OpAbsSat
kI32ToI64  = EUnOp OpI32ToI64
kI64ToI32  = EUnOp OpI64ToI32
kI64ToF64  = EUnOp OpI64ToF64
kEnumTag   = EUnOp OpEnumTag

infixl 7 .*, .*|, ./?, .%?
infixl 6 .+, .-, .+|, .-|
infix  4 .==, ./=, .<, .<=, .>, .>=
infixr 3 .&&
infixr 2 .||

(.+), (.-), (.*), (.+|), (.-|), (.*|), (./?), (.%?) :: KExpr -> KExpr -> KExpr
(.+)  = EBinOp OpAddWrap
(.-)  = EBinOp OpSubWrap
(.*)  = EBinOp OpMulWrap
(.+|) = EBinOp OpAddSat
(.-|) = EBinOp OpSubSat
(.*|) = EBinOp OpMulSat
(./?) = EBinOp OpSafeQuot
(.%?) = EBinOp OpSafeRem

kFixedMul :: Int64 -> KExpr -> KExpr -> KExpr
kFixedMul sc = EBinOp (OpFixedMulSat sc)

kFAdd, kFSub, kFMul, kFDiv :: KExpr -> KExpr -> KExpr
kFAdd = EBinOp OpFAdd
kFSub = EBinOp OpFSub
kFMul = EBinOp OpFMul
kFDiv = EBinOp OpFDiv

kBitAnd, kBitOr, kBitXor, kShl, kShrLogical, kShrArith :: KExpr -> KExpr -> KExpr
kBitAnd     = EBinOp OpBitAnd
kBitOr      = EBinOp OpBitOr
kBitXor     = EBinOp OpBitXor
kShl        = EBinOp OpShl
kShrLogical = EBinOp OpShrLogical
kShrArith   = EBinOp OpShrArith

kMin, kMax :: KExpr -> KExpr -> KExpr
kMin = EBinOp OpMin
kMax = EBinOp OpMax

kClamp :: KExpr -> KExpr -> KExpr -> KExpr
kClamp = EClamp

(.==), (./=), (.<), (.<=), (.>), (.>=), (.&&), (.||) :: KExpr -> KExpr -> KExpr
(.==) = EBinOp OpEq
(./=) = EBinOp OpNe
(.<)  = EBinOp OpLt
(.<=) = EBinOp OpLe
(.>)  = EBinOp OpGt
(.>=) = EBinOp OpGe
(.&&) = EBinOp OpAnd
(.||) = EBinOp OpOr

kIf :: KExpr -> KExpr -> KExpr -> KExpr
kIf = EIf
