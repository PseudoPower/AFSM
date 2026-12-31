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
--
-- === Kernel IR v2: Arrays, Memories \& Bounded Loops
--
-- * __Memories__ ('KMemDecl', @mem name : T[N] = init, default d@) are
--   fixed-size arrays that are part of the kernel state. Reads
--   ('EMemRead', @name[idx]@ with a 'KI32' index) observe the /previous/
--   tick's contents; an out-of-bounds read (@idx < 0 || idx >= N@) returns
--   the declared default @d@.
-- * __ROMs__ ('KRomDecl') are static constant tables with the same total
--   read semantics ('ERomRead'); they are not part of the state.
-- * __Write ports__ ('KWritePort', @write m[idx] <- val when en@): any
--   number per memory. Every @(en, idx, val)@ is evaluated against the
--   pre-tick state, then all enabled writes commit together with the
--   registers at the end of the tick, in declaration order (a later write to
--   the same index wins; out-of-bounds writes are silently dropped). Nothing
--   inside a tick observes them.
-- * __@forall@ write ports__ ('kpRange' = @Just (KRange i lo hi)@) are
--   equivalent to @hi - lo@ ordinary ports for ascending @i@ placed at the
--   port's declaration position; backends compile them to loops.
-- * __Folds__ ('EFold', @fold i in lo..hi with acc : T = a0 : body@) are
--   bounded combinational loops with static bounds whose body may reference
--   the scoped locals @i@ ('KI32') and @acc@ ('ELocal'), read memories and
--   ROMs with dynamic indices, and nest further folds.
-- * Kernels using none of these features are /v1 kernels/; their semantics
--   and generated code are unchanged.
-----------------------------------------------------------------------------

module AFSM.Kernel
  ( -- * Canonical Value & Type Universe
    KType(..)
  , KVal(..)
  , kValType
  , kValBitEq
  , kTypeZero
  , fixedMulSatExact

    -- * First-Order Zero-UB Expressions
  , KUnOp(..)
  , KBinOp(..)
  , KRange(..)
  , KExpr(..)

    -- * Synchronous Kernel Specification
  , KField(..)
  , KRegDecl(..)
  , KWireDecl(..)
  , KOutDecl(..)
  , KMemInit(..)
  , KMemDecl(..)
  , KRomDecl(..)
  , KWritePort(..)
  , KernelSpec(..)
  , emptyKernel

    -- * Validation, Topological Sorting & Composition
  , KValidateOptions(..)
  , defaultValidateOptions
  , validateKernel
  , validateKernelWith
  , typecheckExpr
  , typecheckExprWith
  , composeKernels
  , composeKernelsWith

    -- * Static Analysis Helpers (shared by the code generators)
  , kTypeStateBytes
  , kernelStateBytes
  , kernelUsesV2
  , exprUsesV2
  , exprWireDeps
  , exprFreeLocals
  , exprMemReads
  , KWriteMode(..)
  , kernelWriteModes

    -- * Canonical Reference Interpreter & AFSM Bridge
  , KState(..)
  , kStateBitEq
  , kernelInitState
  , evalKernelStep
  , evalKernelStream
  , evalKernelStreamWith
  , kernelToPSM
  , kernelToPSMWith
  , kernelToSnapCircuit
  , kernelToSnapCircuitWith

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
    -- ** Arrays, memories & loops (Kernel IR v2)
  , kMem, kRom, kLocal, kFold
  , kWrite, kForallWrite
  ) where

import Control.Monad (foldM, forM, unless, when)
import Data.Aeson (FromJSON(..), ToJSON(..), (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Types as AesonT
import Data.Bits (Bits(..))
import Data.Char (isAlpha, isAlphaNum)
import Data.Functor.Identity (Identity)
import Data.Int (Int32, Int64)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import qualified Data.Text as T
import qualified Data.Vector as V
import Data.Word (Word32, Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import GHC.Generics (Generic)
import Numeric (readHex, showHex)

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

-- | Canonical zero value of a 'KType' (@False@, @0@, @+0.0@, or the first
-- enum constructor). Used as the implicit default for memory initialisers.
kTypeZero :: KType -> KVal
kTypeZero KBool          = VBool False
kTypeZero KI32           = VI32 0
kTypeZero KI64           = VI64 0
kTypeZero (KFixed64 sc)  = VFixed64 sc 0
kTypeZero KF64           = VF64 0
kTypeZero (KEnum nm _)   = VEnum nm 0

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

-- | Static half-open iteration range @krgVar in [krgLo, krgHi)@ binding a
-- scoped 'KI32' local variable (used by 'EFold' and @forall@ write ports).
-- Requires @krgLo <= krgHi@; an empty range performs zero iterations.
data KRange = KRange
  { krgVar :: !String
  , krgLo  :: !Int32
  , krgHi  :: !Int32
  } deriving (Eq, Show)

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
  | EMemRead !String !KExpr
    -- ^ @mem[idx]@ (v2): previous-tick contents of a 'KMemDecl'; the 'KI32'
    -- index is total (out of bounds yields 'kmDefault').
  | ERomRead !String !KExpr
    -- ^ @rom[idx]@ (v2): constant 'KRomDecl' lookup (out of bounds yields
    -- 'kroDefault').
  | ELocal !String
    -- ^ Scoped local variable (v2): an enclosing 'EFold' loop variable or
    -- accumulator, or the loop variable of a @forall@ write port.
  | EFold !KRange !String !KType !KExpr !KExpr
    -- ^ @EFold (KRange i lo hi) acc accType initE body@ (v2): evaluates
    -- @acc := initE@, then @acc := body@ for @i = lo .. hi-1@, yielding the
    -- final @acc@. @initE@ cannot see @i@ / @acc@; @body@ sees both.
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

-- | Initial contents of a 'KMemDecl'.
data KMemInit
  = KMemFill !KVal    -- ^ Every element initialised to the same value
  | KMemList ![KVal]  -- ^ Explicit per-element values (length must equal 'kmSize')
  deriving (Eq, Show)

-- | Stateful fixed-size memory @mem name : T[N] = init, default d@ (v2).
-- Part of the kernel state (snapshotted together with the registers).
data KMemDecl = KMemDecl
  { kmName    :: !String
  , kmType    :: !KType     -- ^ Element type
  , kmSize    :: !Int       -- ^ Number of elements @N >= 1@
  , kmInit    :: !KMemInit
  , kmDefault :: !KVal      -- ^ Value returned by out-of-bounds reads
  } deriving (Eq, Show)

-- | Static constant table @rom name : T[N] = [values], default d@ (v2).
-- Not part of the state; @N = length kroValues >= 1@.
data KRomDecl = KRomDecl
  { kroName    :: !String
  , kroType    :: !KType    -- ^ Element type
  , kroValues  :: ![KVal]
  , kroDefault :: !KVal     -- ^ Value returned by out-of-bounds reads
  } deriving (Eq, Show)

-- | Memory write port @write mem[idx] <- val when en@ (v2), optionally
-- replicated by a static @forall i in lo..hi@ range ('kpRange'), in which
-- case 'kpIdx', 'kpVal' and 'kpWhen' may reference @ELocal i@.
--
-- All ports are evaluated against the pre-tick state and committed at the
-- end of the tick in declaration order (@forall@ iterations in ascending
-- @i@); a later write to the same index wins and out-of-bounds writes are
-- dropped.
data KWritePort = KWritePort
  { kpMem   :: !String
  , kpRange :: !(Maybe KRange)
  , kpIdx   :: !KExpr    -- ^ 'KI32' element index
  , kpVal   :: !KExpr    -- ^ Value (memory element type)
  , kpWhen  :: !KExpr    -- ^ 'KBool' write enable
  } deriving (Eq, Show)

-- | Complete self-contained synchronous circuit specification ready for
-- Haskell verification, C99, Rust, and WebAssembly code generation.
--
-- 'ksMems', 'ksRoms' and 'ksWrites' are the Kernel IR v2 extensions; a
-- kernel leaving them empty (and using no v2 expression) is a v1 kernel.
-- Prefer starting from 'emptyKernel' and record update syntax so future
-- fields default sensibly.
data KernelSpec = KernelSpec
  { ksName    :: !String
  , ksEnums   :: ![(String, [String])]
  , ksInputs  :: ![KField]
  , ksRegs    :: ![KRegDecl]
  , ksWires   :: ![KWireDecl]
  , ksOutputs :: ![KOutDecl]
  , ksMems    :: ![KMemDecl]
  , ksRoms    :: ![KRomDecl]
  , ksWrites  :: ![KWritePort]
  } deriving (Eq, Show)

-- | A kernel with the given name and no declarations.
emptyKernel :: String -> KernelSpec
emptyKernel nm = KernelSpec
  { ksName    = nm
  , ksEnums   = []
  , ksInputs  = []
  , ksRegs    = []
  , ksWires   = []
  , ksOutputs = []
  , ksMems    = []
  , ksRoms    = []
  , ksWrites  = []
  }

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
  , teMems   :: !(Map String KType)
  , teRoms   :: !(Map String KType)
  , teLocals :: !(Map String KType)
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

-- | Errors for an ill-formed 'KType' (fixed-point scale out of range,
-- undeclared enum, or constructors not matching the enum declaration).
checkKType :: Map String [String] -> KType -> [String]
checkKType _ (KFixed64 sc)
  | sc >= 1 && sc <= 2147483647 = []
  | otherwise = ["KFixed64 scale must be in [1..2147483647], got " ++ show sc]
checkKType em (KEnum nm ctors) =
  case Map.lookup nm em of
    Nothing -> ["Enum '" ++ nm ++ "' is not declared in ksEnums"]
    Just declCtors
      | declCtors == ctors -> []
      | otherwise -> ["Enum '" ++ nm ++ "' constructors do not match declaration"]
checkKType _ _ = []

mkTypeEnv :: KernelSpec -> Map String KType -> TypeEnv
mkTypeEnv spec locals = TypeEnv
  { teEnums  = Map.fromList (ksEnums spec)
  , teInputs = Map.fromList [ (kfName f, kfType f) | f <- ksInputs spec ]
  , teRegs   = Map.fromList [ (krName r, krType r) | r <- ksRegs spec ]
  , teWires  = Map.fromList [ (kwName w, kwType w) | w <- ksWires spec ]
  , teMems   = Map.fromList [ (kmName m, kmType m) | m <- ksMems spec ]
  , teRoms   = Map.fromList [ (kroName r, kroType r) | r <- ksRoms spec ]
  , teLocals = locals
  }

prefixErr :: String -> Either String a -> Either String a
prefixErr ctx (Left e)  = Left (ctx ++ ": " ++ e)
prefixErr _   (Right x) = Right x

-- | Check a static loop range against the locals already in scope.
checkRangeIn :: Map String KType -> KRange -> Either String ()
checkRangeIn locals (KRange v lo hi) = do
  unless (isValidIdent v) $
    Left ("invalid loop variable identifier '" ++ v ++ "'")
  when (Map.member v locals) $
    Left ("loop variable '" ++ v ++ "' shadows an enclosing local (shadowing is not allowed)")
  when (lo > hi) $
    Left ("range " ++ show lo ++ ".." ++ show hi ++ " is reversed (bounds are half-open [lo, hi) and need lo <= hi)")

-- | Statically infer and verify the 'KType' of a 'KExpr' against a
-- 'KernelSpec' (with no local variables in scope).
typecheckExpr :: KernelSpec -> KExpr -> Either String KType
typecheckExpr spec = typecheckExprWith spec Map.empty

-- | Like 'typecheckExpr' with the given scoped local variables in scope
-- (e.g. @[(\"i\", KI32)]@ for the body of a @forall i@ write port, or the
-- enclosing fold variables when type checking a sub-expression of a fold).
typecheckExprWith :: KernelSpec -> Map String KType -> KExpr -> Either String KType
typecheckExprWith spec locals0 = go (mkTypeEnv spec locals0)
  where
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
    go e (EMemRead nm ix) = do
      elemT <- case Map.lookup nm (teMems e) of
        Just t -> Right t
        Nothing
          | Map.member nm (teRoms e) -> Left ("'" ++ nm ++ "' is a rom, not a mem (use ERomRead / {\"rom\": ...})")
          | otherwise                -> Left ("Unknown mem '" ++ nm ++ "'")
      checkIndex e ("mem '" ++ nm ++ "'") ix
      Right elemT
    go e (ERomRead nm ix) = do
      elemT <- case Map.lookup nm (teRoms e) of
        Just t -> Right t
        Nothing
          | Map.member nm (teMems e) -> Left ("'" ++ nm ++ "' is a mem, not a rom (use EMemRead / {\"mem\": ...})")
          | otherwise                -> Left ("Unknown rom '" ++ nm ++ "'")
      checkIndex e ("rom '" ++ nm ++ "'") ix
      Right elemT
    go e (ELocal nm) =
      case Map.lookup nm (teLocals e) of
        Just t  -> Right t
        Nothing -> Left ("Unbound local '" ++ nm ++ "' (locals exist only inside fold bodies and forall write ports"
                         ++ (if Map.null (teLocals e) then "" else "; in scope: " ++ List.intercalate ", " (Map.keys (teLocals e)))
                         ++ ")")
    go e (EFold rng acc accT ini body) =
      prefixErr ("fold over '" ++ krgVar rng ++ "' with accumulator '" ++ acc ++ "'") $ do
        checkRangeIn (teLocals e) rng
        unless (isValidIdent acc) $
          Left ("invalid accumulator identifier '" ++ acc ++ "'")
        when (acc == krgVar rng) $
          Left "loop variable and accumulator must have distinct names"
        when (Map.member acc (teLocals e)) $
          Left ("accumulator '" ++ acc ++ "' shadows an enclosing local (shadowing is not allowed)")
        case checkKType (teEnums e) accT of
          (err : _) -> Left ("accumulator type: " ++ err)
          []        -> Right ()
        tInit <- prefixErr "init" (go e ini)
        when (tInit /= accT) $
          Left ("init type " ++ show tInit ++ " /= accumulator type " ++ show accT)
        let e' = e { teLocals = Map.insert acc accT (Map.insert (krgVar rng) KI32 (teLocals e)) }
        tBody <- prefixErr "body" (go e' body)
        when (tBody /= accT) $
          Left ("body type " ++ show tBody ++ " /= accumulator type " ++ show accT)
        Right accT

    checkIndex e what ix = do
      t <- prefixErr ("index of " ++ what) (go e ix)
      unless (t == KI32) $
        Left ("index of " ++ what ++ " must be KI32, got " ++ show t)

-- | Direct sub-expressions of an expression node.
exprChildren :: KExpr -> [KExpr]
exprChildren (ELit _)            = []
exprChildren (EIn _)             = []
exprChildren (EReg _)            = []
exprChildren (EVar _)            = []
exprChildren (EUnOp _ x)         = [x]
exprChildren (EBinOp _ x y)      = [x, y]
exprChildren (EIf c t f)         = [c, t, f]
exprChildren (EClamp x l h)      = [x, l, h]
exprChildren (EMemRead _ ix)     = [ix]
exprChildren (ERomRead _ ix)     = [ix]
exprChildren (ELocal _)          = []
exprChildren (EFold _ _ _ i b)   = [i, b]

-- | Names of all wires ('EVar') referenced anywhere inside an expression.
exprWireDeps :: KExpr -> Set String
exprWireDeps (EVar v) = Set.singleton v
exprWireDeps e        = Set.unions (map exprWireDeps (exprChildren e))

-- | Free 'ELocal' references of an expression (variables bound by an inner
-- 'EFold' are excluded).
exprFreeLocals :: KExpr -> Set String
exprFreeLocals (ELocal v) = Set.singleton v
exprFreeLocals (EFold rng acc _ ini body) =
  Set.union (exprFreeLocals ini)
            (Set.delete acc (Set.delete (krgVar rng) (exprFreeLocals body)))
exprFreeLocals e = Set.unions (map exprFreeLocals (exprChildren e))

-- | Names of all memories read ('EMemRead') anywhere inside an expression.
exprMemReads :: KExpr -> Set String
exprMemReads (EMemRead nm ix) = Set.insert nm (exprMemReads ix)
exprMemReads e                = Set.unions (map exprMemReads (exprChildren e))

-- | Does an expression use any Kernel IR v2 construct ('EMemRead',
-- 'ERomRead', 'ELocal', 'EFold')?
exprUsesV2 :: KExpr -> Bool
exprUsesV2 (EMemRead _ _)    = True
exprUsesV2 (ERomRead _ _)    = True
exprUsesV2 (ELocal _)        = True
exprUsesV2 (EFold _ _ _ _ _) = True
exprUsesV2 e                 = any exprUsesV2 (exprChildren e)

-- | Does a kernel use any Kernel IR v2 feature (memories, ROMs, write ports,
-- or v2 expressions)? Kernels for which this is 'False' are v1 kernels and
-- keep their v1 JSON encoding and generated code.
kernelUsesV2 :: KernelSpec -> Bool
kernelUsesV2 spec =
  not (null (ksMems spec) && null (ksRoms spec) && null (ksWrites spec))
    || any exprUsesV2 (map krNext (ksRegs spec) ++ map kwExpr (ksWires spec) ++ map koExpr (ksOutputs spec))

-- | Canonical per-element state footprint in bytes used for the state size
-- cap (and by the WebAssembly layout): 4 for 'KBool' / 'KI32' / 'KEnum',
-- 8 for 'KI64' / 'KFixed64' / 'KF64'.
kTypeStateBytes :: KType -> Int
kTypeStateBytes KBool        = 4
kTypeStateBytes KI32         = 4
kTypeStateBytes (KEnum _ _)  = 4
kTypeStateBytes KI64         = 8
kTypeStateBytes (KFixed64 _) = 8
kTypeStateBytes KF64         = 8

-- | Canonical total state footprint (registers + memories) in bytes, as
-- checked against 'kvoMaxStateBytes'.
kernelStateBytes :: KernelSpec -> Integer
kernelStateBytes spec =
  sum [ toInteger (kTypeStateBytes (krType r)) | r <- ksRegs spec ]
    + sum [ toInteger (kmSize m) * toInteger (kTypeStateBytes (kmType m)) | m <- ksMems spec ]

-- | How a backend should lower each write port (one entry per 'ksWrites'
-- element, in order).
--
-- Commit order is: all memory writes in declaration order, then registers.
-- A @forall@ port can therefore be evaluated /during/ the commit phase
-- (no temporary buffer) when none of its expressions read a memory written
-- by the port itself or by an earlier port; it then still observes exactly
-- the pre-tick state.
data KWriteMode
  = WriteScalar        -- ^ Single port: @(en, idx, val)@ precomputed into scalar temporaries
  | WriteLoopInPlace   -- ^ @forall@ port evaluated in the commit loop itself
  | WriteLoopBuffered  -- ^ @forall@ port precomputed into temporary buffers of length @hi - lo@
  deriving (Eq, Show)

-- | Lowering plan for 'ksWrites' (see 'KWriteMode').
kernelWriteModes :: KernelSpec -> [KWriteMode]
kernelWriteModes spec = go Set.empty (ksWrites spec)
  where
    go _ [] = []
    go written (p : ps) =
      let written' = Set.insert (kpMem p) written
          memReads = Set.unions (map exprMemReads [kpIdx p, kpVal p, kpWhen p])
          mode = case kpRange p of
            Nothing -> WriteScalar
            Just _
              | Set.null (Set.intersection memReads written') -> WriteLoopInPlace
              | otherwise                                  -> WriteLoopBuffered
      in mode : go written' ps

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

-- | Options for 'validateKernelWith'.
newtype KValidateOptions = KValidateOptions
  { kvoMaxStateBytes :: Int
    -- ^ Upper bound on 'kernelStateBytes' (registers + memories, canonical
    -- 4 / 8-byte elements). Default: 64 KiB. Raise it (e.g. to 1 MiB) for
    -- kernels with large memories.
  } deriving (Eq, Show)

-- | Default options: 64 KiB state cap.
defaultValidateOptions :: KValidateOptions
defaultValidateOptions = KValidateOptions { kvoMaxStateBytes = 65536 }

-- | Validate identifiers, uniqueness, enum bounds, fixed-point scales, static
-- expression types, and combinational wire acyclicity, returning a
-- topologically sorted 'KernelSpec'. Uses 'defaultValidateOptions'.
validateKernel :: KernelSpec -> Either [String] KernelSpec
validateKernel = validateKernelWith defaultValidateOptions

-- | 'validateKernel' with explicit 'KValidateOptions'. In addition to the v1
-- checks this validates memories, ROMs and write ports (element types,
-- sizes, initialisers, defaults, 'KI32' indices, scoping and shadowing of
-- locals, static ranges) and the total state size cap.
validateKernelWith :: KValidateOptions -> KernelSpec -> Either [String] KernelSpec
validateKernelWith opts spec =
  let errs0 =
        [ "Invalid kernel name '" ++ ksName spec ++ "'" | not (isValidIdent (ksName spec)) ]
        ++ checkEnums (ksEnums spec)
        ++ checkUnique "input" (map kfName (ksInputs spec))
        ++ checkUnique "register" (map krName (ksRegs spec))
        ++ checkUnique "wire" (map kwName (ksWires spec))
        ++ checkUnique "output" (map koName (ksOutputs spec))
        ++ checkUnique "mem" (map kmName (ksMems spec))
        ++ checkUnique "rom" (map kroName (ksRoms spec))
        ++ [ "Name '" ++ nm ++ "' is declared both as a mem and as a rom"
           | nm <- Set.toList (Set.intersection (Set.fromList (map kmName (ksMems spec)))
                                                (Set.fromList (map kroName (ksRoms spec)))) ]
        ++ [ "Name '" ++ nm ++ "' is declared both as a register and as a mem (both live in the state)"
           | nm <- Set.toList (Set.intersection (Set.fromList (map krName (ksRegs spec)))
                                                (Set.fromList (map kmName (ksMems spec)))) ]
        ++ checkTypesValid
        ++ concatMap checkMem (ksMems spec)
        ++ concatMap checkRom (ksRoms spec)
        ++ concat (zipWith checkPort [0 :: Int ..] (ksWrites spec))
        ++ checkStateCap
      enumMap = Map.fromList (ksEnums spec)
      checkTypesValid =
        concatMap (checkKType enumMap . kfType) (ksInputs spec)
        ++ concatMap (checkKType enumMap . krType) (ksRegs spec)
        ++ concatMap (checkKType enumMap . kwType) (ksWires spec)
        ++ concatMap (checkKType enumMap . koType) (ksOutputs spec)
        ++ concatMap (checkRegInit enumMap) (ksRegs spec)
        ++ concatMap checkWireType (ksWires spec)
        ++ concatMap checkRegNext (ksRegs spec)
        ++ concatMap checkOutType (ksOutputs spec)

      -- Element values of an array declaration (only the first bad one is reported).
      checkElems what elemT vals =
        case [ (k, msg) | (k, v) <- zip [0 :: Int ..] vals, Just msg <- [badElem elemT v] ] of
          []             -> []
          ((k, msg) : _) -> [what ++ " value #" ++ show k ++ " " ++ msg]
      badElem elemT v =
        case kValType enumMap v of
          Left e -> Just ("is invalid: " ++ e)
          Right t
            | t == elemT -> Nothing
            | otherwise  -> Just ("has type " ++ show t ++ ", expected element type " ++ show elemT)

      checkMem m =
        let pre = "Mem '" ++ kmName m ++ "'"
            elemT = kmType m
            typeErrs = [ pre ++ " element type: " ++ e | e <- checkKType enumMap elemT ]
        in typeErrs
           ++ [ pre ++ " size must be >= 1, got " ++ show (kmSize m) | kmSize m < 1 ]
           ++ [ pre ++ " size " ++ show (kmSize m) ++ " exceeds the maximum 2147483647" | kmSize m > 2147483647 ]
           ++ (if not (null typeErrs) then [] else
                 (case kmInit m of
                    KMemFill v  -> checkElems (pre ++ " init fill") elemT [v]
                    KMemList vs
                      | length vs /= kmSize m ->
                          [pre ++ " init list has " ++ show (length vs) ++ " values but the mem size is " ++ show (kmSize m)]
                      | otherwise -> checkElems (pre ++ " init list") elemT vs)
                 ++ checkElems (pre ++ " default") elemT [kmDefault m])

      checkRom r =
        let pre = "Rom '" ++ kroName r ++ "'"
            elemT = kroType r
            typeErrs = [ pre ++ " element type: " ++ e | e <- checkKType enumMap elemT ]
            n = length (kroValues r)
        in typeErrs
           ++ [ pre ++ " must have at least one value" | n < 1 ]
           ++ [ pre ++ " has " ++ show n ++ " values, exceeding the maximum 2147483647" | n > 2147483647 ]
           ++ (if not (null typeErrs) then [] else
                 checkElems (pre ++ " values") elemT (kroValues r)
                 ++ checkElems (pre ++ " default") elemT [kroDefault r])

      memTypes = Map.fromList [ (kmName m, kmType m) | m <- ksMems spec ]
      romNames = Set.fromList (map kroName (ksRoms spec))

      checkPort k p =
        let desc = case kpRange p of
              Nothing                 -> "write " ++ kpMem p ++ "[..]"
              Just (KRange v lo hi)   -> "forall " ++ v ++ " in " ++ show lo ++ ".." ++ show hi ++ ": write " ++ kpMem p ++ "[..]"
            pre = "Write port #" ++ show k ++ " (" ++ desc ++ ")"
            memErrs = case Map.lookup (kpMem p) memTypes of
              Just _ -> []
              Nothing
                | Set.member (kpMem p) romNames -> [pre ++ ": cannot write to rom '" ++ kpMem p ++ "' (roms are read-only)"]
                | otherwise                     -> [pre ++ ": unknown mem '" ++ kpMem p ++ "'"]
            rangeErrs = case kpRange p of
              Nothing  -> []
              Just rng -> either (\e -> [pre ++ ": " ++ e]) (const []) (checkRangeIn Map.empty rng)
            locals = case kpRange p of
              Nothing  -> Map.empty
              Just rng -> Map.singleton (krgVar rng) KI32
            exprErr what expected ex =
              case typecheckExprWith spec locals ex of
                Left e -> [pre ++ " " ++ what ++ ": " ++ e]
                Right t
                  | Just t == expected || expected == Nothing -> []
                  | otherwise -> [pre ++ " " ++ what ++ " has type " ++ show t ++ ", expected " ++ maybe "?" show expected]
        in memErrs ++ rangeErrs
           ++ exprErr "index" (Just KI32) (kpIdx p)
           ++ exprErr "value" (Map.lookup (kpMem p) memTypes) (kpVal p)
           ++ exprErr "enable (when)" (Just KBool) (kpWhen p)

      checkStateCap =
        let total = kernelStateBytes spec
            cap   = kvoMaxStateBytes opts
            regB  = sum [ toInteger (kTypeStateBytes (krType r)) | r <- ksRegs spec ]
            memB  = [ kmName m ++ "=" ++ show (toInteger (kmSize m) * toInteger (kTypeStateBytes (kmType m)))
                    | m <- ksMems spec ]
        in [ "Kernel state is " ++ show total ++ " bytes (registers: " ++ show regB
             ++ (if null memB then "" else "; mems: " ++ List.intercalate ", " memB)
             ++ "), exceeding the cap of " ++ show cap
             ++ " bytes; raise kvoMaxStateBytes via validateKernelWith"
           | total > toInteger cap ]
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
-- prefixing internal registers, wires, memories and ROMs to avoid collisions
-- (fold / @forall@ locals are lexically scoped and need no renaming).
composeKernels
  :: String             -- ^ Composite kernel name
  -> KernelSpec         -- ^ Upstream kernel
  -> KernelSpec         -- ^ Downstream kernel
  -> [(String, String)] -- ^ Wiring pairs @(upOutputName, downInputName)@
  -> Either [String] KernelSpec
composeKernels = composeKernelsWith defaultValidateOptions

-- | 'composeKernels' with explicit 'KValidateOptions' (applied to both
-- inputs and to the composite, e.g. to raise the state size cap).
composeKernelsWith
  :: KValidateOptions
  -> String
  -> KernelSpec
  -> KernelSpec
  -> [(String, String)]
  -> Either [String] KernelSpec
composeKernelsWith opts newName k1 k2 wiring = do
  v1 <- validateKernelWith opts k1
  v2 <- validateKernelWith opts k2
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
          -- Prefix registers/wires/mems/roms of k1 & k2; keep exposed inputs/outputs clean
          rew1 = rewriteExpr Right p1
          rew2 = rewriteExpr (\inNm -> if Set.member inNm wiredDownIns then Left (bridgeName inNm) else Right inNm) p2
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
          mems1  = [ m { kmName = p1 (kmName m) } | m <- ksMems v1 ]
          mems2  = [ m { kmName = p2 (kmName m) } | m <- ksMems v2 ]
          roms1  = [ r { kroName = p1 (kroName r) } | r <- ksRoms v1 ]
          roms2  = [ r { kroName = p2 (kroName r) } | r <- ksRoms v2 ]
          writes1 = map (rewritePort p1 rew1) (ksWrites v1)
          writes2 = map (rewritePort p2 rew2) (ksWrites v2)
          unwiredDownIns = [ f | f <- ksInputs v2, not (Set.member (kfName f) wiredDownIns) ]
          mergedEnums = List.nubBy (\a b -> fst a == fst b) (ksEnums v1 ++ ksEnums v2)
      in validateKernelWith opts KernelSpec
           { ksName    = newName
           , ksEnums   = mergedEnums
           , ksInputs  = ksInputs v1 ++ unwiredDownIns
           , ksRegs    = regs1 ++ regs2
           , ksWires   = wires1 ++ bridgeWires ++ wires2
           , ksOutputs = outs2
           , ksMems    = mems1 ++ mems2
           , ksRoms    = roms1 ++ roms2
           , ksWrites  = writes1 ++ writes2
           }
  where
    rewriteExpr :: (String -> Either String String) -> (String -> String) -> KExpr -> KExpr
    rewriteExpr fIn pfx = go
      where
        go e@(ELit _)       = e
        go (EIn nm)         = case fIn nm of Left w -> EVar w; Right i -> EIn i
        go (EReg nm)        = EReg (pfx nm)
        go (EVar nm)        = EVar (pfx nm)
        go (EUnOp op x)     = EUnOp op (go x)
        go (EBinOp o x y)   = EBinOp o (go x) (go y)
        go (EIf c t f)      = EIf (go c) (go t) (go f)
        go (EClamp x l h)   = EClamp (go x) (go l) (go h)
        go (EMemRead nm ix) = EMemRead (pfx nm) (go ix)
        go (ERomRead nm ix) = ERomRead (pfx nm) (go ix)
        go e@(ELocal _)     = e  -- lexically scoped: never renamed
        go (EFold rng acc t ini body) = EFold rng acc t (go ini) (go body)

    rewritePort pfx rew p = p
      { kpMem  = pfx (kpMem p)
      , kpIdx  = rew (kpIdx p)
      , kpVal  = rew (kpVal p)
      , kpWhen = rew (kpWhen p)
      }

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

-- | Complete runtime state of a kernel: committed registers plus the
-- contents of every memory ('KMemDecl'). ROMs are constant and therefore
-- not part of the state.
--
-- JSON snapshot format: a kernel without memories serialises to exactly
-- the v1 register map @{regName: KVal}@. With memories the snapshot is
-- @{\"$regs\": {regName: KVal}, \"$mems\": {memName: typedArray}}@ where a
-- typed array is @{\"t\":\"i32\",\"v\":[..]}@, @{\"t\":\"i64\",\"v\":[..]}@,
-- @{\"t\":\"bool\",\"v\":[..]}@, @{\"t\":\"fixed64\",\"s\":scale,\"v\":[..]}@,
-- @{\"t\":\"enum\",\"e\":enumName,\"v\":[tags]}@ or
-- @{\"t\":\"f64\",\"bits\":[\"<16 hex digits>\", ..]}@ (IEEE-754 bit patterns,
-- so NaN payloads and @-0.0@ survive).
data KState = KState
  { kstRegs :: !(Map String KVal)
  , kstMems :: !(Map String (V.Vector KVal))
  } deriving (Eq, Show)

-- | Bit-exact equality for 'KState' using 'kValBitEq' on every register and
-- every memory element (so @-0.0@ vs @+0.0@ is distinguished and two @NaN@s
-- compare equal).
kStateBitEq :: KState -> KState -> Bool
kStateBitEq a b =
  Map.keys (kstRegs a) == Map.keys (kstRegs b)
    && and (Map.elems (Map.intersectionWith kValBitEq (kstRegs a) (kstRegs b)))
    && Map.keys (kstMems a) == Map.keys (kstMems b)
    && and (Map.elems (Map.intersectionWith vecEq (kstMems a) (kstMems b)))
  where
    vecEq xs ys = V.length xs == V.length ys && V.and (V.zipWith kValBitEq xs ys)

instance ToJSON KState where
  toJSON st
    | Map.null (kstMems st) = toJSON (kstRegs st)
    | otherwise = Aeson.object
        [ Key.fromString "$regs" .= kstRegs st
        , Key.fromString "$mems" .= Aeson.object
            [ Key.fromString nm .= memArrayToJSON vs | (nm, vs) <- Map.toList (kstMems st) ]
        ]

instance FromJSON KState where
  parseJSON v@(Aeson.Object obj)
    | Just memsV <- KM.lookup (Key.fromString "$mems") obj = do
        regs <- maybe (pure Map.empty) parseJSON (KM.lookup (Key.fromString "$regs") obj)
        memsObj <- Aeson.withObject "KState $mems" pure memsV
        mems <- forM (KM.toList memsObj) $ \(k, arr) -> do
          vs <- memArrayFromJSON arr
          pure (Key.toString k, vs)
        pure (KState regs (Map.fromList mems))
    | otherwise = (\regs -> KState regs Map.empty) <$> parseJSON v
  parseJSON other = (\regs -> KState regs Map.empty) <$> parseJSON other

memArrayToJSON :: V.Vector KVal -> Aeson.Value
memArrayToJSON vs = case V.toList vs of
  (VBool _ : _)       -> tagged "bool"  [ Key.fromString "v" .= [ b | VBool b <- V.toList vs ] ]
  (VI32 _ : _)        -> tagged "i32"   [ Key.fromString "v" .= [ n | VI32 n <- V.toList vs ] ]
  (VI64 _ : _)        -> tagged "i64"   [ Key.fromString "v" .= [ n | VI64 n <- V.toList vs ] ]
  (VFixed64 sc _ : _) -> tagged "fixed64" [ Key.fromString "s" .= sc, Key.fromString "v" .= [ n | VFixed64 _ n <- V.toList vs ] ]
  (VF64 _ : _)        -> tagged "f64"   [ Key.fromString "bits" .= [ hex16 (castDoubleToWord64 d) | VF64 d <- V.toList vs ] ]
  (VEnum nm _ : _)    -> tagged "enum"  [ Key.fromString "e" .= nm, Key.fromString "v" .= [ t | VEnum _ t <- V.toList vs ] ]
  []                  -> toJSON (V.toList vs)
  where
    tagged :: String -> [(Key.Key, Aeson.Value)] -> Aeson.Value
    tagged t kvs = Aeson.object ((Key.fromString "t", toJSON t) : kvs)
    hex16 w = let s = showHex w "" in replicate (16 - length s) '0' ++ s

memArrayFromJSON :: Aeson.Value -> AesonT.Parser (V.Vector KVal)
memArrayFromJSON = Aeson.withObject "typed mem array" $ \obj -> do
  t <- obj .: Key.fromString "t"
  case (t :: String) of
    "bool"    -> V.fromList . map VBool <$> obj .: Key.fromString "v"
    "i32"     -> V.fromList . map VI32 <$> obj .: Key.fromString "v"
    "i64"     -> V.fromList . map VI64 <$> obj .: Key.fromString "v"
    "fixed64" -> do
      sc <- obj .: Key.fromString "s"
      V.fromList . map (VFixed64 sc) <$> obj .: Key.fromString "v"
    "enum"    -> do
      nm <- obj .: Key.fromString "e"
      V.fromList . map (VEnum nm) <$> obj .: Key.fromString "v"
    "f64"     -> do
      hs <- obj .: Key.fromString "bits"
      V.fromList <$> mapM parseBits (hs :: [T.Text])
    other     -> fail ("Unknown typed mem array tag: " ++ other)
  where
    parseBits h = case readHex (T.unpack h) of
      [(w, "")] | T.length h == 16 -> pure (VF64 (castWord64ToDouble w))
      _ -> fail ("Invalid f64 bit pattern (expected 16 hex digits): " ++ T.unpack h)

-- | Read-only evaluation context of one tick.
data EvalCtx = EvalCtx
  { ecInputs :: !(Map String KVal)
  , ecRegs   :: !(Map String KVal)
  , ecWires  :: !(Map String KVal)
  , ecMems   :: !(Map String (V.Vector KVal, KVal))  -- ^ contents, default
  , ecRoms   :: !(Map String (V.Vector KVal, KVal))  -- ^ values, default
  }

-- | Total array read: out-of-bounds indices yield the default.
readArr :: (V.Vector KVal, KVal) -> Int32 -> KVal
readArr (vs, d) i
  | i < 0 || fromIntegral i >= V.length vs = d
  | otherwise = V.unsafeIndex vs (fromIntegral i)

evalExpr :: EvalCtx -> Map String KVal -> KExpr -> Either String KVal
evalExpr ctx = go
  where
    go _ (ELit v)  = Right v
    go _ (EIn nm)  = maybe (Left ("Missing runtime input '" ++ nm ++ "'")) Right (Map.lookup nm (ecInputs ctx))
    go _ (EReg nm) = maybe (Left ("Missing runtime register '" ++ nm ++ "'")) Right (Map.lookup nm (ecRegs ctx))
    go _ (EVar nm) = maybe (Left ("Missing runtime wire '" ++ nm ++ "'")) Right (Map.lookup nm (ecWires ctx))
    go ls (EUnOp op x) = go ls x >>= evalUnOp op
    go ls (EBinOp op x y) = do
      vx <- go ls x
      vy <- go ls y
      evalBinOp op vx vy
    go ls (EIf c t f) = do
      vc <- go ls c
      case vc of
        VBool True  -> go ls t
        VBool False -> go ls f
        other       -> Left ("EIf expected VBool, got " ++ show other)
    go ls (EClamp x lo hi) = do
      vx  <- go ls x
      vlo <- go ls lo
      vhi <- go ls hi
      m1  <- evalBinOp OpMax vx vlo
      evalBinOp OpMin m1 vhi
    go ls (EMemRead nm ix) = arrRead "mem" (ecMems ctx) nm ls ix
    go ls (ERomRead nm ix) = arrRead "rom" (ecRoms ctx) nm ls ix
    go ls (ELocal nm) = maybe (Left ("Unbound local '" ++ nm ++ "'")) Right (Map.lookup nm ls)
    go ls (EFold (KRange v lo hi) acc _ ini body) = do
      a0 <- go ls ini
      let loop !i !a
            | i >= hi   = Right a
            | otherwise = do
                a' <- go (Map.insert acc a (Map.insert v (VI32 i) ls)) body
                loop (i + 1) a'
      loop lo a0

    arrRead what tbl nm ls ix = do
      vi <- go ls ix
      arr <- maybe (Left ("Missing runtime " ++ what ++ " '" ++ nm ++ "'")) Right (Map.lookup nm tbl)
      case vi of
        VI32 i -> Right (readArr arr i)
        other  -> Left (what ++ " '" ++ nm ++ "' index expected VI32, got " ++ show other)

-- | Initial state (register inits and memory initialisers) of a 'KernelSpec'.
kernelInitState :: KernelSpec -> KState
kernelInitState spec = KState
  { kstRegs = Map.fromList [ (krName r, krInit r) | r <- ksRegs spec ]
  , kstMems = Map.fromList [ (kmName m, memInitVector m) | m <- ksMems spec ]
  }

memInitVector :: KMemDecl -> V.Vector KVal
memInitVector m = case kmInit m of
  KMemFill v  -> V.replicate (kmSize m) v
  KMemList vs -> V.fromListN (kmSize m) vs

-- | Execute one canonical two-phase synchronous tick on a validated 'KernelSpec'.
--
-- Wires, outputs, next-register values and every write port's
-- @(en, idx, val)@ are evaluated against the previous state; the enabled
-- in-bounds writes are then applied in declaration order (later writes to
-- the same index win) together with the register commit.
evalKernelStep
  :: KernelSpec
  -> KState          -- ^ Previous state
  -> Map String KVal -- ^ Current tick inputs
  -> Either String (KState, Map String KVal) -- ^ @(nextState, outputs)@
evalKernelStep spec = step
  where
    romTbl = Map.fromList [ (kroName r, (V.fromList (kroValues r), kroDefault r)) | r <- ksRoms spec ]
    memDefaults = Map.fromList [ (kmName m, kmDefault m) | m <- ksMems spec ]

    step prev inputs = do
      let ctx0 = EvalCtx
            { ecInputs = inputs
            , ecRegs   = kstRegs prev
            , ecWires  = Map.empty
            , ecMems   = Map.intersectionWith (,) (kstMems prev) memDefaults
            , ecRoms   = romTbl
            }
      -- Phase 1: evaluate acyclic wires in topological order
      wireVals <- foldM (evalWire ctx0) Map.empty (ksWires spec)
      let ctx = ctx0 { ecWires = wireVals }
          ev  = evalExpr ctx Map.empty
      -- Phase 2a: compute outputs from inputs, prevRegs, and wires
      outs <- foldM (\acc o -> (\v -> Map.insert (koName o) v acc) <$> ev (koExpr o)) Map.empty (ksOutputs spec)
      -- Phase 2b: compute next register values synchronously from inputs, prevRegs, and wires
      nextRegs <- foldM (\acc r -> (\v -> Map.insert (krName r) v acc) <$> ev (krNext r)) Map.empty (ksRegs spec)
      -- Phase 2c: evaluate all write ports against the pre-tick state
      writes <- concat <$> mapM (portWrites ctx) (ksWrites spec)
      -- Phase 3: commit memory writes (declaration order, later wins) and registers
      let perMemRev = Map.fromListWith (++) [ (m, [(i, v)]) | (m, i, v) <- writes ]
          mems' = Map.mapWithKey
                    (\nm vs -> case Map.lookup nm perMemRev of
                                 Nothing -> vs
                                 Just ws -> vs V.// reverse ws)
                    (kstMems prev)
      Right (KState nextRegs mems', outs)

    evalWire ctx acc w = do
      v <- evalExpr ctx { ecWires = acc } Map.empty (kwExpr w)
      Right (Map.insert (kwName w) v acc)

    portWrites ctx p = case kpRange p of
      Nothing -> maybe [] pure <$> onePort ctx Map.empty p
      Just (KRange v lo hi) ->
        fmap concat . mapM (\i -> maybe [] pure <$> onePort ctx (Map.singleton v (VI32 (fromIntegral i))) p)
          $ [toInteger lo .. toInteger hi - 1]

    onePort ctx ls p = do
      en <- evalExpr ctx ls (kpWhen p)
      case en of
        VBool False -> Right Nothing
        VBool True  -> do
          vi  <- evalExpr ctx ls (kpIdx p)
          val <- evalExpr ctx ls (kpVal p)
          case (vi, V.length . fst <$> Map.lookup (kpMem p) (ecMems ctx)) of
            (VI32 i, Just n)
              | i >= 0 && toInteger i < toInteger n -> Right (Just (kpMem p, fromIntegral i :: Int, val))
              | otherwise -> Right Nothing
            (VI32 _, Nothing) -> Left ("Missing runtime mem '" ++ kpMem p ++ "'")
            (other, _) -> Left ("write port index expected VI32, got " ++ show other)
        other -> Left ("write port enable expected VBool, got " ++ show other)

-- | Execute a stream of input maps on a validated 'KernelSpec', returning the
-- final state and all tick outputs.
evalKernelStream
  :: KernelSpec
  -> [Map String KVal]
  -> Either [String] (KState, [Map String KVal])
evalKernelStream = evalKernelStreamWith defaultValidateOptions

-- | 'evalKernelStream' validating with explicit 'KValidateOptions'.
evalKernelStreamWith
  :: KValidateOptions
  -> KernelSpec
  -> [Map String KVal]
  -> Either [String] (KState, [Map String KVal])
evalKernelStreamWith opts rawSpec inputs = do
  spec <- validateKernelWith opts rawSpec
  let st0 = kernelInitState spec
      stepF = evalKernelStep spec
  case go stepF st0 inputs [] of
    Left err  -> Left [err]
    Right res -> Right res
  where
    go _ !st [] acc = Right (st, reverse acc)
    go stepF !st (x : xs) acc =
      case stepF st x of
        Left err       -> Left err
        Right (st', y) -> go stepF st' xs (y : acc)

-- | Lower a validated 'KernelSpec' directly into an explicit-state 'PSM'
-- (bridging into "AFSM.Para", "AFSM.Verify", "AFSM.Rollback", etc.).
kernelToPSM
  :: KernelSpec
  -> Either [String] (PSM Identity KState (Map String KVal) (Map String KVal))
kernelToPSM = kernelToPSMWith defaultValidateOptions

-- | 'kernelToPSM' validating with explicit 'KValidateOptions'.
kernelToPSMWith
  :: KValidateOptions
  -> KernelSpec
  -> Either [String] (PSM Identity KState (Map String KVal) (Map String KVal))
kernelToPSMWith opts rawSpec = do
  spec <- validateKernelWith opts rawSpec
  let stepF = evalKernelStep spec
  Right $ mkPSM
    (\st inpMap ->
      case stepF st inpMap of
        Left err  -> error ("AFSM.Kernel runtime error in '" ++ ksName spec ++ "': " ++ err)
        Right res -> pure res)
    (kernelInitState spec)

-- | Lower a validated 'KernelSpec' directly into a JSON-snapshottable
-- 'SnapCircuit' (immediately unlocking "AFSM.Verify", "AFSM.Trace",
-- "AFSM.Debug.HTML", "AFSM.Migrate", "AFSM.Durable", and
-- "AFSM.Circuit.Concurrent"). Snapshots include memory contents (see
-- 'KState' for the JSON format).
kernelToSnapCircuit
  :: KernelSpec
  -> Either [String] (SnapCircuit Identity (Map String KVal) (Map String KVal))
kernelToSnapCircuit = kernelToSnapCircuitWith defaultValidateOptions

-- | 'kernelToSnapCircuit' validating with explicit 'KValidateOptions'.
kernelToSnapCircuitWith
  :: KValidateOptions
  -> KernelSpec
  -> Either [String] (SnapCircuit Identity (Map String KVal) (Map String KVal))
kernelToSnapCircuitWith opts rawSpec = do
  psm <- kernelToPSMWith opts rawSpec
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

-- | @kMem m idx@: previous-tick contents of memory @m@ at a 'KI32' index
-- (out-of-bounds reads yield the memory's default).
kMem :: String -> KExpr -> KExpr
kMem = EMemRead

-- | @kRom r idx@: constant ROM lookup (out-of-bounds reads yield the ROM's default).
kRom :: String -> KExpr -> KExpr
kRom = ERomRead

-- | Reference to a scoped local (fold variable / accumulator or @forall@ variable).
kLocal :: String -> KExpr
kLocal = ELocal

-- | @kFold i lo hi acc ty initE body@: @fold i in lo..hi with acc : ty = initE : body@.
kFold :: String -> Int32 -> Int32 -> String -> KType -> KExpr -> KExpr -> KExpr
kFold v lo hi acc ty = EFold (KRange v lo hi) acc ty

-- | @kWrite m idx val en@: write port @write m[idx] <- val when en@.
kWrite :: String -> KExpr -> KExpr -> KExpr -> KWritePort
kWrite m idx val en = KWritePort { kpMem = m, kpRange = Nothing, kpIdx = idx, kpVal = val, kpWhen = en }

-- | @kForallWrite i lo hi m idx val en@:
-- @forall i in lo..hi: write m[idx] <- val when en@ (@idx@, @val@ and @en@
-- may reference @kLocal i@).
kForallWrite :: String -> Int32 -> Int32 -> String -> KExpr -> KExpr -> KExpr -> KWritePort
kForallWrite v lo hi m idx val en =
  KWritePort { kpMem = m, kpRange = Just (KRange v lo hi), kpIdx = idx, kpVal = val, kpWhen = en }
