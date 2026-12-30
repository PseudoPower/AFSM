{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Codegen.Wasm
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Zero-external-toolchain WebAssembly 1.0 binary compiler, readable WAT
-- emitter, and TypeScript / ES-module wrapper generator for 'KernelSpec'.
--
-- === Generated Artifacts ('WasmOutput')
--
-- * 'woWasmBytes': Directly executable WebAssembly 1.0 @.wasm@ binary module
--   encoded in pure Haskell (requires no @emcc@, @wasm-pack@, or @wat2wasm@).
-- * 'woWatText': Matching human-readable WebAssembly Text (@.wat@) listing.
-- * 'woTsDecl': TypeScript @.d.ts@ type declarations (using @bigint@ for
--   exact 64-bit 'KI64'/'KFixed64' fields with zero IEEE-754 precision loss).
-- * 'woJsWrapper': Zero-dependency ES module wrapper with @DataView@ linear
--   memory marshaling and O(1) @snapshot()@ / @restore()@ byte-array rollback.
--
-- === Exported Wasm ABI
--
-- * @memory@: Linear memory storing contiguous aligned @[State | Input | Output]@
-- * @init()@: Initialize the state region to 'krInit' values
-- * @step()@: Execute one atomic two-phase synchronous tick
-- * @state_ptr() -> i32@, @state_bytes() -> i32@
-- * @in_ptr() -> i32@, @out_ptr() -> i32@
-----------------------------------------------------------------------------

module AFSM.Codegen.Wasm
  ( WasmFieldLayout(..)
  , WasmLayout(..)
  , WasmOutput(..)
  , computeWasmLayout
  , emitWasm
  ) where

import Data.Bits (Bits(..))
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.Int (Int32, Int64)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word8, Word32, Word64)
import GHC.Float (castDoubleToWord64)
import Numeric (showHex)

import AFSM.Kernel

--------------------------------------------------------------------------------
-- Public Types & Linear Memory Layout
--------------------------------------------------------------------------------

-- | Byte offset and size of a single scalar field inside Wasm linear memory.
data WasmFieldLayout = WasmFieldLayout
  { wfName   :: !String
  , wfType   :: !KType
  , wfOffset :: !Int
  , wfSize   :: !Int
  } deriving (Eq, Show)

-- | Deterministic 8-byte-aligned linear memory layout @[State | Input | Output]@.
data WasmLayout = WasmLayout
  { wlStateFields :: ![WasmFieldLayout]
  , wlInFields    :: ![WasmFieldLayout]
  , wlOutFields   :: ![WasmFieldLayout]
  , wlStateOffset :: !Int
  , wlStateBytes  :: !Int
  , wlInOffset    :: !Int
  , wlInBytes     :: !Int
  , wlOutOffset   :: !Int
  , wlOutBytes    :: !Int
  , wlMemoryPages :: !Int
  } deriving (Eq, Show)

-- | Complete WebAssembly + TypeScript/JavaScript code generation output.
data WasmOutput = WasmOutput
  { woWasmBytes :: !BL.ByteString
  , woWatText   :: !String
  , woTsDecl    :: !String
  , woJsWrapper :: !String
  , woLayout    :: !WasmLayout
  } deriving (Eq, Show)

kTypeByteSize :: KType -> Int
kTypeByteSize KBool        = 4
kTypeByteSize KI32         = 4
kTypeByteSize (KEnum _ _)  = 4
kTypeByteSize KI64         = 8
kTypeByteSize (KFixed64 _) = 8
kTypeByteSize KF64         = 8

alignUp :: Int -> Int -> Int
alignUp align n =
  let rem' = n `mod` align
  in if rem' == 0 then n else n + (align - rem')

layoutFields :: [(String, KType)] -> ([WasmFieldLayout], Int)
layoutFields = go 0 []
  where
    go !off acc [] = (reverse acc, alignUp 8 off)
    go !off acc ((nm, ty) : rest) =
      let sz   = kTypeByteSize ty
          off' = alignUp sz off
          fld  = WasmFieldLayout nm ty off' sz
      in go (off' + sz) (fld : acc) rest

-- | Compute the deterministic linear memory layout for a 'KernelSpec'.
computeWasmLayout :: KernelSpec -> WasmLayout
computeWasmLayout spec =
  let (stFields, stBytes)   = layoutFields [ (krName r, krType r) | r <- ksRegs spec ]
      (inFields, inBytes)   = layoutFields [ (kfName f, kfType f) | f <- ksInputs spec ]
      (outFields, outBytes) = layoutFields [ (koName o, koType o) | o <- ksOutputs spec ]
      stOff  = 0
      inOff  = stOff + stBytes
      outOff = inOff + inBytes
      total  = outOff + outBytes
      pages  = max 1 ((total + 65535) `div` 65536)
  in WasmLayout
       { wlStateFields = stFields
       , wlInFields    = inFields
       , wlOutFields   = outFields
       , wlStateOffset = stOff
       , wlStateBytes  = stBytes
       , wlInOffset    = inOff
       , wlInBytes     = inBytes
       , wlOutOffset   = outOff
       , wlOutBytes    = outBytes
       , wlMemoryPages = pages
       }

--------------------------------------------------------------------------------
-- Internal Structured Wasm 1.0 IR (Shared by Binary Encoder & WAT Printer)
--------------------------------------------------------------------------------

data WValType = WI32 | WI64 | WF64
  deriving (Eq, Ord, Show)

data WBlockType = BVoid | BVal !WValType
  deriving (Eq, Show)

data WFuncSig = WFuncSig ![WValType] ![WValType]
  deriving (Eq, Ord, Show)

data WInstr
  = WIf !WBlockType ![WInstr] ![WInstr]
  | WReturn
  | WCall !Int
  | WSelect
  | WLocalGet !Int
  | WLocalSet !Int
  | WI32Load !Int
  | WI64Load !Int
  | WF64Load !Int
  | WI32Store !Int
  | WI64Store !Int
  | WF64Store !Int
  | WI32Const !Int32
  | WI64Const !Int64
  | WF64Const !Double
  | WI32Eqz | WI32Eq | WI32Ne | WI32LtS | WI32GtS | WI32LeS | WI32GeS
  | WI64Eqz | WI64Eq | WI64Ne | WI64LtS | WI64LtU | WI64GtS | WI64GtU | WI64LeS | WI64GeS | WI64GeU
  | WF64Eq | WF64Ne | WF64Lt | WF64Gt | WF64Le | WF64Ge
  | WI32Add | WI32Sub | WI32Mul | WI32DivS | WI32RemS | WI32And | WI32Or | WI32Xor | WI32Shl | WI32ShrS | WI32ShrU
  | WI64Add | WI64Sub | WI64Mul | WI64DivS | WI64DivU | WI64RemS | WI64RemU | WI64And | WI64Or | WI64Xor | WI64Shl | WI64ShrS | WI64ShrU
  | WF64Abs | WF64Neg | WF64Add | WF64Sub | WF64Mul | WF64Div
  | WI32WrapI64
  | WI64ExtendI32S
  | WF64ConvertI64S
  deriving (Eq, Show)

data WFuncDef = WFuncDef
  { wfFuncName   :: !String
  , wfExportName :: !(Maybe String)
  , wfSig        :: !WFuncSig
  , wfLocals     :: ![WValType]
  , wfBody       :: ![WInstr]
  } deriving (Eq, Show)

-- Fixed function indices for runtime helpers
fnI32AddSat, fnI32SubSat, fnI32MulSat, fnI32NegSat, fnI32AbsSat :: Int
fnI32SafeQuot, fnI32SafeRem :: Int
fnI64AddSat, fnI64SubSat, fnI64NegSat, fnI64AbsSat :: Int
fnI64SafeQuot, fnI64SafeRem :: Int
fnU64AddCap, fnU64MulCap, fnI64MulSat, fnFixedMulSat :: Int
fnI32Min, fnI32Max, fnI64Min, fnI64Max, fnF64Min, fnF64Max :: Int

fnI32AddSat   = 0
fnI32SubSat   = 1
fnI32MulSat   = 2
fnI32NegSat   = 3
fnI32AbsSat   = 4
fnI32SafeQuot = 5
fnI32SafeRem  = 6
fnI64AddSat   = 7
fnI64SubSat   = 8
fnI64NegSat   = 9
fnI64AbsSat   = 10
fnI64SafeQuot = 11
fnI64SafeRem  = 12
fnU64AddCap   = 13
fnU64MulCap   = 14
fnI64MulSat   = 15
fnFixedMulSat = 16
fnI32Min      = 17
fnI32Max      = 18
fnI64Min      = 19
fnI64Max      = 20
fnF64Min      = 21
fnF64Max      = 22

kTypeToWVal :: KType -> WValType
kTypeToWVal KBool        = WI32
kTypeToWVal KI32         = WI32
kTypeToWVal (KEnum _ _)  = WI32
kTypeToWVal KI64         = WI64
kTypeToWVal (KFixed64 _) = WI64
kTypeToWVal KF64         = WF64

--------------------------------------------------------------------------------
-- Top-Level Entrypoint
--------------------------------------------------------------------------------

-- | Validate and compile a 'KernelSpec' into a WebAssembly 1.0 binary, WAT
-- listing, TypeScript declaration file, and zero-dependency ES-module wrapper.
emitWasm :: KernelSpec -> Either [String] WasmOutput
emitWasm rawSpec = do
  spec <- validateKernel rawSpec
  let layout   = computeWasmLayout spec
      initFunc = buildInitFunc spec layout
  stepFunc <- buildStepFunc spec layout
  let ptrFuncs =
        [ WFuncDef "state_ptr"   (Just "state_ptr")   (WFuncSig [] [WI32]) [] [WI32Const (fromIntegral (wlStateOffset layout))]
        , WFuncDef "state_bytes" (Just "state_bytes") (WFuncSig [] [WI32]) [] [WI32Const (fromIntegral (wlStateBytes layout))]
        , WFuncDef "in_ptr"      (Just "in_ptr")      (WFuncSig [] [WI32]) [] [WI32Const (fromIntegral (wlInOffset layout))]
        , WFuncDef "out_ptr"     (Just "out_ptr")     (WFuncSig [] [WI32]) [] [WI32Const (fromIntegral (wlOutOffset layout))]
        ]
      allFuncs = runtimeHelperFuncs ++ [initFunc, stepFunc] ++ ptrFuncs
      wasmBytes = encodeWasmModule (wlMemoryPages layout) allFuncs
      watText   = renderWatModule (wlMemoryPages layout) allFuncs
      tsDecl    = renderTsDecl spec
      jsWrap    = renderJsWrapper spec layout
  Right WasmOutput
    { woWasmBytes = wasmBytes
    , woWatText   = watText
    , woTsDecl    = tsDecl
    , woJsWrapper = jsWrap
    , woLayout    = layout
    }

--------------------------------------------------------------------------------
-- Kernel Compilation to Wasm Instructions
--------------------------------------------------------------------------------

buildInitFunc :: KernelSpec -> WasmLayout -> WFuncDef
buildInitFunc spec layout =
  let stOffMap = Map.fromList [ (wfName f, wfOffset f) | f <- wlStateFields layout ]
      body = concat
        [ case Map.lookup (krName r) stOffMap of
            Nothing  -> []
            Just off ->
              [ WI32Const (fromIntegral (wlStateOffset layout + off)) ]
              ++ emitLit (krInit r)
              ++ [ storeInstr (krType r) ]
        | r <- ksRegs spec
        ]
  in WFuncDef "init" (Just "init") (WFuncSig [] []) [] body

buildStepFunc :: KernelSpec -> WasmLayout -> Either [String] WFuncDef
buildStepFunc spec layout = do
  let stOffMap  = Map.fromList [ (wfName f, wlStateOffset layout + wfOffset f) | f <- wlStateFields layout ]
      inOffMap  = Map.fromList [ (wfName f, wlInOffset layout + wfOffset f) | f <- wlInFields layout ]
      outOffMap = Map.fromList [ (wfName f, wlOutOffset layout + wfOffset f) | f <- wlOutFields layout ]
      wireLocalsList = [ (kwName w, idx, kTypeToWVal (kwType w))
                       | (idx, w) <- zip [0 :: Int ..] (ksWires spec)
                       ]
      numWires = length wireLocalsList
      regLocalsList  = [ (krName r, numWires + idx, kTypeToWVal (krType r))
                       | (idx, r) <- zip [0 :: Int ..] (ksRegs spec)
                       ]
      wireIdxMap = Map.fromList [ (nm, idx) | (nm, idx, _) <- wireLocalsList ]
      regIdxMap  = Map.fromList [ (nm, idx) | (nm, idx, _) <- regLocalsList ]
      locals     = [ vt | (_, _, vt) <- wireLocalsList ] ++ [ vt | (_, _, vt) <- regLocalsList ]

  -- Phase 1: acyclic combinational wires
  wireInstrs <- concat <$> mapM
    (\w -> do
      e <- compileExpr spec inOffMap stOffMap wireIdxMap (kwExpr w)
      case Map.lookup (kwName w) wireIdxMap of
        Nothing  -> Left ["Wasm codegen: missing local for wire " ++ kwName w]
        Just idx -> Right (e ++ [WLocalSet idx]))
    (ksWires spec)

  -- Phase 2a: outputs (stored directly into output region)
  outInstrs <- concat <$> mapM
    (\o -> do
      e <- compileExpr spec inOffMap stOffMap wireIdxMap (koExpr o)
      case Map.lookup (koName o) outOffMap of
        Nothing  -> Left ["Wasm codegen: missing offset for output " ++ koName o]
        Just off -> Right ([WI32Const (fromIntegral off)] ++ e ++ [storeInstr (koType o)]))
    (ksOutputs spec)

  -- Phase 2b: synchronous next-register values into temporaries
  nextRegInstrs <- concat <$> mapM
    (\r -> do
      e <- compileExpr spec inOffMap stOffMap wireIdxMap (krNext r)
      case Map.lookup (krName r) regIdxMap of
        Nothing  -> Left ["Wasm codegen: missing local for next reg " ++ krName r]
        Just idx -> Right (e ++ [WLocalSet idx]))
    (ksRegs spec)

  -- Phase 2c: atomic state commit into linear memory
  commitInstrs <- concat <$> mapM
    (\r ->
      case (Map.lookup (krName r) stOffMap, Map.lookup (krName r) regIdxMap) of
        (Just off, Just idx) ->
          Right [WI32Const (fromIntegral off), WLocalGet idx, storeInstr (krType r)]
        _ -> Left ["Wasm codegen: missing state offset/local for reg " ++ krName r])
    (ksRegs spec)

  Right WFuncDef
    { wfFuncName   = "step"
    , wfExportName = Just "step"
    , wfSig        = WFuncSig [] []
    , wfLocals     = locals
    , wfBody       = wireInstrs ++ outInstrs ++ nextRegInstrs ++ commitInstrs
    }

loadInstr :: KType -> [WInstr]
loadInstr KBool        = [WI32Load 0, WI32Const 0, WI32Ne]
loadInstr KI32         = [WI32Load 0]
loadInstr (KEnum _ _)  = [WI32Load 0]
loadInstr KI64         = [WI64Load 0]
loadInstr (KFixed64 _) = [WI64Load 0]
loadInstr KF64         = [WF64Load 0]

storeInstr :: KType -> WInstr
storeInstr KBool        = WI32Store 0
storeInstr KI32         = WI32Store 0
storeInstr (KEnum _ _)  = WI32Store 0
storeInstr KI64         = WI64Store 0
storeInstr (KFixed64 _) = WI64Store 0
storeInstr KF64         = WF64Store 0

emitLit :: KVal -> [WInstr]
emitLit (VBool True)     = [WI32Const 1]
emitLit (VBool False)    = [WI32Const 0]
emitLit (VI32 n)         = [WI32Const n]
emitLit (VI64 n)         = [WI64Const n]
emitLit (VFixed64 _ raw) = [WI64Const raw]
emitLit (VF64 d)         = [WF64Const d]
emitLit (VEnum _ tag)    = [WI32Const tag]

compileExpr
  :: KernelSpec
  -> Map String Int -- ^ Input memory offsets
  -> Map String Int -- ^ State memory offsets
  -> Map String Int -- ^ Wire local indices
  -> KExpr
  -> Either [String] [WInstr]
compileExpr spec inOffs stOffs wireLocals = go
  where
    inTypes  = Map.fromList [ (kfName f, kfType f) | f <- ksInputs spec ]
    regTypes = Map.fromList [ (krName r, krType r) | r <- ksRegs spec ]

    infer e = case typecheckExpr spec e of
      Left err -> Left [err]
      Right t  -> Right t

    go (ELit v) = Right (emitLit v)
    go (EIn nm) =
      case (Map.lookup nm inOffs, Map.lookup nm inTypes) of
        (Just off, Just ty) -> Right (WI32Const (fromIntegral off) : loadInstr ty)
        _                   -> Left ["Wasm codegen: unknown input '" ++ nm ++ "'"]
    go (EReg nm) =
      case (Map.lookup nm stOffs, Map.lookup nm regTypes) of
        (Just off, Just ty) -> Right (WI32Const (fromIntegral off) : loadInstr ty)
        _                   -> Left ["Wasm codegen: unknown register '" ++ nm ++ "'"]
    go (EVar nm) =
      case Map.lookup nm wireLocals of
        Just idx -> Right [WLocalGet idx]
        Nothing  -> Left ["Wasm codegen: unknown wire '" ++ nm ++ "'"]

    go (EUnOp op x) = do
      tx <- infer x
      ex <- go x
      case op of
        OpNot -> Right (ex ++ [WI32Eqz])
        OpNegWrap -> case tx of
          KI32       -> Right ([WI32Const 0] ++ ex ++ [WI32Sub])
          KI64       -> Right ([WI64Const 0] ++ ex ++ [WI64Sub])
          KFixed64 _ -> Right ([WI64Const 0] ++ ex ++ [WI64Sub])
          KF64       -> Right (ex ++ [WF64Neg])
          _          -> Left ["Wasm codegen: invalid OpNegWrap type " ++ show tx]
        OpNegSat -> case tx of
          KI32       -> Right (ex ++ [WCall fnI32NegSat])
          KI64       -> Right (ex ++ [WCall fnI64NegSat])
          KFixed64 _ -> Right (ex ++ [WCall fnI64NegSat])
          KF64       -> Right (ex ++ [WF64Neg])
          _          -> Left ["Wasm codegen: invalid OpNegSat type " ++ show tx]
        OpAbsSat -> case tx of
          KI32       -> Right (ex ++ [WCall fnI32AbsSat])
          KI64       -> Right (ex ++ [WCall fnI64AbsSat])
          KFixed64 _ -> Right (ex ++ [WCall fnI64AbsSat])
          KF64       -> Right (ex ++ [WF64Abs])
          _          -> Left ["Wasm codegen: invalid OpAbsSat type " ++ show tx]
        OpI32ToI64 -> Right (ex ++ [WI64ExtendI32S])
        OpI64ToI32 -> Right (ex ++ [WI32WrapI64])
        OpI64ToF64 -> Right (ex ++ [WF64ConvertI64S])
        OpEnumTag  -> Right ex -- enums are already i32 tags

    go (EBinOp op x y) = do
      tx <- infer x
      ex <- go x
      ey <- go y
      let xy = ex ++ ey
      case op of
        OpAddWrap -> case tx of
          KI32       -> Right (xy ++ [WI32Add])
          KI64       -> Right (xy ++ [WI64Add])
          KFixed64 _ -> Right (xy ++ [WI64Add])
          _          -> Left ["Wasm codegen: invalid OpAddWrap type " ++ show tx]
        OpSubWrap -> case tx of
          KI32       -> Right (xy ++ [WI32Sub])
          KI64       -> Right (xy ++ [WI64Sub])
          KFixed64 _ -> Right (xy ++ [WI64Sub])
          _          -> Left ["Wasm codegen: invalid OpSubWrap type " ++ show tx]
        OpMulWrap -> case tx of
          KI32 -> Right (xy ++ [WI32Mul])
          KI64 -> Right (xy ++ [WI64Mul])
          _    -> Left ["Wasm codegen: invalid OpMulWrap type " ++ show tx]
        OpAddSat -> case tx of
          KI32       -> Right (xy ++ [WCall fnI32AddSat])
          KI64       -> Right (xy ++ [WCall fnI64AddSat])
          KFixed64 _ -> Right (xy ++ [WCall fnI64AddSat])
          _          -> Left ["Wasm codegen: invalid OpAddSat type " ++ show tx]
        OpSubSat -> case tx of
          KI32       -> Right (xy ++ [WCall fnI32SubSat])
          KI64       -> Right (xy ++ [WCall fnI64SubSat])
          KFixed64 _ -> Right (xy ++ [WCall fnI64SubSat])
          _          -> Left ["Wasm codegen: invalid OpSubSat type " ++ show tx]
        OpMulSat -> case tx of
          KI32 -> Right (xy ++ [WCall fnI32MulSat])
          KI64 -> Right (xy ++ [WCall fnI64MulSat])
          _    -> Left ["Wasm codegen: invalid OpMulSat type " ++ show tx]
        OpSafeQuot -> case tx of
          KI32 -> Right (xy ++ [WCall fnI32SafeQuot])
          KI64 -> Right (xy ++ [WCall fnI64SafeQuot])
          _    -> Left ["Wasm codegen: invalid OpSafeQuot type " ++ show tx]
        OpSafeRem -> case tx of
          KI32 -> Right (xy ++ [WCall fnI32SafeRem])
          KI64 -> Right (xy ++ [WCall fnI64SafeRem])
          _    -> Left ["Wasm codegen: invalid OpSafeRem type " ++ show tx]
        OpBitAnd -> case tx of
          KI32 -> Right (xy ++ [WI32And])
          KI64 -> Right (xy ++ [WI64And])
          _    -> Left ["Wasm codegen: invalid OpBitAnd type " ++ show tx]
        OpBitOr -> case tx of
          KI32 -> Right (xy ++ [WI32Or])
          KI64 -> Right (xy ++ [WI64Or])
          _    -> Left ["Wasm codegen: invalid OpBitOr type " ++ show tx]
        OpBitXor -> case tx of
          KI32 -> Right (xy ++ [WI32Xor])
          KI64 -> Right (xy ++ [WI64Xor])
          _    -> Left ["Wasm codegen: invalid OpBitXor type " ++ show tx]
        OpShl -> case tx of
          KI32 -> Right (xy ++ [WI32Shl])
          KI64 -> Right (xy ++ [WI64Shl])
          _    -> Left ["Wasm codegen: invalid OpShl type " ++ show tx]
        OpShrLogical -> case tx of
          KI32 -> Right (xy ++ [WI32ShrU])
          KI64 -> Right (xy ++ [WI64ShrU])
          _    -> Left ["Wasm codegen: invalid OpShrLogical type " ++ show tx]
        OpShrArith -> case tx of
          KI32 -> Right (xy ++ [WI32ShrS])
          KI64 -> Right (xy ++ [WI64ShrS])
          _    -> Left ["Wasm codegen: invalid OpShrArith type " ++ show tx]
        OpFixedMulSat sc ->
          Right (xy ++ [WI64Const sc, WCall fnFixedMulSat])
        OpFAdd -> Right (xy ++ [WF64Add])
        OpFSub -> Right (xy ++ [WF64Sub])
        OpFMul -> Right (xy ++ [WF64Mul])
        OpFDiv -> Right (xy ++ [WF64Div])
        OpMin  -> case tx of
          KI32       -> Right (xy ++ [WCall fnI32Min])
          KI64       -> Right (xy ++ [WCall fnI64Min])
          KFixed64 _ -> Right (xy ++ [WCall fnI64Min])
          KF64       -> Right (xy ++ [WCall fnF64Min])
          _          -> Left ["Wasm codegen: invalid OpMin type " ++ show tx]
        OpMax  -> case tx of
          KI32       -> Right (xy ++ [WCall fnI32Max])
          KI64       -> Right (xy ++ [WCall fnI64Max])
          KFixed64 _ -> Right (xy ++ [WCall fnI64Max])
          KF64       -> Right (xy ++ [WCall fnF64Max])
          _          -> Left ["Wasm codegen: invalid OpMax type " ++ show tx]
        OpEq -> case kTypeToWVal tx of
          WI32 -> Right (xy ++ [WI32Eq])
          WI64 -> Right (xy ++ [WI64Eq])
          WF64 -> Right (xy ++ [WF64Eq])
        OpNe -> case kTypeToWVal tx of
          WI32 -> Right (xy ++ [WI32Ne])
          WI64 -> Right (xy ++ [WI64Ne])
          WF64 -> Right (xy ++ [WF64Ne])
        OpLt -> case kTypeToWVal tx of
          WI32 -> Right (xy ++ [WI32LtS])
          WI64 -> Right (xy ++ [WI64LtS])
          WF64 -> Right (xy ++ [WF64Lt])
        OpLe -> case kTypeToWVal tx of
          WI32 -> Right (xy ++ [WI32LeS])
          WI64 -> Right (xy ++ [WI64LeS])
          WF64 -> Right (xy ++ [WF64Le])
        OpGt -> case kTypeToWVal tx of
          WI32 -> Right (xy ++ [WI32GtS])
          WI64 -> Right (xy ++ [WI64GtS])
          WF64 -> Right (xy ++ [WF64Gt])
        OpGe -> case kTypeToWVal tx of
          WI32 -> Right (xy ++ [WI32GeS])
          WI64 -> Right (xy ++ [WI64GeS])
          WF64 -> Right (xy ++ [WF64Ge])
        OpAnd -> Right (xy ++ [WI32And])
        OpOr  -> Right (xy ++ [WI32Or])

    go (EIf c t f) = do
      tt <- infer t
      ec <- go c
      et <- go t
      ef <- go f
      Right (ec ++ [WIf (BVal (kTypeToWVal tt)) et ef])

    go (EClamp x lo hi) = go (EBinOp OpMin (EBinOp OpMax x lo) hi)

--------------------------------------------------------------------------------
-- Built-In Zero-Trap Runtime Helper Functions (Indices 0 .. 22)
--------------------------------------------------------------------------------

runtimeHelperFuncs :: [WFuncDef]
runtimeHelperFuncs =
  [ -- 0: $i32_add_sat
    mkI32SatBin "i32_add_sat" WI64Add
    -- 1: $i32_sub_sat
  , mkI32SatBin "i32_sub_sat" WI64Sub
    -- 2: $i32_mul_sat
  , mkI32SatBin "i32_mul_sat" WI64Mul
    -- 3: $i32_neg_sat
  , WFuncDef "i32_neg_sat" Nothing (WFuncSig [WI32] [WI32]) []
      [ WLocalGet 0, WI32Const minBound, WI32Eq
      , WIf BVoid [WI32Const maxBound, WReturn] []
      , WI32Const 0, WLocalGet 0, WI32Sub
      ]
    -- 4: $i32_abs_sat
  , WFuncDef "i32_abs_sat" Nothing (WFuncSig [WI32] [WI32]) []
      [ WLocalGet 0, WI32Const 0, WI32LtS
      , WIf BVoid [WLocalGet 0, WCall fnI32NegSat, WReturn] []
      , WLocalGet 0
      ]
    -- 5: $i32_safe_quot
  , WFuncDef "i32_safe_quot" Nothing (WFuncSig [WI32, WI32] [WI32]) []
      [ WLocalGet 1, WI32Eqz
      , WIf BVoid [WI32Const 0, WReturn] []
      , WLocalGet 0, WI32Const minBound, WI32Eq
      , WLocalGet 1, WI32Const (-1), WI32Eq
      , WI32And
      , WIf BVoid [WI32Const maxBound, WReturn] []
      , WLocalGet 0, WLocalGet 1, WI32DivS
      ]
    -- 6: $i32_safe_rem
  , WFuncDef "i32_safe_rem" Nothing (WFuncSig [WI32, WI32] [WI32]) []
      [ WLocalGet 1, WI32Eqz
      , WIf BVoid [WI32Const 0, WReturn] []
      , WLocalGet 0, WI32Const minBound, WI32Eq
      , WLocalGet 1, WI32Const (-1), WI32Eq
      , WI32And
      , WIf BVoid [WI32Const 0, WReturn] []
      , WLocalGet 0, WLocalGet 1, WI32RemS
      ]
    -- 7: $i64_add_sat
  , WFuncDef "i64_add_sat" Nothing (WFuncSig [WI64, WI64] [WI64]) []
      [ WLocalGet 1, WI64Const 0, WI64GtS
      , WLocalGet 0, WI64Const maxBound, WLocalGet 1, WI64Sub, WI64GtS
      , WI32And
      , WIf BVoid [WI64Const maxBound, WReturn] []
      , WLocalGet 1, WI64Const 0, WI64LtS
      , WLocalGet 0, WI64Const minBound, WLocalGet 1, WI64Sub, WI64LtS
      , WI32And
      , WIf BVoid [WI64Const minBound, WReturn] []
      , WLocalGet 0, WLocalGet 1, WI64Add
      ]
    -- 8: $i64_sub_sat
  , WFuncDef "i64_sub_sat" Nothing (WFuncSig [WI64, WI64] [WI64]) []
      [ WLocalGet 1, WI64Const 0, WI64LtS
      , WLocalGet 0, WI64Const maxBound, WLocalGet 1, WI64Add, WI64GtS
      , WI32And
      , WIf BVoid [WI64Const maxBound, WReturn] []
      , WLocalGet 1, WI64Const 0, WI64GtS
      , WLocalGet 0, WI64Const minBound, WLocalGet 1, WI64Add, WI64LtS
      , WI32And
      , WIf BVoid [WI64Const minBound, WReturn] []
      , WLocalGet 0, WLocalGet 1, WI64Sub
      ]
    -- 9: $i64_neg_sat
  , WFuncDef "i64_neg_sat" Nothing (WFuncSig [WI64] [WI64]) []
      [ WLocalGet 0, WI64Const minBound, WI64Eq
      , WIf BVoid [WI64Const maxBound, WReturn] []
      , WI64Const 0, WLocalGet 0, WI64Sub
      ]
    -- 10: $i64_abs_sat
  , WFuncDef "i64_abs_sat" Nothing (WFuncSig [WI64] [WI64]) []
      [ WLocalGet 0, WI64Const 0, WI64LtS
      , WIf BVoid [WLocalGet 0, WCall fnI64NegSat, WReturn] []
      , WLocalGet 0
      ]
    -- 11: $i64_safe_quot
  , WFuncDef "i64_safe_quot" Nothing (WFuncSig [WI64, WI64] [WI64]) []
      [ WLocalGet 1, WI64Eqz
      , WIf BVoid [WI64Const 0, WReturn] []
      , WLocalGet 0, WI64Const minBound, WI64Eq
      , WLocalGet 1, WI64Const (-1), WI64Eq
      , WI32And
      , WIf BVoid [WI64Const maxBound, WReturn] []
      , WLocalGet 0, WLocalGet 1, WI64DivS
      ]
    -- 12: $i64_safe_rem
  , WFuncDef "i64_safe_rem" Nothing (WFuncSig [WI64, WI64] [WI64]) []
      [ WLocalGet 1, WI64Eqz
      , WIf BVoid [WI64Const 0, WReturn] []
      , WLocalGet 0, WI64Const minBound, WI64Eq
      , WLocalGet 1, WI64Const (-1), WI64Eq
      , WI32And
      , WIf BVoid [WI64Const 0, WReturn] []
      , WLocalGet 0, WLocalGet 1, WI64RemS
      ]
    -- 13: $u64_add_cap (a, b, lim)
  , WFuncDef "u64_add_cap" Nothing (WFuncSig [WI64, WI64, WI64] [WI64]) []
      [ WLocalGet 0, WLocalGet 2, WI64GeU
      , WIf BVoid [WLocalGet 2, WReturn] []
      , WLocalGet 1, WLocalGet 2, WLocalGet 0, WI64Sub, WI64GeU
      , WIf BVoid [WLocalGet 2, WReturn] []
      , WLocalGet 0, WLocalGet 1, WI64Add
      ]
    -- 14: $u64_mul_cap (a, b, lim)
  , WFuncDef "u64_mul_cap" Nothing (WFuncSig [WI64, WI64, WI64] [WI64]) []
      [ WLocalGet 0, WI64Eqz, WLocalGet 1, WI64Eqz, WI32Or
      , WIf BVoid [WI64Const 0, WReturn] []
      , WLocalGet 0, WLocalGet 2, WLocalGet 1, WI64DivU, WI64GtU
      , WIf BVoid [WLocalGet 2, WReturn] []
      , WLocalGet 0, WLocalGet 1, WI64Mul
      ]
    -- 15: $i64_mul_sat (a, b)
    -- locals: 2:neg(i32), 3:ua(i64), 4:ub(i64), 5:lim(i64), 6:prod(i64)
  , WFuncDef "i64_mul_sat" Nothing (WFuncSig [WI64, WI64] [WI64]) [WI32, WI64, WI64, WI64, WI64]
      [ WLocalGet 0, WI64Eqz, WLocalGet 1, WI64Eqz, WI32Or
      , WIf BVoid [WI64Const 0, WReturn] []
      , WLocalGet 0, WI64Const 0, WI64LtS
      , WLocalGet 1, WI64Const 0, WI64LtS
      , WI32Ne, WLocalSet 2
      , WLocalGet 0, WI64Const 0, WI64LtS
      , WIf (BVal WI64) [WI64Const 0, WLocalGet 0, WI64Sub] [WLocalGet 0]
      , WLocalSet 3
      , WLocalGet 1, WI64Const 0, WI64LtS
      , WIf (BVal WI64) [WI64Const 0, WLocalGet 1, WI64Sub] [WLocalGet 1]
      , WLocalSet 4
      , WLocalGet 2
      , WIf (BVal WI64) [WI64Const minBound] [WI64Const maxBound]
      , WLocalSet 5
      , WLocalGet 3, WLocalGet 5, WLocalGet 4, WI64DivU, WI64GtU
      , WIf BVoid
          [ WLocalGet 2
          , WIf (BVal WI64) [WI64Const minBound] [WI64Const maxBound]
          , WReturn
          ]
          []
      , WLocalGet 3, WLocalGet 4, WI64Mul, WLocalSet 6
      , WLocalGet 2
      , WIf BVoid
          [ WLocalGet 6, WI64Const minBound, WI64GeU
          , WIf BVoid [WI64Const minBound, WReturn] []
          , WI64Const 0, WLocalGet 6, WI64Sub, WReturn
          ]
          []
      , WLocalGet 6
      ]
    -- 16: $fixed_mul_sat (a, b, sc)
    -- locals: 3:neg(i32), 4:ua, 5:ub, 6:qa, 7:ra, 8:qb, 9:rb, 10:lim,
    --         11:t0, 12:t1, 13:t2, 14:t3, 15:mag (all i64)
  , WFuncDef "fixed_mul_sat" Nothing (WFuncSig [WI64, WI64, WI64] [WI64])
      (WI32 : replicate 12 WI64)
      [ WLocalGet 2, WI64Const 0, WI64LeS
      , WLocalGet 0, WI64Eqz, WLocalGet 1, WI64Eqz, WI32Or
      , WI32Or
      , WIf BVoid [WI64Const 0, WReturn] []
      , WLocalGet 0, WI64Const 0, WI64LtS
      , WLocalGet 1, WI64Const 0, WI64LtS
      , WI32Ne, WLocalSet 3
      , WLocalGet 0, WI64Const 0, WI64LtS
      , WIf (BVal WI64) [WI64Const 0, WLocalGet 0, WI64Sub] [WLocalGet 0]
      , WLocalSet 4
      , WLocalGet 1, WI64Const 0, WI64LtS
      , WIf (BVal WI64) [WI64Const 0, WLocalGet 1, WI64Sub] [WLocalGet 1]
      , WLocalSet 5
      , WLocalGet 4, WLocalGet 2, WI64DivU, WLocalSet 6
      , WLocalGet 4, WLocalGet 2, WI64RemU, WLocalSet 7
      , WLocalGet 5, WLocalGet 2, WI64DivU, WLocalSet 8
      , WLocalGet 5, WLocalGet 2, WI64RemU, WLocalSet 9
      , WLocalGet 3
      , WIf (BVal WI64) [WI64Const minBound] [WI64Const maxBound]
      , WLocalSet 10
      -- t0 = u64_mul_cap(u64_mul_cap(qa, qb, lim), sc, lim)
      , WLocalGet 6, WLocalGet 8, WLocalGet 10, WCall fnU64MulCap
      , WLocalGet 2, WLocalGet 10, WCall fnU64MulCap
      , WLocalSet 11
      -- t1 = u64_mul_cap(qa, rb, lim)
      , WLocalGet 6, WLocalGet 9, WLocalGet 10, WCall fnU64MulCap, WLocalSet 12
      -- t2 = u64_mul_cap(qb, ra, lim)
      , WLocalGet 8, WLocalGet 7, WLocalGet 10, WCall fnU64MulCap, WLocalSet 13
      -- t3 = (ra * rb) / sc
      , WLocalGet 7, WLocalGet 9, WI64Mul, WLocalGet 2, WI64DivU, WLocalSet 14
      -- mag = u64_add_cap(u64_add_cap(t0, t1, lim), u64_add_cap(t2, t3, lim), lim)
      , WLocalGet 11, WLocalGet 12, WLocalGet 10, WCall fnU64AddCap
      , WLocalGet 13, WLocalGet 14, WLocalGet 10, WCall fnU64AddCap
      , WLocalGet 10, WCall fnU64AddCap, WLocalSet 15
      , WLocalGet 3
      , WIf BVoid
          [ WLocalGet 15, WI64Const minBound, WI64GeU
          , WIf BVoid [WI64Const minBound, WReturn] []
          , WI64Const 0, WLocalGet 15, WI64Sub, WReturn
          ]
          []
      , WLocalGet 15
      ]
    -- 17..22: canonical branch min/max
  , WFuncDef "i32_min" Nothing (WFuncSig [WI32, WI32] [WI32]) []
      [WLocalGet 0, WLocalGet 1, WLocalGet 0, WLocalGet 1, WI32LtS, WSelect]
  , WFuncDef "i32_max" Nothing (WFuncSig [WI32, WI32] [WI32]) []
      [WLocalGet 0, WLocalGet 1, WLocalGet 0, WLocalGet 1, WI32GtS, WSelect]
  , WFuncDef "i64_min" Nothing (WFuncSig [WI64, WI64] [WI64]) []
      [WLocalGet 0, WLocalGet 1, WLocalGet 0, WLocalGet 1, WI64LtS, WSelect]
  , WFuncDef "i64_max" Nothing (WFuncSig [WI64, WI64] [WI64]) []
      [WLocalGet 0, WLocalGet 1, WLocalGet 0, WLocalGet 1, WI64GtS, WSelect]
  , WFuncDef "f64_min" Nothing (WFuncSig [WF64, WF64] [WF64]) []
      [WLocalGet 0, WLocalGet 1, WLocalGet 0, WLocalGet 1, WF64Lt, WSelect]
  , WFuncDef "f64_max" Nothing (WFuncSig [WF64, WF64] [WF64]) []
      [WLocalGet 0, WLocalGet 1, WLocalGet 0, WLocalGet 1, WF64Gt, WSelect]
  ]
  where
    mkI32SatBin nm op64 =
      WFuncDef nm Nothing (WFuncSig [WI32, WI32] [WI32]) [WI64]
        [ WLocalGet 0, WI64ExtendI32S
        , WLocalGet 1, WI64ExtendI32S
        , op64
        , WLocalSet 2
        , WLocalGet 2, WI64Const (-2147483648), WI64LtS
        , WIf BVoid [WI32Const minBound, WReturn] []
        , WLocalGet 2, WI64Const 2147483647, WI64GtS
        , WIf BVoid [WI32Const maxBound, WReturn] []
        , WLocalGet 2, WI32WrapI64
        ]

--------------------------------------------------------------------------------
-- WebAssembly 1.0 Binary Encoder
--------------------------------------------------------------------------------

encodeWasmModule :: Int -> [WFuncDef] -> BL.ByteString
encodeWasmModule memPages funcs =
  let (sigs, sigIdxMap) = dedupSigs (map wfSig funcs)
      typeSec  = encodeSection 1 (encodeVec (map encodeFuncSig sigs))
      funcSec  = encodeSection 3 (encodeVec [ encodeULEB (fromIntegral (sigIdxMap Map.! wfSig f)) | f <- funcs ])
      memSec   = encodeSection 5 (encodeVec [ BB.word8 0x00 <> encodeULEB (fromIntegral memPages) ])
      exports  = [ encodeExport "memory" 0x02 0 ]
                 ++ [ encodeExport expNm 0x00 idx
                    | (idx, f) <- zip [0 :: Word32 ..] funcs
                    , Just expNm <- [wfExportName f]
                    ]
      expSec   = encodeSection 7 (encodeVec exports)
      codeSec  = encodeSection 10 (encodeVec (map encodeCodeBody funcs))
      header   = BB.word8 0x00 <> BB.word8 0x61 <> BB.word8 0x73 <> BB.word8 0x6D
                 <> BB.word8 0x01 <> BB.word8 0x00 <> BB.word8 0x00 <> BB.word8 0x00
  in BB.toLazyByteString (header <> typeSec <> funcSec <> memSec <> expSec <> codeSec)

dedupSigs :: [WFuncSig] -> ([WFuncSig], Map WFuncSig Int)
dedupSigs = go [] Map.empty
  where
    go acc m [] = (reverse acc, m)
    go acc m (s : ss) =
      case Map.lookup s m of
        Just _  -> go acc m ss
        Nothing ->
          let idx = Map.size m
          in go (s : acc) (Map.insert s idx m) ss

encodeSection :: Word8 -> BB.Builder -> BB.Builder
encodeSection secId payload =
  let bs = BB.toLazyByteString payload
  in BB.word8 secId <> encodeULEB (fromIntegral (BL.length bs)) <> BB.lazyByteString bs

encodeVec :: [BB.Builder] -> BB.Builder
encodeVec items = encodeULEB (fromIntegral (length items)) <> mconcat items

encodeName :: String -> BB.Builder
encodeName s =
  let bs = map (fromIntegral . ord) s
  in encodeULEB (fromIntegral (length bs)) <> mconcat (map BB.word8 bs)

encodeExport :: String -> Word8 -> Word32 -> BB.Builder
encodeExport nm kind idx = encodeName nm <> BB.word8 kind <> encodeULEB idx

encodeValType :: WValType -> BB.Builder
encodeValType WI32 = BB.word8 0x7F
encodeValType WI64 = BB.word8 0x7E
encodeValType WF64 = BB.word8 0x7C

encodeBlockType :: WBlockType -> BB.Builder
encodeBlockType BVoid    = BB.word8 0x40
encodeBlockType (BVal t) = encodeValType t

encodeFuncSig :: WFuncSig -> BB.Builder
encodeFuncSig (WFuncSig ps rs) =
  BB.word8 0x60 <> encodeVec (map encodeValType ps) <> encodeVec (map encodeValType rs)

encodeCodeBody :: WFuncDef -> BB.Builder
encodeCodeBody f =
  let localGroups = groupLocals (wfLocals f)
      encLocals   = encodeVec [ encodeULEB (fromIntegral cnt) <> encodeValType vt | (cnt, vt) <- localGroups ]
      encBody     = mconcat (map encodeInstr (wfBody f)) <> BB.word8 0x0B
      full        = BB.toLazyByteString (encLocals <> encBody)
  in encodeULEB (fromIntegral (BL.length full)) <> BB.lazyByteString full

groupLocals :: [WValType] -> [(Int, WValType)]
groupLocals [] = []
groupLocals (x : xs) =
  let (same, rest) = span (== x) xs
  in (1 + length same, x) : groupLocals rest

encodeInstr :: WInstr -> BB.Builder
encodeInstr (WIf bt th el) =
  BB.word8 0x04 <> encodeBlockType bt <> mconcat (map encodeInstr th)
  <> (if null el then mempty else BB.word8 0x05 <> mconcat (map encodeInstr el))
  <> BB.word8 0x0B
encodeInstr WReturn         = BB.word8 0x0F
encodeInstr (WCall idx)     = BB.word8 0x10 <> encodeULEB (fromIntegral idx)
encodeInstr WSelect         = BB.word8 0x1B
encodeInstr (WLocalGet idx) = BB.word8 0x20 <> encodeULEB (fromIntegral idx)
encodeInstr (WLocalSet idx) = BB.word8 0x21 <> encodeULEB (fromIntegral idx)
encodeInstr (WI32Load off)  = BB.word8 0x28 <> encodeULEB 2 <> encodeULEB (fromIntegral off)
encodeInstr (WI64Load off)  = BB.word8 0x29 <> encodeULEB 3 <> encodeULEB (fromIntegral off)
encodeInstr (WF64Load off)  = BB.word8 0x2B <> encodeULEB 3 <> encodeULEB (fromIntegral off)
encodeInstr (WI32Store off) = BB.word8 0x36 <> encodeULEB 2 <> encodeULEB (fromIntegral off)
encodeInstr (WI64Store off) = BB.word8 0x37 <> encodeULEB 3 <> encodeULEB (fromIntegral off)
encodeInstr (WF64Store off) = BB.word8 0x39 <> encodeULEB 3 <> encodeULEB (fromIntegral off)
encodeInstr (WI32Const n)   = BB.word8 0x41 <> encodeSLEB (toInteger n)
encodeInstr (WI64Const n)   = BB.word8 0x42 <> encodeSLEB (toInteger n)
encodeInstr (WF64Const d)   = BB.word8 0x44 <> BB.word64LE (castDoubleToWord64 d)
encodeInstr WI32Eqz         = BB.word8 0x45
encodeInstr WI32Eq          = BB.word8 0x46
encodeInstr WI32Ne          = BB.word8 0x47
encodeInstr WI32LtS         = BB.word8 0x48
encodeInstr WI32GtS         = BB.word8 0x4A
encodeInstr WI32LeS         = BB.word8 0x4C
encodeInstr WI32GeS         = BB.word8 0x4E
encodeInstr WI64Eqz         = BB.word8 0x50
encodeInstr WI64Eq          = BB.word8 0x51
encodeInstr WI64Ne          = BB.word8 0x52
encodeInstr WI64LtS         = BB.word8 0x53
encodeInstr WI64LtU         = BB.word8 0x54
encodeInstr WI64GtS         = BB.word8 0x55
encodeInstr WI64GtU         = BB.word8 0x56
encodeInstr WI64LeS         = BB.word8 0x57
encodeInstr WI64GeS         = BB.word8 0x59
encodeInstr WI64GeU         = BB.word8 0x5A
encodeInstr WF64Eq          = BB.word8 0x61
encodeInstr WF64Ne          = BB.word8 0x62
encodeInstr WF64Lt          = BB.word8 0x63
encodeInstr WF64Gt          = BB.word8 0x64
encodeInstr WF64Le          = BB.word8 0x65
encodeInstr WF64Ge          = BB.word8 0x66
encodeInstr WI32Add         = BB.word8 0x6A
encodeInstr WI32Sub         = BB.word8 0x6B
encodeInstr WI32Mul         = BB.word8 0x6C
encodeInstr WI32DivS        = BB.word8 0x6D
encodeInstr WI32RemS        = BB.word8 0x6F
encodeInstr WI32And         = BB.word8 0x71
encodeInstr WI32Or          = BB.word8 0x72
encodeInstr WI32Xor         = BB.word8 0x73
encodeInstr WI32Shl         = BB.word8 0x74
encodeInstr WI32ShrS        = BB.word8 0x75
encodeInstr WI32ShrU        = BB.word8 0x76
encodeInstr WI64Add         = BB.word8 0x7C
encodeInstr WI64Sub         = BB.word8 0x7D
encodeInstr WI64Mul         = BB.word8 0x7E
encodeInstr WI64DivS        = BB.word8 0x7F
encodeInstr WI64DivU        = BB.word8 0x80
encodeInstr WI64RemS        = BB.word8 0x81
encodeInstr WI64RemU        = BB.word8 0x82
encodeInstr WI64And         = BB.word8 0x83
encodeInstr WI64Or          = BB.word8 0x84
encodeInstr WI64Xor         = BB.word8 0x85
encodeInstr WI64Shl         = BB.word8 0x86
encodeInstr WI64ShrS        = BB.word8 0x87
encodeInstr WI64ShrU        = BB.word8 0x88
encodeInstr WF64Abs         = BB.word8 0x99
encodeInstr WF64Neg         = BB.word8 0x9A
encodeInstr WF64Add         = BB.word8 0xA0
encodeInstr WF64Sub         = BB.word8 0xA1
encodeInstr WF64Mul         = BB.word8 0xA2
encodeInstr WF64Div         = BB.word8 0xA3
encodeInstr WI32WrapI64     = BB.word8 0xA7
encodeInstr WI64ExtendI32S  = BB.word8 0xAC
encodeInstr WF64ConvertI64S = BB.word8 0xB9

encodeULEB :: Word32 -> BB.Builder
encodeULEB = go
  where
    go !n =
      let b  = fromIntegral (n .&. 0x7F) :: Word8
          n' = n `shiftR` 7
      in if n' == 0
           then BB.word8 b
           else BB.word8 (b .|. 0x80) <> go n'

encodeSLEB :: Integer -> BB.Builder
encodeSLEB = go
  where
    go !n =
      let b    = fromIntegral (n .&. 0x7F) :: Word8
          n'   = n `shiftR` 7
          done = (n' == 0 && (b .&. 0x40) == 0)
              || (n' == (-1) && (b .&. 0x40) /= 0)
      in if done
           then BB.word8 b
           else BB.word8 (b .|. 0x80) <> go n'

--------------------------------------------------------------------------------
-- Human-Readable WAT Renderer
--------------------------------------------------------------------------------

renderWatModule :: Int -> [WFuncDef] -> String
renderWatModule memPages funcs =
  unlines $
    [ ";; Generated by AFSM.Codegen.Wasm — DO NOT EDIT"
    , "(module"
    , "  (memory (export \"memory\") " ++ show memPages ++ ")"
    ]
    ++ map (renderWatFunc funcs) funcs
    ++ [")"]

watValType :: WValType -> String
watValType WI32 = "i32"
watValType WI64 = "i64"
watValType WF64 = "f64"

renderWatFunc :: [WFuncDef] -> WFuncDef -> String
renderWatFunc allFuncs f =
  let WFuncSig ps rs = wfSig f
      expPart = case wfExportName f of
        Nothing -> ""
        Just nm -> " (export \"" ++ nm ++ "\")"
      pPart = concat [ " (param " ++ watValType p ++ ")" | p <- ps ]
      rPart = concat [ " (result " ++ watValType r ++ ")" | r <- rs ]
      lPart = [ "    (local " ++ watValType l ++ ")" | l <- wfLocals f ]
      bPart = concatMap (renderWatInstr allFuncs 4) (wfBody f)
  in unlines $
       [ "  (func $" ++ wfFuncName f ++ expPart ++ pPart ++ rPart ]
       ++ lPart
       ++ bPart
       ++ [ "  )" ]

renderWatInstr :: [WFuncDef] -> Int -> WInstr -> [String]
renderWatInstr allFuncs ind instr =
  let pad = replicate ind ' '
      fnName idx
        | idx >= 0 && idx < length allFuncs = "$" ++ wfFuncName (allFuncs !! idx)
        | otherwise                         = show idx
  in case instr of
       WIf bt th el ->
         let res = case bt of BVoid -> ""; BVal t -> " (result " ++ watValType t ++ ")"
         in [pad ++ "if" ++ res]
            ++ concatMap (renderWatInstr allFuncs (ind + 2)) th
            ++ (if null el then [] else [pad ++ "else"] ++ concatMap (renderWatInstr allFuncs (ind + 2)) el)
            ++ [pad ++ "end"]
       WReturn         -> [pad ++ "return"]
       WCall idx       -> [pad ++ "call " ++ fnName idx]
       WSelect         -> [pad ++ "select"]
       WLocalGet idx   -> [pad ++ "local.get " ++ show idx]
       WLocalSet idx   -> [pad ++ "local.set " ++ show idx]
       WI32Load off    -> [pad ++ "i32.load offset=" ++ show off]
       WI64Load off    -> [pad ++ "i64.load offset=" ++ show off]
       WF64Load off    -> [pad ++ "f64.load offset=" ++ show off]
       WI32Store off   -> [pad ++ "i32.store offset=" ++ show off]
       WI64Store off   -> [pad ++ "i64.store offset=" ++ show off]
       WF64Store off   -> [pad ++ "f64.store offset=" ++ show off]
       WI32Const n     -> [pad ++ "i32.const " ++ show n]
       WI64Const n     -> [pad ++ "i64.const " ++ show n]
       WF64Const d     -> [pad ++ "f64.const " ++ watF64Lit d]
       WI32Eqz         -> [pad ++ "i32.eqz"]
       WI32Eq          -> [pad ++ "i32.eq"]
       WI32Ne          -> [pad ++ "i32.ne"]
       WI32LtS         -> [pad ++ "i32.lt_s"]
       WI32GtS         -> [pad ++ "i32.gt_s"]
       WI32LeS         -> [pad ++ "i32.le_s"]
       WI32GeS         -> [pad ++ "i32.ge_s"]
       WI64Eqz         -> [pad ++ "i64.eqz"]
       WI64Eq          -> [pad ++ "i64.eq"]
       WI64Ne          -> [pad ++ "i64.ne"]
       WI64LtS         -> [pad ++ "i64.lt_s"]
       WI64LtU         -> [pad ++ "i64.lt_u"]
       WI64GtS         -> [pad ++ "i64.gt_s"]
       WI64GtU         -> [pad ++ "i64.gt_u"]
       WI64LeS         -> [pad ++ "i64.le_s"]
       WI64GeS         -> [pad ++ "i64.ge_s"]
       WI64GeU         -> [pad ++ "i64.ge_u"]
       WF64Eq          -> [pad ++ "f64.eq"]
       WF64Ne          -> [pad ++ "f64.ne"]
       WF64Lt          -> [pad ++ "f64.lt"]
       WF64Gt          -> [pad ++ "f64.gt"]
       WF64Le          -> [pad ++ "f64.le"]
       WF64Ge          -> [pad ++ "f64.ge"]
       WI32Add         -> [pad ++ "i32.add"]
       WI32Sub         -> [pad ++ "i32.sub"]
       WI32Mul         -> [pad ++ "i32.mul"]
       WI32DivS        -> [pad ++ "i32.div_s"]
       WI32RemS        -> [pad ++ "i32.rem_s"]
       WI32And         -> [pad ++ "i32.and"]
       WI32Or          -> [pad ++ "i32.or"]
       WI32Xor         -> [pad ++ "i32.xor"]
       WI32Shl         -> [pad ++ "i32.shl"]
       WI32ShrS        -> [pad ++ "i32.shr_s"]
       WI32ShrU        -> [pad ++ "i32.shr_u"]
       WI64Add         -> [pad ++ "i64.add"]
       WI64Sub         -> [pad ++ "i64.sub"]
       WI64Mul         -> [pad ++ "i64.mul"]
       WI64DivS        -> [pad ++ "i64.div_s"]
       WI64DivU        -> [pad ++ "i64.div_u"]
       WI64RemS        -> [pad ++ "i64.rem_s"]
       WI64RemU        -> [pad ++ "i64.rem_u"]
       WI64And         -> [pad ++ "i64.and"]
       WI64Or          -> [pad ++ "i64.or"]
       WI64Xor         -> [pad ++ "i64.xor"]
       WI64Shl         -> [pad ++ "i64.shl"]
       WI64ShrS        -> [pad ++ "i64.shr_s"]
       WI64ShrU        -> [pad ++ "i64.shr_u"]
       WF64Abs         -> [pad ++ "f64.abs"]
       WF64Neg         -> [pad ++ "f64.neg"]
       WF64Add         -> [pad ++ "f64.add"]
       WF64Sub         -> [pad ++ "f64.sub"]
       WF64Mul         -> [pad ++ "f64.mul"]
       WF64Div         -> [pad ++ "f64.div"]
       WI32WrapI64     -> [pad ++ "i32.wrap_i64"]
       WI64ExtendI32S  -> [pad ++ "i64.extend_i32_s"]
       WF64ConvertI64S -> [pad ++ "f64.convert_i64_s"]

watF64Lit :: Double -> String
watF64Lit d
  | isNaN d      = "nan"
  | isInfinite d = if d < 0 then "-inf" else "inf"
  | d == 0 && testBit (castDoubleToWord64 d) 63 = "-0.0"
  | otherwise    = show d ++ " (; 0x" ++ showHex (castDoubleToWord64 d :: Word64) " ;)"

--------------------------------------------------------------------------------
-- TypeScript .d.ts & Zero-Dependency ES-Module Wrapper
--------------------------------------------------------------------------------

tsType :: KType -> String
tsType KBool         = "boolean"
tsType KI32          = "number"
tsType KI64          = "bigint"
tsType (KFixed64 _)  = "bigint"
tsType KF64          = "number"
tsType (KEnum nm _)  = nm

renderTsDecl :: KernelSpec -> String
renderTsDecl spec =
  let name = ksName spec
      enumBlocks = concatMap renderTsEnum (ksEnums spec)
      inProps  = [ "  " ++ kfName f ++ ": " ++ tsType (kfType f) ++ ";" | f <- ksInputs spec ]
      outProps = [ "  " ++ koName o ++ ": " ++ tsType (koType o) ++ ";" | o <- ksOutputs spec ]
      stProps  = [ "  " ++ krName r ++ ": " ++ tsType (krType r) ++ ";" | r <- ksRegs spec ]
  in unlines $
       [ "// Generated by AFSM.Codegen.Wasm — DO NOT EDIT"
       , ""
       ]
       ++ (if null enumBlocks then [] else [enumBlocks])
       ++ [ "export interface " ++ name ++ "Input {" ]
       ++ inProps
       ++ [ "}"
          , ""
          , "export interface " ++ name ++ "Output {"
          ]
       ++ outProps
       ++ [ "}"
          , ""
          , "export interface " ++ name ++ "State {"
          ]
       ++ stProps
       ++ [ "}"
          , ""
          , "export interface " ++ name ++ "Instance {"
          , "  init(): void;"
          , "  step(input: " ++ name ++ "Input): " ++ name ++ "Output;"
          , "  getState(): " ++ name ++ "State;"
          , "  snapshot(): Uint8Array;"
          , "  restore(bytes: Uint8Array): void;"
          , "  readonly stateBytes: number;"
          , "}"
          , ""
          , "export declare function create" ++ name ++ "(wasmBytes: BufferSource): Promise<" ++ name ++ "Instance>;"
          ]

renderTsEnum :: (String, [String]) -> String
renderTsEnum (eName, ctors) =
  let entries = [ "  readonly " ++ c ++ ": " ++ show idx ++ ";" | (idx, c) <- zip [(0 :: Int) ..] ctors ]
      unionTy = concatWith " | " [ show idx | (idx, _) <- zip [(0 :: Int) ..] ctors ]
  in unlines $
       [ "export declare const " ++ eName ++ ": {" ]
       ++ entries
       ++ [ "};"
          , "export type " ++ eName ++ " = " ++ unionTy ++ ";"
          ]

renderJsWrapper :: KernelSpec -> WasmLayout -> String
renderJsWrapper spec layout =
  let name = ksName spec
      enumConsts = concatMap renderJsEnum (ksEnums spec)
      writeIns   = [ "      " ++ jsWrite "inPtr" f "input" | f <- wlInFields layout ]
      readOuts   = [ "        " ++ wfName f ++ ": " ++ jsRead "outPtr" f ++ "," | f <- wlOutFields layout ]
      readSts    = [ "        " ++ wfName f ++ ": " ++ jsRead "statePtr" f ++ "," | f <- wlStateFields layout ]
  in unlines $
       [ "// Generated by AFSM.Codegen.Wasm — DO NOT EDIT"
       , ""
       ]
       ++ (if null enumConsts then [] else [enumConsts])
       ++ [ "export async function create" ++ name ++ "(wasmBytes) {"
          , "  const { instance } = await WebAssembly.instantiate(wasmBytes, {});"
          , "  const exp = instance.exports;"
          , "  const memory = exp.memory;"
          , "  const statePtr = exp.state_ptr();"
          , "  const stateBytes = exp.state_bytes();"
          , "  const inPtr = exp.in_ptr();"
          , "  const outPtr = exp.out_ptr();"
          , "  const view = new DataView(memory.buffer);"
          , "  exp.init();"
          , ""
          , "  return {"
          , "    stateBytes,"
          , "    init() {"
          , "      exp.init();"
          , "    },"
          , "    step(input) {"
          ]
       ++ writeIns
       ++ [ "      exp.step();"
          , "      return {"
          ]
       ++ readOuts
       ++ [ "      };"
          , "    },"
          , "    getState() {"
          , "      return {"
          ]
       ++ readSts
       ++ [ "      };"
          , "    },"
          , "    snapshot() {"
          , "      return new Uint8Array(memory.buffer, statePtr, stateBytes).slice();"
          , "    },"
          , "    restore(bytes) {"
          , "      if (bytes.byteLength !== stateBytes) {"
          , "        throw new Error(`Snapshot size mismatch: expected ${stateBytes}, got ${bytes.byteLength}`);"
          , "      }"
          , "      new Uint8Array(memory.buffer, statePtr, stateBytes).set(bytes);"
          , "    },"
          , "  };"
          , "}"
          ]

renderJsEnum :: (String, [String]) -> String
renderJsEnum (eName, ctors) =
  let entries = [ "  " ++ c ++ ": " ++ show idx ++ "," | (idx, c) <- zip [(0 :: Int) ..] ctors ]
  in unlines $ ["export const " ++ eName ++ " = Object.freeze({"] ++ entries ++ ["});"]

jsWrite :: String -> WasmFieldLayout -> String -> String
jsWrite basePtr f obj =
  let off = basePtr ++ " + " ++ show (wfOffset f)
      val = obj ++ "." ++ wfName f
  in case wfType f of
       KBool        -> "view.setInt32(" ++ off ++ ", " ++ val ++ " ? 1 : 0, true);"
       KI32         -> "view.setInt32(" ++ off ++ ", " ++ val ++ " | 0, true);"
       KEnum _ _    -> "view.setInt32(" ++ off ++ ", " ++ val ++ " | 0, true);"
       KI64         -> "view.setBigInt64(" ++ off ++ ", BigInt(" ++ val ++ "), true);"
       KFixed64 _   -> "view.setBigInt64(" ++ off ++ ", BigInt(" ++ val ++ "), true);"
       KF64         -> "view.setFloat64(" ++ off ++ ", " ++ val ++ ", true);"

jsRead :: String -> WasmFieldLayout -> String
jsRead basePtr f =
  let off = basePtr ++ " + " ++ show (wfOffset f)
  in case wfType f of
       KBool        -> "(view.getInt32(" ++ off ++ ", true) !== 0)"
       KI32         -> "view.getInt32(" ++ off ++ ", true)"
       KEnum _ _    -> "view.getInt32(" ++ off ++ ", true)"
       KI64         -> "view.getBigInt64(" ++ off ++ ", true)"
       KFixed64 _   -> "view.getBigInt64(" ++ off ++ ", true)"
       KF64         -> "view.getFloat64(" ++ off ++ ", true)"

concatWith :: String -> [String] -> String
concatWith _ []       = ""
concatWith _ [x]      = x
concatWith sep (x:xs) = x ++ sep ++ concatWith sep xs
