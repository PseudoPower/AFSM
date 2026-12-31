-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Codegen.C99
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Zero-UB, zero-allocation ISO C99 code generator for 'KernelSpec'.
--
-- === Generated Guarantees
--
-- * Emits @#pragma STDC FP_CONTRACT OFF@ to forbid FMA contraction drift.
-- * Pure ISO C99 (@<stdint.h>@, @<stdbool.h>@, @<stddef.h>@, @<string.h>@):
--   zero @malloc@, zero @<math.h>@, zero @__int128@ extensions.
-- * Compiles cleanly under @gcc -std=c99 -pedantic -Wall -Wextra -Werror@.
-- * Flat, POD, @memcpy@-snapshottable @<Name>_State@ struct enabling O(1)
--   rollback and deterministic serialization.
-- * Bit-exact parity with "AFSM.Kernel", "AFSM.Codegen.Rust", and
--   "AFSM.Codegen.Wasm" on all wrapping, saturating, division, shift,
--   64-bit fixed-point, and IEEE-754 floating-point edge cases.
--
-- === Freestanding profile ('c99Freestanding')
--
-- For bare-metal / dynamically loaded targets built with
-- @-ffreestanding -nostdlib@ (e.g. ESP32 ELF apps whose loader only resolves a
-- small allowlist of compiler-runtime symbols), the freestanding profile emits
-- code whose only possible external references are @__udivdi3@ / @__umoddi3@
-- (unsigned 64-bit division) and the soft-float double helpers
-- (@__adddf3@, @__subdf3@, @__muldf3@, @__divdf3@, @__floatsidf@, and the
-- @__eqdf2@ family). Concretely it:
--
-- * omits @\<string.h\>@: no @memcpy@ / @memset@ (bit casts use exact
--   arithmetic or unions; state zeroing uses a @volatile@ byte loop that the
--   optimiser cannot turn back into @memset@);
-- * lowers signed 64-bit quotient / remainder to unsigned magnitude division
--   (no @__divdi3@ / @__moddi3@);
-- * lowers variable 64-bit shifts to 32-bit half-word shifts
--   (no @__ashldi3@ / @__lshrdi3@ / @__ashrdi3@);
-- * converts @int64_t@ to @double@ via two exact 32-bit halves and a single
--   correctly rounded addition (no @__floatdidf@), preserving bit-exactness;
-- * performs every loop store into memories (initialisation, @forall@ write
--   ports) through @volatile@ pointers so GCC's loop-idiom recognition cannot
--   synthesise @memset@ / @memcpy@ calls at any optimisation level.
--
-- === Kernel IR v2 (memories, ROMs, write ports, folds)
--
-- * Each memory @mem m : T[N]@ is a field @T m[N];@ of @\<Name\>_State@
--   (after the registers), so the state stays a flat POD snapshot. Reads go
--   through a total helper @afsm_mem_rd_m(st, i)@ returning the declared
--   default when @i@ is out of bounds.
-- * ROMs are file-scope @static const@ tables (@f64@ tables hold IEEE-754
--   bit patterns) read through @afsm_rom_rd_r(i)@.
-- * Folds compile to @static@ helper functions (one per fold, taking the
--   state, the inputs and the free wires / locals as parameters) containing
--   a plain @for@ loop, so nested folds and laziness under @?:@ are preserved.
-- * Write ports: single ports are evaluated into @const@ temporaries
--   (@wpK_en@, @wpK_idx@, @wpK_val@) before any state is modified; a
--   @forall@ port is either evaluated directly inside its commit loop (when it
--   reads no memory written by itself or an earlier port, see
--   'kernelWriteModes') or precomputed into a stack buffer of @hi - lo@
--   entries. Memory writes commit in declaration order, then registers.
-- * Hosted output for kernels without v2 features is byte-identical to the
--   previous generator.
-----------------------------------------------------------------------------

module AFSM.Codegen.C99
  ( C99Output(..)
  , C99Options(..)
  , defaultC99Options
  , freestandingC99Options
  , emitC99
  , emitC99With
  , emitC99WithValidation
  ) where

import Control.Monad (zipWithM)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.State.Strict (StateT, runStateT, get, put)
import Data.Char (toLower, toUpper)
import Data.Int (Int32, Int64)
import Data.List (intercalate)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import Numeric (showHex)

import AFSM.Kernel

-- | Generated ISO C99 header and source pair for a 'KernelSpec'.
data C99Output = C99Output
  { c99HeaderName :: !String
  , c99SourceName :: !String
  , c99Header     :: !String
  , c99Source     :: !String
  } deriving (Eq, Show)

-- | C99 code generation options.
data C99Options = C99Options
  { c99Freestanding :: !Bool
    -- ^ Emit libc-free code that avoids @memcpy@ / @memset@ and the 64-bit
    -- signed division, variable shift, and @int64 -> double@ compiler-runtime
    -- helpers (see the module header). Semantics are bit-identical.
  } deriving (Eq, Show)

-- | Hosted ISO C99 (the historical output of 'emitC99').
defaultC99Options :: C99Options
defaultC99Options = C99Options { c99Freestanding = False }

-- | Freestanding, libc-free ISO C99 (e.g. ESP32 @-nostdlib@ ELF apps).
freestandingC99Options :: C99Options
freestandingC99Options = C99Options { c99Freestanding = True }

-- | Validate and compile a 'KernelSpec' into hosted ISO C99 @.h@ and @.c@ files.
emitC99 :: KernelSpec -> Either [String] C99Output
emitC99 = emitC99With defaultC99Options

-- | Validate and compile a 'KernelSpec' into ISO C99 with explicit 'C99Options'.
emitC99With :: C99Options -> KernelSpec -> Either [String] C99Output
emitC99With = emitC99WithValidation defaultValidateOptions

-- | 'emitC99With' validating with explicit 'KValidateOptions' (e.g. to raise
-- the state size cap for kernels with large memories).
emitC99WithValidation :: KValidateOptions -> C99Options -> KernelSpec -> Either [String] C99Output
emitC99WithValidation vopts opts rawSpec = do
  spec <- validateKernelWith vopts rawSpec
  let name      = ksName spec
      lowerName = map toLower name
      upperName = map toUpper name
      hName     = lowerName ++ ".h"
      cName     = lowerName ++ ".c"
  hdr <- renderHeader spec name lowerName upperName
  src <- renderSource opts spec name lowerName hName
  Right C99Output
    { c99HeaderName = hName
    , c99SourceName = cName
    , c99Header     = hdr
    , c99Source     = src
    }

--------------------------------------------------------------------------------
-- Header Generation
--------------------------------------------------------------------------------

renderHeader :: KernelSpec -> String -> String -> String -> Either [String] String
renderHeader spec name lowerName upperName =
  let guardName = "AFSM_KERNEL_" ++ upperName ++ "_H"
      enumsBlock = concatMap (renderEnum name) (ksEnums spec)
      stateFields =
        if null (ksRegs spec) && null (ksMems spec)
          then ["  uint8_t _unused;"]
          else [ "  " ++ cType name (krType r) ++ " " ++ krName r ++ ";" | r <- ksRegs spec ]
               ++ [ "  " ++ cType name (kmType m) ++ " " ++ kmName m ++ "[" ++ show (kmSize m) ++ "];" | m <- ksMems spec ]
      inFields =
        if null (ksInputs spec)
          then ["  uint8_t _unused;"]
          else [ "  " ++ cType name (kfType f) ++ " " ++ kfName f ++ ";" | f <- ksInputs spec ]
      outFields =
        if null (ksOutputs spec)
          then ["  uint8_t _unused;"]
          else [ "  " ++ cType name (koType o) ++ " " ++ koName o ++ ";" | o <- ksOutputs spec ]
  in Right $ unlines $
       [ "/* Generated by AFSM.Codegen.C99 — DO NOT EDIT */"
       , "#ifndef " ++ guardName
       , "#define " ++ guardName
       , ""
       , "#include <stdbool.h>"
       , "#include <stddef.h>"
       , "#include <stdint.h>"
       , ""
       , "#ifdef __cplusplus"
       , "extern \"C\" {"
       , "#endif"
       , ""
       ]
       ++ (if null enumsBlock then [] else [enumsBlock])
       ++ [ "typedef struct " ++ name ++ "_State {" ]
       ++ stateFields
       ++ [ "} " ++ name ++ "_State;"
          , ""
          , "typedef struct " ++ name ++ "_Input {"
          ]
       ++ inFields
       ++ [ "} " ++ name ++ "_Input;"
          , ""
          , "typedef struct " ++ name ++ "_Output {"
          ]
       ++ outFields
       ++ [ "} " ++ name ++ "_Output;"
          , ""
          , "size_t " ++ lowerName ++ "_snapshot_size(void);"
          , "void " ++ lowerName ++ "_init(" ++ name ++ "_State *st);"
          , "void " ++ lowerName ++ "_step(" ++ name ++ "_State *st, const " ++ name ++ "_Input *in, " ++ name ++ "_Output *out);"
          , ""
          , "#ifdef __cplusplus"
          , "}"
          , "#endif"
          , ""
          , "#endif /* " ++ guardName ++ " */"
          ]

renderEnum :: String -> (String, [String]) -> String
renderEnum kName (eName, ctors) =
  let prefix = kName ++ "_" ++ eName
      items  = [ "  " ++ prefix ++ "_" ++ c ++ " = " ++ show idx ++ (if idx == length ctors - 1 then "" else ",")
               | (idx, c) <- zip [(0 :: Int) ..] ctors
               ]
  in unlines $
       [ "typedef int32_t " ++ prefix ++ ";"
       , "enum {"
       ] ++ items ++ ["};"]

cType :: String -> KType -> String
cType _ KBool          = "bool"
cType _ KI32           = "int32_t"
cType _ KI64           = "int64_t"
cType _ (KFixed64 _)   = "int64_t"
cType _ KF64           = "double"
cType k (KEnum eName _) = k ++ "_" ++ eName

--------------------------------------------------------------------------------
-- Source Generation
--------------------------------------------------------------------------------

-- | Code generation monad: fresh fold helper names and accumulated helper
-- function definitions (in dependency order, reversed).
data CGState = CGState
  { cgNextFold :: !Int
  , cgHelpers  :: [String]
  }

type CG = StateT CGState (Either [String])

-- | Expression rendering context.
data Ctx = Ctx
  { cxOpts   :: !C99Options
  , cxSpec   :: !KernelSpec
  , cxName   :: !String
  , cxLocals :: !(Map String KType)
  }

cgFail :: [String] -> CG a
cgFail = lift . Left

renderSource :: C99Options -> KernelSpec -> String -> String -> String -> Either [String] String
renderSource opts spec name lowerName hName = do
  let ctx0 = Ctx opts spec name Map.empty
      gen = do
        wl <- mapM (renderWire ctx0) (ksWires spec)
        ol <- mapM (renderOut ctx0) (ksOutputs spec)
        rl <- mapM (renderRegNext ctx0) (ksRegs spec)
        ports <- zipWithM (renderPort ctx0) [0 :: Int ..] (zip (kernelWriteModes spec) (ksWrites spec))
        pure (wl, ol, rl, concatMap fst ports, concatMap snd ports)
  ((wireLines, outLines, regLines, portEvalLines, portCommitLines), cgst) <- runStateT gen (CGState 0 [])
  let initLines =
        if null (ksRegs spec) && null (ksMems spec)
          then ["  st->_unused = 0U;"]
          else [ "  st->" ++ krName r ++ " = " ++ renderLit name (krInit r) ++ ";" | r <- ksRegs spec ]
               ++ concatMap (memInitLines freestanding name) (ksMems spec)
      commitLines =
        if null (ksRegs spec)
          then []
          else [ "  st->" ++ krName r ++ " = next_" ++ krName r ++ ";" | r <- ksRegs spec ]
      freestanding = c99Freestanding opts
      -- Zero padding bytes too, so memcmp / byte snapshots are deterministic.
      zeroLines
        | freestanding =
            [ "  {"
            , "    volatile unsigned char *afsm_p = (volatile unsigned char *)st;"
            , "    size_t afsm_i;"
            , "    for (afsm_i = 0; afsm_i < sizeof(*st); ++afsm_i) afsm_p[afsm_i] = 0U;"
            , "  }"
            ]
        | otherwise = ["  memset(st, 0, sizeof(*st));"]
      unusedGuards =
        [ "  (void)st;" | null (ksRegs spec) ]
        ++ [ "  (void)in;" | null (ksInputs spec) ]
        ++ [ "  (void)out;" | null (ksOutputs spec) ]
      arrayHelpers =
        concatMap (romHelperLines name) (ksRoms spec)
        ++ concatMap (memHelperLines name) (ksMems spec)
      foldHelpers = reverse (cgHelpers cgst)
  Right $ unlines $
    [ "/* Generated by AFSM.Codegen.C99 — DO NOT EDIT */"
    , "#if defined(__clang__) || !defined(__GNUC__)"
    , "#pragma STDC FP_CONTRACT OFF"
    , "#endif"
    , ""
    , "#include \"" ++ hName ++ "\""
    ]
    ++ (if freestanding then [] else ["#include <string.h>"])
    ++ [ ""
       , c99RuntimeHelpers freestanding
       ]
    ++ (if null arrayHelpers then [] else ["/* Kernel IR v2: ROM tables and total memory / ROM reads */"] ++ arrayHelpers)
    ++ (if null foldHelpers then [] else ["/* Kernel IR v2: bounded folds */"] ++ foldHelpers)
    ++ [ "size_t " ++ lowerName ++ "_snapshot_size(void) {"
       , "  return sizeof(" ++ name ++ "_State);"
       , "}"
       , ""
       , "void " ++ lowerName ++ "_init(" ++ name ++ "_State *st) {"
       ]
    ++ zeroLines
    ++ initLines
    ++ [ "}"
       , ""
       , "void " ++ lowerName ++ "_step(" ++ name ++ "_State *st, const " ++ name ++ "_Input *in, " ++ name ++ "_Output *out) {"
       ]
    ++ unusedGuards
    ++ (if null wireLines then [] else ["  /* Phase 1: acyclic combinational wires */"] ++ wireLines)
    ++ (if null outLines then [] else ["  /* Phase 2a: outputs */"] ++ outLines)
    ++ (if null regLines then [] else ["  /* Phase 2b: synchronous next-register values */"] ++ regLines)
    ++ (if null portEvalLines then [] else ["  /* Phase 2b': write-port enables / indices / values (pre-tick state) */"] ++ portEvalLines)
    ++ (if null portCommitLines then [] else ["  /* Phase 2c': memory write commit (declaration order, later writes win) */"] ++ portCommitLines)
    ++ (if null commitLines then [] else ["  /* Phase 2c: atomic state commit */"] ++ commitLines)
    ++ ["}"]

renderWire :: Ctx -> KWireDecl -> CG String
renderWire ctx w = do
  e <- renderExpr ctx (kwExpr w)
  pure ("  const " ++ cType (cxName ctx) (kwType w) ++ " w_" ++ kwName w ++ " = " ++ e ++ ";")

renderOut :: Ctx -> KOutDecl -> CG String
renderOut ctx o = do
  e <- renderExpr ctx (koExpr o)
  pure ("  out->" ++ koName o ++ " = " ++ e ++ ";")

renderRegNext :: Ctx -> KRegDecl -> CG String
renderRegNext ctx r = do
  e <- renderExpr ctx (krNext r)
  pure ("  const " ++ cType (cxName ctx) (krType r) ++ " next_" ++ krName r ++ " = " ++ e ++ ";")

-- | Element literal usable in a static initialiser (@f64@ as raw bits).
cStaticElem :: String -> KVal -> String
cStaticElem _ (VF64 d) = "0x" ++ showHexWord64 (castDoubleToWord64 d) ++ "ULL"
cStaticElem k v        = renderLit k v

-- | Storage type of a static table (@f64@ tables hold bit patterns).
cStaticType :: String -> KType -> String
cStaticType _ KF64 = "uint64_t"
cStaticType k t    = cType k t

cStaticRead :: KType -> String -> String
cStaticRead KF64 x = "afsm_bits_to_f64(" ++ x ++ ")"
cStaticRead _ x    = x

staticTable :: String -> KType -> String -> [KVal] -> [String]
staticTable k t tbl vals =
  [ "static const " ++ cStaticType k t ++ " " ++ tbl ++ "[" ++ show (length vals) ++ "] = {" ]
  ++ [ "  " ++ intercalate ", " (map (cStaticElem k) chunk) ++ "," | chunk <- chunksOf 8 vals ]
  ++ [ "};" ]

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (a, b) = splitAt n xs in a : chunksOf n b

romHelperLines :: String -> KRomDecl -> [String]
romHelperLines k r =
  let nm = kroName r
      t  = kroType r
      n  = length (kroValues r)
  in staticTable k t ("afsm_rom_" ++ nm) (kroValues r)
     ++ [ "static inline " ++ cType k t ++ " afsm_rom_rd_" ++ nm ++ "(int32_t i) {"
        , "  return (i >= 0 && i < " ++ cI32Lit (fromIntegral n) ++ ") ? "
            ++ cStaticRead t ("afsm_rom_" ++ nm ++ "[i]") ++ " : " ++ renderLit k (kroDefault r) ++ ";"
        , "}"
        , ""
        ]

memHelperLines :: String -> KMemDecl -> [String]
memHelperLines k m =
  let nm = kmName m
      t  = kmType m
  in (case kmInit m of
        KMemList vs -> staticTable k t ("afsm_init_" ++ nm) vs
        KMemFill _  -> [])
     ++ [ "static inline " ++ cType k t ++ " afsm_mem_rd_" ++ nm ++ "(const " ++ k ++ "_State *st, int32_t i) {"
        , "  return (i >= 0 && i < " ++ cI32Lit (fromIntegral (kmSize m)) ++ ") ? st->" ++ nm ++ "[i] : "
            ++ renderLit k (kmDefault m) ++ ";"
        , "}"
        , ""
        ]

-- | Is a value all-zero bits (already established by zeroing the state)?
isZeroBits :: KVal -> Bool
isZeroBits (VBool b)       = not b
isZeroBits (VI32 n)        = n == 0
isZeroBits (VI64 n)        = n == 0
isZeroBits (VFixed64 _ n)  = n == 0
isZeroBits (VF64 d)        = castDoubleToWord64 d == 0
isZeroBits (VEnum _ t)     = t == 0

-- | Loop-store target pointer for memory @m@ (@volatile@ when freestanding).
storePtrDecl :: Bool -> String -> KMemDecl -> String
storePtrDecl freestanding k m =
  (if freestanding then "volatile " else "") ++ cType k (kmType m) ++ " *afsm_p = st->" ++ kmName m ++ ";"

memInitLines :: Bool -> String -> KMemDecl -> [String]
memInitLines freestanding k m =
  let n = cI32Lit (fromIntegral (kmSize m))
      loop rhs =
        [ "  {"
        , "    " ++ storePtrDecl freestanding k m
        , "    int32_t afsm_i;"
        , "    for (afsm_i = 0; afsm_i < " ++ n ++ "; ++afsm_i) afsm_p[afsm_i] = " ++ rhs ++ ";"
        , "  }"
        ]
  in case kmInit m of
       KMemFill v
         | isZeroBits v -> []
         | otherwise    -> loop (renderLit k v)
       KMemList _ -> loop (cStaticRead (kmType m) ("afsm_init_" ++ kmName m ++ "[afsm_i]"))

-- | Lines evaluating (phase 2b') and committing (phase 2c') one write port.
renderPort :: Ctx -> Int -> (KWriteMode, KWritePort) -> CG ([String], [String])
renderPort ctx k (mode, p) = do
  let spec = cxSpec ctx
      kName = cxName ctx
      freestanding = c99Freestanding (cxOpts ctx)
  m <- case [ md | md <- ksMems spec, kmName md == kpMem p ] of
         (md : _) -> pure md
         []       -> cgFail ["C99 codegen: unknown mem '" ++ kpMem p ++ "'"]
  let t = cType kName (kmType m)
      n = cI32Lit (fromIntegral (kmSize m))
      wp = "wp" ++ show k
      inBounds ix = ix ++ " >= 0 && " ++ ix ++ " < " ++ n
  case (mode, kpRange p) of
    (_, Nothing) -> do
      en  <- renderExpr ctx (kpWhen p)
      idx <- renderExpr ctx (kpIdx p)
      val <- renderExpr ctx (kpVal p)
      pure ( [ "  const bool " ++ wp ++ "_en = " ++ en ++ ";"
             , "  const int32_t " ++ wp ++ "_idx = " ++ idx ++ ";"
             , "  const " ++ t ++ " " ++ wp ++ "_val = " ++ val ++ ";"
             ]
           , [ "  if (" ++ wp ++ "_en && " ++ inBounds (wp ++ "_idx") ++ ") st->" ++ kmName m ++ "[" ++ wp ++ "_idx] = " ++ wp ++ "_val;" ] )
    (_, Just (KRange _ lo hi)) | lo >= hi -> pure ([], [])
    (WriteLoopBuffered, Just (KRange v lo hi)) -> do
      let ctx' = ctx { cxLocals = Map.insert v KI32 (cxLocals ctx) }
          len  = toInteger hi - toInteger lo
          lv   = "l_" ++ v
      en  <- renderExpr ctx' (kpWhen p)
      idx <- renderExpr ctx' (kpIdx p)
      val <- renderExpr ctx' (kpVal p)
      pure ( [ "  " ++ (if freestanding then "volatile " else "") ++ "struct { bool en; int32_t idx; " ++ t ++ " val; } " ++ wp ++ "[" ++ show len ++ "];"
             , "  {"
             , "    int32_t " ++ lv ++ ";"
             , "    size_t afsm_j = 0U;"
             , "    for (" ++ lv ++ " = " ++ cI32Lit lo ++ "; " ++ lv ++ " < " ++ cI32Lit hi ++ "; ++" ++ lv ++ ", ++afsm_j) {"
             , "      " ++ wp ++ "[afsm_j].en = " ++ en ++ ";"
             , "      " ++ wp ++ "[afsm_j].idx = " ++ idx ++ ";"
             , "      " ++ wp ++ "[afsm_j].val = " ++ val ++ ";"
             , "    }"
             , "  }"
             ]
           , [ "  {"
             , "    " ++ storePtrDecl freestanding kName m
             , "    size_t afsm_j;"
             , "    for (afsm_j = 0U; afsm_j < " ++ show len ++ "U; ++afsm_j) {"
             , "      const int32_t afsm_ix = " ++ wp ++ "[afsm_j].idx;"
             , "      if (" ++ wp ++ "[afsm_j].en && " ++ inBounds "afsm_ix" ++ ") afsm_p[afsm_ix] = " ++ wp ++ "[afsm_j].val;"
             , "    }"
             , "  }"
             ] )
    (_, Just (KRange v lo hi)) -> do
      let ctx' = ctx { cxLocals = Map.insert v KI32 (cxLocals ctx) }
          lv   = "l_" ++ v
      en  <- renderExpr ctx' (kpWhen p)
      idx <- renderExpr ctx' (kpIdx p)
      val <- renderExpr ctx' (kpVal p)
      pure ( []
           , [ "  {"
             , "    " ++ storePtrDecl freestanding kName m
             , "    int32_t " ++ lv ++ ";"
             , "    for (" ++ lv ++ " = " ++ cI32Lit lo ++ "; " ++ lv ++ " < " ++ cI32Lit hi ++ "; ++" ++ lv ++ ") {"
             , "      if (" ++ en ++ ") {"
             , "        const int32_t afsm_ix = " ++ idx ++ ";"
             , "        if (" ++ inBounds "afsm_ix" ++ ") afsm_p[afsm_ix] = " ++ val ++ ";"
             , "      }"
             , "    }"
             , "  }"
             ] )

renderLit :: String -> KVal -> String
renderLit _ (VBool True)     = "true"
renderLit _ (VBool False)    = "false"
renderLit _ (VI32 n)         = cI32Lit n
renderLit _ (VI64 n)         = cI64Lit n
renderLit _ (VFixed64 _ raw) = cI64Lit raw
renderLit _ (VF64 d)         =
  let bits = castDoubleToWord64 d
  in "afsm_bits_to_f64(0x" ++ showHexWord64 bits ++ "ULL)"
renderLit k (VEnum e tag)    = "((" ++ k ++ "_" ++ e ++ ")" ++ cI32Lit tag ++ ")"

cI32Lit :: Int32 -> String
cI32Lit n
  | n == minBound = "(-2147483647 - 1)"
  | otherwise     = "(INT32_C(" ++ show n ++ "))"

cI64Lit :: Int64 -> String
cI64Lit n
  | n == minBound = "(-9223372036854775807LL - 1LL)"
  | otherwise     = "(INT64_C(" ++ show n ++ "))"

showHexWord64 :: Word64 -> String
showHexWord64 w =
  let h = showHex w ""
      pad = replicate (max 0 (16 - length h)) '0'
  in pad ++ h

renderExpr :: Ctx -> KExpr -> CG String
renderExpr ctx = go
  where
    opts  = cxOpts ctx
    spec  = cxSpec ctx
    kName = cxName ctx
    infer e = case typecheckExprWith spec (cxLocals ctx) e of
      Left err -> cgFail [err]
      Right t  -> pure t

    go (ELit v)  = pure (renderLit kName v)
    go (EIn nm)  = pure ("in->" ++ nm)
    go (EReg nm) = pure ("st->" ++ nm)
    go (EVar nm) = pure ("w_" ++ nm)
    go (EUnOp op x) = do
      tx <- infer x
      ex <- go x
      case op of
        OpNot      -> pure ("(!" ++ ex ++ ")")
        OpNegWrap  -> case tx of
          KI32       -> pure ("afsm_i32_neg_wrap(" ++ ex ++ ")")
          KI64       -> pure ("afsm_i64_neg_wrap(" ++ ex ++ ")")
          KFixed64 _ -> pure ("afsm_i64_neg_wrap(" ++ ex ++ ")")
          KF64       -> pure ("(-(" ++ ex ++ "))")
          _          -> cgFail ["C99 codegen: invalid OpNegWrap type " ++ show tx]
        OpNegSat   -> case tx of
          KI32       -> pure ("afsm_i32_neg_sat(" ++ ex ++ ")")
          KI64       -> pure ("afsm_i64_neg_sat(" ++ ex ++ ")")
          KFixed64 _ -> pure ("afsm_i64_neg_sat(" ++ ex ++ ")")
          KF64       -> pure ("(-(" ++ ex ++ "))")
          _          -> cgFail ["C99 codegen: invalid OpNegSat type " ++ show tx]
        OpAbsSat   -> case tx of
          KI32       -> pure ("afsm_i32_abs_sat(" ++ ex ++ ")")
          KI64       -> pure ("afsm_i64_abs_sat(" ++ ex ++ ")")
          KFixed64 _ -> pure ("afsm_i64_abs_sat(" ++ ex ++ ")")
          KF64       -> pure ("afsm_f64_abs(" ++ ex ++ ")")
          _          -> cgFail ["C99 codegen: invalid OpAbsSat type " ++ show tx]
        OpI32ToI64 -> pure ("((int64_t)(" ++ ex ++ "))")
        OpI64ToI32 -> pure ("afsm_i64_to_i32(" ++ ex ++ ")")
        OpI64ToF64
          | c99Freestanding opts -> pure ("afsm_i64_to_f64(" ++ ex ++ ")")
          | otherwise            -> pure ("((double)(" ++ ex ++ "))")
        OpEnumTag  -> pure ("((int32_t)(" ++ ex ++ "))")

    go (EBinOp op x y) = do
      tx <- infer x
      ex <- go x
      ey <- go y
      case op of
        OpAddWrap -> case tx of
          KI32       -> pure ("afsm_i32_add_wrap(" ++ ex ++ ", " ++ ey ++ ")")
          KI64       -> pure ("afsm_i64_add_wrap(" ++ ex ++ ", " ++ ey ++ ")")
          KFixed64 _ -> pure ("afsm_i64_add_wrap(" ++ ex ++ ", " ++ ey ++ ")")
          _          -> cgFail ["C99 codegen: invalid OpAddWrap type " ++ show tx]
        OpSubWrap -> case tx of
          KI32       -> pure ("afsm_i32_sub_wrap(" ++ ex ++ ", " ++ ey ++ ")")
          KI64       -> pure ("afsm_i64_sub_wrap(" ++ ex ++ ", " ++ ey ++ ")")
          KFixed64 _ -> pure ("afsm_i64_sub_wrap(" ++ ex ++ ", " ++ ey ++ ")")
          _          -> cgFail ["C99 codegen: invalid OpSubWrap type " ++ show tx]
        OpMulWrap -> case tx of
          KI32 -> pure ("afsm_i32_mul_wrap(" ++ ex ++ ", " ++ ey ++ ")")
          KI64 -> pure ("afsm_i64_mul_wrap(" ++ ex ++ ", " ++ ey ++ ")")
          _    -> cgFail ["C99 codegen: invalid OpMulWrap type " ++ show tx]
        OpAddSat -> case tx of
          KI32       -> pure ("afsm_i32_add_sat(" ++ ex ++ ", " ++ ey ++ ")")
          KI64       -> pure ("afsm_i64_add_sat(" ++ ex ++ ", " ++ ey ++ ")")
          KFixed64 _ -> pure ("afsm_i64_add_sat(" ++ ex ++ ", " ++ ey ++ ")")
          _          -> cgFail ["C99 codegen: invalid OpAddSat type " ++ show tx]
        OpSubSat -> case tx of
          KI32       -> pure ("afsm_i32_sub_sat(" ++ ex ++ ", " ++ ey ++ ")")
          KI64       -> pure ("afsm_i64_sub_sat(" ++ ex ++ ", " ++ ey ++ ")")
          KFixed64 _ -> pure ("afsm_i64_sub_sat(" ++ ex ++ ", " ++ ey ++ ")")
          _          -> cgFail ["C99 codegen: invalid OpSubSat type " ++ show tx]
        OpMulSat -> case tx of
          KI32 -> pure ("afsm_i32_mul_sat(" ++ ex ++ ", " ++ ey ++ ")")
          KI64 -> pure ("afsm_i64_mul_sat(" ++ ex ++ ", " ++ ey ++ ")")
          _    -> cgFail ["C99 codegen: invalid OpMulSat type " ++ show tx]
        OpSafeQuot -> case tx of
          KI32 -> pure ("afsm_i32_safe_quot(" ++ ex ++ ", " ++ ey ++ ")")
          KI64 -> pure ("afsm_i64_safe_quot(" ++ ex ++ ", " ++ ey ++ ")")
          _    -> cgFail ["C99 codegen: invalid OpSafeQuot type " ++ show tx]
        OpSafeRem -> case tx of
          KI32 -> pure ("afsm_i32_safe_rem(" ++ ex ++ ", " ++ ey ++ ")")
          KI64 -> pure ("afsm_i64_safe_rem(" ++ ex ++ ", " ++ ey ++ ")")
          _    -> cgFail ["C99 codegen: invalid OpSafeRem type " ++ show tx]
        OpBitAnd -> case tx of
          KI32 -> pure ("afsm_u32_to_i32(((uint32_t)(" ++ ex ++ ")) & ((uint32_t)(" ++ ey ++ ")))")
          KI64 -> pure ("afsm_u64_to_i64(((uint64_t)(" ++ ex ++ ")) & ((uint64_t)(" ++ ey ++ ")))")
          _    -> cgFail ["C99 codegen: invalid OpBitAnd type " ++ show tx]
        OpBitOr -> case tx of
          KI32 -> pure ("afsm_u32_to_i32(((uint32_t)(" ++ ex ++ ")) | ((uint32_t)(" ++ ey ++ ")))")
          KI64 -> pure ("afsm_u64_to_i64(((uint64_t)(" ++ ex ++ ")) | ((uint64_t)(" ++ ey ++ ")))")
          _    -> cgFail ["C99 codegen: invalid OpBitOr type " ++ show tx]
        OpBitXor -> case tx of
          KI32 -> pure ("afsm_u32_to_i32(((uint32_t)(" ++ ex ++ ")) ^ ((uint32_t)(" ++ ey ++ ")))")
          KI64 -> pure ("afsm_u64_to_i64(((uint64_t)(" ++ ex ++ ")) ^ ((uint64_t)(" ++ ey ++ ")))")
          _    -> cgFail ["C99 codegen: invalid OpBitXor type " ++ show tx]
        OpShl -> case tx of
          KI32 -> pure ("afsm_i32_shl(" ++ ex ++ ", " ++ ey ++ ")")
          KI64 -> pure ("afsm_i64_shl(" ++ ex ++ ", " ++ ey ++ ")")
          _    -> cgFail ["C99 codegen: invalid OpShl type " ++ show tx]
        OpShrLogical -> case tx of
          KI32 -> pure ("afsm_i32_shr_logical(" ++ ex ++ ", " ++ ey ++ ")")
          KI64 -> pure ("afsm_i64_shr_logical(" ++ ex ++ ", " ++ ey ++ ")")
          _    -> cgFail ["C99 codegen: invalid OpShrLogical type " ++ show tx]
        OpShrArith -> case tx of
          KI32 -> pure ("afsm_i32_shr_arith(" ++ ex ++ ", " ++ ey ++ ")")
          KI64 -> pure ("afsm_i64_shr_arith(" ++ ex ++ ", " ++ ey ++ ")")
          _    -> cgFail ["C99 codegen: invalid OpShrArith type " ++ show tx]
        OpFixedMulSat sc ->
          pure ("afsm_fixed_mul_sat(" ++ ex ++ ", " ++ ey ++ ", " ++ cI64Lit sc ++ ")")
        OpFAdd -> pure ("((" ++ ex ++ ") + (" ++ ey ++ "))")
        OpFSub -> pure ("((" ++ ex ++ ") - (" ++ ey ++ "))")
        OpFMul -> pure ("((" ++ ex ++ ") * (" ++ ey ++ "))")
        OpFDiv -> pure ("((" ++ ex ++ ") / (" ++ ey ++ "))")
        _ | c99Freestanding opts, tx == KF64, Just fn <- lookup op freestandingF64Cmp ->
              pure (fn ++ "(" ++ ex ++ ", " ++ ey ++ ")")
        OpMin  -> case tx of
          KI32       -> pure ("afsm_i32_min(" ++ ex ++ ", " ++ ey ++ ")")
          KI64       -> pure ("afsm_i64_min(" ++ ex ++ ", " ++ ey ++ ")")
          KFixed64 _ -> pure ("afsm_i64_min(" ++ ex ++ ", " ++ ey ++ ")")
          KF64       -> pure ("afsm_f64_min(" ++ ex ++ ", " ++ ey ++ ")")
          _          -> cgFail ["C99 codegen: invalid OpMin type " ++ show tx]
        OpMax  -> case tx of
          KI32       -> pure ("afsm_i32_max(" ++ ex ++ ", " ++ ey ++ ")")
          KI64       -> pure ("afsm_i64_max(" ++ ex ++ ", " ++ ey ++ ")")
          KFixed64 _ -> pure ("afsm_i64_max(" ++ ex ++ ", " ++ ey ++ ")")
          KF64       -> pure ("afsm_f64_max(" ++ ex ++ ", " ++ ey ++ ")")
          _          -> cgFail ["C99 codegen: invalid OpMax type " ++ show tx]
        OpEq  -> pure ("((" ++ ex ++ ") == (" ++ ey ++ "))")
        OpNe  -> pure ("((" ++ ex ++ ") != (" ++ ey ++ "))")
        OpLt  -> pure ("((" ++ ex ++ ") < (" ++ ey ++ "))")
        OpLe  -> pure ("((" ++ ex ++ ") <= (" ++ ey ++ "))")
        OpGt  -> pure ("((" ++ ex ++ ") > (" ++ ey ++ "))")
        OpGe  -> pure ("((" ++ ex ++ ") >= (" ++ ey ++ "))")
        OpAnd -> pure ("((" ++ ex ++ ") && (" ++ ey ++ "))")
        OpOr  -> pure ("((" ++ ex ++ ") || (" ++ ey ++ "))")

    go (EIf c t f) = do
      ec <- go c
      et <- go t
      ef <- go f
      pure ("((" ++ ec ++ ") ? (" ++ et ++ ") : (" ++ ef ++ "))")

    go (EClamp x lo hi) = go (EBinOp OpMin (EBinOp OpMax x lo) hi)

    go (EMemRead m ix) = do
      ei <- go ix
      pure ("afsm_mem_rd_" ++ m ++ "(st, " ++ ei ++ ")")
    go (ERomRead r ix) = do
      ei <- go ix
      pure ("afsm_rom_rd_" ++ r ++ "(" ++ ei ++ ")")
    go (ELocal nm) = pure ("l_" ++ nm)
    go e@(EFold (KRange v lo hi) acc accT ini body) = do
      let locals   = cxLocals ctx
          freeLs   = Set.toAscList (exprFreeLocals e)
          freeWs   = Set.toAscList (exprWireDeps e)
          wireTys  = Map.fromList [ (kwName w, kwType w) | w <- ksWires spec ]
          ctxBody  = ctx { cxLocals = Map.insert acc accT (Map.insert v KI32 locals) }
      wParams <- mapM (\w -> maybe (cgFail ["C99 codegen: unknown wire '" ++ w ++ "' in fold"])
                                   (\t -> pure (cType kName t ++ " w_" ++ w)) (Map.lookup w wireTys)) freeWs
      lParams <- mapM (\l -> maybe (cgFail ["C99 codegen: unbound local '" ++ l ++ "' in fold"])
                                   (\t -> pure (cType kName t ++ " l_" ++ l)) (Map.lookup l locals)) freeLs
      eInit <- go ini
      eBody <- renderExpr ctxBody body
      st0 <- get
      let k   = cgNextFold st0
          fn  = "afsm_fold_" ++ show k
          tyS = cType kName accT
          lv  = "l_" ++ v
          la  = "l_" ++ acc
          params = intercalate ", " ([ "const " ++ kName ++ "_State *st", "const " ++ kName ++ "_Input *in" ] ++ wParams ++ lParams)
          def = unlines
            [ "static " ++ tyS ++ " " ++ fn ++ "(" ++ params ++ ") {"
            , "  " ++ tyS ++ " " ++ la ++ " = " ++ eInit ++ ";"
            , "  int32_t " ++ lv ++ ";"
            , "  (void)st;"
            , "  (void)in;"
            , "  for (" ++ lv ++ " = " ++ cI32Lit lo ++ "; " ++ lv ++ " < " ++ cI32Lit hi ++ "; ++" ++ lv ++ ") {"
            , "    " ++ la ++ " = " ++ eBody ++ ";"
            , "  }"
            , "  return " ++ la ++ ";"
            , "}"
            ]
      put st0 { cgNextFold = k + 1, cgHelpers = def : cgHelpers st0 }
      pure (fn ++ "(" ++ intercalate ", " (["st", "in"] ++ map ("w_" ++) freeWs ++ map ("l_" ++) freeLs) ++ ")")

-- | Freestanding f64 comparison / min / max helpers (pure integer IEEE-754
-- bit-pattern logic; no @__ltdf2@-family libcalls).
freestandingF64Cmp :: [(KBinOp, String)]
freestandingF64Cmp =
  [ (OpEq, "afsm_f64_eq"), (OpNe, "afsm_f64_ne")
  , (OpLt, "afsm_f64_lt"), (OpLe, "afsm_f64_le")
  , (OpGt, "afsm_f64_gt"), (OpGe, "afsm_f64_ge")
  , (OpMin, "afsm_f64_min"), (OpMax, "afsm_f64_max")
  ]

--------------------------------------------------------------------------------
-- Pure ISO C99 Zero-UB Runtime Helpers
--------------------------------------------------------------------------------

c99RuntimeHelpers :: Bool -> String
c99RuntimeHelpers freestanding = unlines $
  [ "#define AFSM_I32_MIN (-2147483647 - 1)"
  , "#define AFSM_I32_MAX (2147483647)"
  , "#define AFSM_I64_MIN (-9223372036854775807LL - 1LL)"
  , "#define AFSM_I64_MAX (9223372036854775807LL)"
  , ""
  ]
  ++ (if freestanding then freestandingCastHelpers else hostedCastHelpers)
  ++ commonHelpers1
  ++ (if freestanding then freestandingI64DivShiftHelpers else hostedI64DivShiftHelpers)
  ++ commonHelpers2 freestanding

-- | Hosted bit-cast helpers (@memcpy@ type punning).
hostedCastHelpers :: [String]
hostedCastHelpers =
  [ "static inline int32_t afsm_u32_to_i32(uint32_t u) {"
  , "  int32_t r;"
  , "  memcpy(&r, &u, sizeof(r));"
  , "  return r;"
  , "}"
  , ""
  , "static inline int64_t afsm_u64_to_i64(uint64_t u) {"
  , "  int64_t r;"
  , "  memcpy(&r, &u, sizeof(r));"
  , "  return r;"
  , "}"
  , ""
  , "static inline double afsm_bits_to_f64(uint64_t bits) {"
  , "  double d;"
  , "  memcpy(&d, &bits, sizeof(d));"
  , "  return d;"
  , "}"
  , ""
  , "static inline double afsm_f64_abs(double x) {"
  , "  uint64_t bits;"
  , "  memcpy(&bits, &x, sizeof(bits));"
  , "  bits &= 0x7fffffffffffffffULL;"
  , "  return afsm_bits_to_f64(bits);"
  , "}"
  , ""
  ]

-- | Freestanding bit-cast helpers: exact two's-complement arithmetic for
-- integers (compiles to a no-op) and C99 union punning for doubles.
freestandingCastHelpers :: [String]
freestandingCastHelpers =
  [ "static inline int32_t afsm_u32_to_i32(uint32_t u) {"
  , "  return (u <= 0x7fffffffU) ? (int32_t)u : ((int32_t)(u - 0x80000000U) + AFSM_I32_MIN);"
  , "}"
  , ""
  , "static inline int64_t afsm_u64_to_i64(uint64_t u) {"
  , "  return (u <= 0x7fffffffffffffffULL) ? (int64_t)u : ((int64_t)(u - 0x8000000000000000ULL) + AFSM_I64_MIN);"
  , "}"
  , ""
  , "typedef union afsm_f64_bits_u { uint64_t u; double d; } afsm_f64_bits_u;"
  , ""
  , "static inline double afsm_bits_to_f64(uint64_t bits) {"
  , "  afsm_f64_bits_u v;"
  , "  v.u = bits;"
  , "  return v.d;"
  , "}"
  , ""
  , "static inline double afsm_f64_abs(double x) {"
  , "  afsm_f64_bits_u v;"
  , "  v.d = x;"
  , "  v.u &= 0x7fffffffffffffffULL;"
  , "  return v.d;"
  , "}"
  , ""
  , "/* IEEE-754 comparisons on bit patterns (NaN unordered, -0.0 == +0.0). */"
  , "static inline uint64_t afsm_f64_to_bits(double x) {"
  , "  afsm_f64_bits_u v;"
  , "  v.d = x;"
  , "  return v.u;"
  , "}"
  , "static inline bool afsm_f64_bits_nan(uint64_t u) {"
  , "  return (u & 0x7fffffffffffffffULL) > 0x7ff0000000000000ULL;"
  , "}"
  , "static inline uint64_t afsm_f64_bits_key(uint64_t u) {"
  , "  return (u >> 63) ? ~u : (u | 0x8000000000000000ULL);"
  , "}"
  , "static inline bool afsm_f64_lt(double a, double b) {"
  , "  uint64_t ua = afsm_f64_to_bits(a), ub = afsm_f64_to_bits(b);"
  , "  if (afsm_f64_bits_nan(ua) || afsm_f64_bits_nan(ub)) return false;"
  , "  if (((ua | ub) & 0x7fffffffffffffffULL) == 0ULL) return false;"
  , "  return afsm_f64_bits_key(ua) < afsm_f64_bits_key(ub);"
  , "}"
  , "static inline bool afsm_f64_eq(double a, double b) {"
  , "  uint64_t ua = afsm_f64_to_bits(a), ub = afsm_f64_to_bits(b);"
  , "  if (afsm_f64_bits_nan(ua) || afsm_f64_bits_nan(ub)) return false;"
  , "  if (((ua | ub) & 0x7fffffffffffffffULL) == 0ULL) return true;"
  , "  return ua == ub;"
  , "}"
  , "static inline bool afsm_f64_ne(double a, double b) { return !afsm_f64_eq(a, b); }"
  , "static inline bool afsm_f64_gt(double a, double b) { return afsm_f64_lt(b, a); }"
  , "static inline bool afsm_f64_le(double a, double b) { return afsm_f64_lt(a, b) || afsm_f64_eq(a, b); }"
  , "static inline bool afsm_f64_ge(double a, double b) { return afsm_f64_le(b, a); }"
  , ""
  , "/* Exact int64 -> double: hi * 2^32 and lo are both exactly representable,"
  , "   so the single final addition yields the correctly rounded result. */"
  , "static inline double afsm_i64_to_f64(int64_t x) {"
  , "  uint64_t u = (uint64_t)x;"
  , "  uint32_t lo = (uint32_t)u;"
  , "  int32_t hi = afsm_u32_to_i32((uint32_t)(u >> 32));"
  , "  double dlo = (double)(int32_t)(lo >> 1) * 2.0 + (double)(int32_t)(lo & 1U);"
  , "  return (double)hi * 4294967296.0 + dlo;"
  , "}"
  , ""
  ]

commonHelpers1 :: [String]
commonHelpers1 =
  [ "static inline int32_t afsm_i64_to_i32(int64_t x) {"
  , "  return afsm_u32_to_i32((uint32_t)((uint64_t)x));"
  , "}"
  , ""
  , "static inline int32_t afsm_i32_add_wrap(int32_t a, int32_t b) {"
  , "  return afsm_u32_to_i32((uint32_t)a + (uint32_t)b);"
  , "}"
  , "static inline int32_t afsm_i32_sub_wrap(int32_t a, int32_t b) {"
  , "  return afsm_u32_to_i32((uint32_t)a - (uint32_t)b);"
  , "}"
  , "static inline int32_t afsm_i32_mul_wrap(int32_t a, int32_t b) {"
  , "  return afsm_u32_to_i32((uint32_t)a * (uint32_t)b);"
  , "}"
  , "static inline int32_t afsm_i32_neg_wrap(int32_t a) {"
  , "  return afsm_u32_to_i32(0U - (uint32_t)a);"
  , "}"
  , "static inline int32_t afsm_i32_neg_sat(int32_t a) {"
  , "  return (a == AFSM_I32_MIN) ? AFSM_I32_MAX : afsm_i32_neg_wrap(a);"
  , "}"
  , "static inline int32_t afsm_i32_abs_sat(int32_t a) {"
  , "  return (a < 0) ? afsm_i32_neg_sat(a) : a;"
  , "}"
  , "static inline int32_t afsm_i32_add_sat(int32_t a, int32_t b) {"
  , "  int64_t s = (int64_t)a + (int64_t)b;"
  , "  if (s < (int64_t)AFSM_I32_MIN) return AFSM_I32_MIN;"
  , "  if (s > (int64_t)AFSM_I32_MAX) return AFSM_I32_MAX;"
  , "  return (int32_t)s;"
  , "}"
  , "static inline int32_t afsm_i32_sub_sat(int32_t a, int32_t b) {"
  , "  int64_t s = (int64_t)a - (int64_t)b;"
  , "  if (s < (int64_t)AFSM_I32_MIN) return AFSM_I32_MIN;"
  , "  if (s > (int64_t)AFSM_I32_MAX) return AFSM_I32_MAX;"
  , "  return (int32_t)s;"
  , "}"
  , "static inline int32_t afsm_i32_mul_sat(int32_t a, int32_t b) {"
  , "  int64_t p = (int64_t)a * (int64_t)b;"
  , "  if (p < (int64_t)AFSM_I32_MIN) return AFSM_I32_MIN;"
  , "  if (p > (int64_t)AFSM_I32_MAX) return AFSM_I32_MAX;"
  , "  return (int32_t)p;"
  , "}"
  , "static inline int32_t afsm_i32_safe_quot(int32_t a, int32_t b) {"
  , "  if (b == 0) return 0;"
  , "  if (a == AFSM_I32_MIN && b == -1) return AFSM_I32_MAX;"
  , "  return a / b;"
  , "}"
  , "static inline int32_t afsm_i32_safe_rem(int32_t a, int32_t b) {"
  , "  if (b == 0) return 0;"
  , "  if (a == AFSM_I32_MIN && b == -1) return 0;"
  , "  return a % b;"
  , "}"
  , "static inline int32_t afsm_i32_shl(int32_t a, int32_t b) {"
  , "  return afsm_u32_to_i32(((uint32_t)a) << (((uint32_t)b) & 31U));"
  , "}"
  , "static inline int32_t afsm_i32_shr_logical(int32_t a, int32_t b) {"
  , "  return afsm_u32_to_i32(((uint32_t)a) >> (((uint32_t)b) & 31U));"
  , "}"
  , "static inline int32_t afsm_i32_shr_arith(int32_t a, int32_t b) {"
  , "  uint32_t k = ((uint32_t)b) & 31U;"
  , "  uint32_t u = (uint32_t)a;"
  , "  return (a < 0) ? afsm_u32_to_i32(~((~u) >> k)) : afsm_u32_to_i32(u >> k);"
  , "}"
  , "static inline int32_t afsm_i32_min(int32_t a, int32_t b) { return (a < b) ? a : b; }"
  , "static inline int32_t afsm_i32_max(int32_t a, int32_t b) { return (a > b) ? a : b; }"
  , ""
  , "static inline int64_t afsm_i64_add_wrap(int64_t a, int64_t b) {"
  , "  return afsm_u64_to_i64((uint64_t)a + (uint64_t)b);"
  , "}"
  , "static inline int64_t afsm_i64_sub_wrap(int64_t a, int64_t b) {"
  , "  return afsm_u64_to_i64((uint64_t)a - (uint64_t)b);"
  , "}"
  , "static inline int64_t afsm_i64_mul_wrap(int64_t a, int64_t b) {"
  , "  return afsm_u64_to_i64((uint64_t)a * (uint64_t)b);"
  , "}"
  , "static inline int64_t afsm_i64_neg_wrap(int64_t a) {"
  , "  return afsm_u64_to_i64(0ULL - (uint64_t)a);"
  , "}"
  , "static inline int64_t afsm_i64_neg_sat(int64_t a) {"
  , "  return (a == AFSM_I64_MIN) ? AFSM_I64_MAX : afsm_i64_neg_wrap(a);"
  , "}"
  , "static inline int64_t afsm_i64_abs_sat(int64_t a) {"
  , "  return (a < 0) ? afsm_i64_neg_sat(a) : a;"
  , "}"
  , "static inline int64_t afsm_i64_add_sat(int64_t a, int64_t b) {"
  , "  if (b > 0 && a > AFSM_I64_MAX - b) return AFSM_I64_MAX;"
  , "  if (b < 0 && a < AFSM_I64_MIN - b) return AFSM_I64_MIN;"
  , "  return afsm_u64_to_i64((uint64_t)a + (uint64_t)b);"
  , "}"
  , "static inline int64_t afsm_i64_sub_sat(int64_t a, int64_t b) {"
  , "  if (b < 0 && a > AFSM_I64_MAX + b) return AFSM_I64_MAX;"
  , "  if (b > 0 && a < AFSM_I64_MIN + b) return AFSM_I64_MIN;"
  , "  return afsm_u64_to_i64((uint64_t)a - (uint64_t)b);"
  , "}"
  , "static inline uint64_t afsm_u64_add_cap(uint64_t a, uint64_t b, uint64_t lim) {"
  , "  if (a >= lim || b >= lim - a) return lim;"
  , "  return a + b;"
  , "}"
  , "static inline uint64_t afsm_u64_mul_cap(uint64_t a, uint64_t b, uint64_t lim) {"
  , "  if (a == 0ULL || b == 0ULL) return 0ULL;"
  , "  if (a > lim / b) return lim;"
  , "  return a * b;"
  , "}"
  , "static inline int64_t afsm_i64_mul_sat(int64_t a, int64_t b) {"
  , "  bool neg;"
  , "  uint64_t ua, ub, lim, prod;"
  , "  if (a == 0 || b == 0) return 0;"
  , "  neg = (a < 0) != (b < 0);"
  , "  ua = (a < 0) ? (uint64_t)(0ULL - (uint64_t)a) : (uint64_t)a;"
  , "  ub = (b < 0) ? (uint64_t)(0ULL - (uint64_t)b) : (uint64_t)b;"
  , "  lim = neg ? 9223372036854775808ULL : 9223372036854775807ULL;"
  , "  if (ua > lim / ub) return neg ? AFSM_I64_MIN : AFSM_I64_MAX;"
  , "  prod = ua * ub;"
  , "  if (neg) {"
  , "    if (prod >= 9223372036854775808ULL) return AFSM_I64_MIN;"
  , "    return afsm_u64_to_i64(0ULL - prod);"
  , "  }"
  , "  return (int64_t)prod;"
  , "}"
  , "static inline int64_t afsm_fixed_mul_sat(int64_t a, int64_t b, int64_t scale) {"
  , "  bool neg;"
  , "  uint64_t us, ua, ub, qa, ra, qb, rb, lim, t0, t1, t2, t3, mag;"
  , "  if (scale <= 0 || a == 0 || b == 0) return 0;"
  , "  neg = (a < 0) != (b < 0);"
  , "  us = (uint64_t)scale;"
  , "  ua = (a < 0) ? (uint64_t)(0ULL - (uint64_t)a) : (uint64_t)a;"
  , "  ub = (b < 0) ? (uint64_t)(0ULL - (uint64_t)b) : (uint64_t)b;"
  , "  qa = ua / us; ra = ua % us;"
  , "  qb = ub / us; rb = ub % us;"
  , "  lim = neg ? 9223372036854775808ULL : 9223372036854775807ULL;"
  , "  t0 = afsm_u64_mul_cap(afsm_u64_mul_cap(qa, qb, lim), us, lim);"
  , "  t1 = afsm_u64_mul_cap(qa, rb, lim);"
  , "  t2 = afsm_u64_mul_cap(qb, ra, lim);"
  , "  t3 = (ra * rb) / us;"
  , "  mag = afsm_u64_add_cap(afsm_u64_add_cap(t0, t1, lim), afsm_u64_add_cap(t2, t3, lim), lim);"
  , "  if (neg) {"
  , "    if (mag >= 9223372036854775808ULL) return AFSM_I64_MIN;"
  , "    return afsm_u64_to_i64(0ULL - mag);"
  , "  }"
  , "  return (int64_t)mag;"
  , "}"
  ]

-- | Hosted signed 64-bit division and variable shifts (native operators).
hostedI64DivShiftHelpers :: [String]
hostedI64DivShiftHelpers =
  [ "static inline int64_t afsm_i64_safe_quot(int64_t a, int64_t b) {"
  , "  if (b == 0) return 0;"
  , "  if (a == AFSM_I64_MIN && b == -1) return AFSM_I64_MAX;"
  , "  return a / b;"
  , "}"
  , "static inline int64_t afsm_i64_safe_rem(int64_t a, int64_t b) {"
  , "  if (b == 0) return 0;"
  , "  if (a == AFSM_I64_MIN && b == -1) return 0;"
  , "  return a % b;"
  , "}"
  , "static inline int64_t afsm_i64_shl(int64_t a, int64_t b) {"
  , "  return afsm_u64_to_i64(((uint64_t)a) << (((uint64_t)b) & 63ULL));"
  , "}"
  , "static inline int64_t afsm_i64_shr_logical(int64_t a, int64_t b) {"
  , "  return afsm_u64_to_i64(((uint64_t)a) >> (((uint64_t)b) & 63ULL));"
  , "}"
  , "static inline int64_t afsm_i64_shr_arith(int64_t a, int64_t b) {"
  , "  uint64_t k = ((uint64_t)b) & 63ULL;"
  , "  uint64_t u = (uint64_t)a;"
  , "  return (a < 0) ? afsm_u64_to_i64(~((~u) >> k)) : afsm_u64_to_i64(u >> k);"
  , "}"
  ]

-- | Freestanding signed 64-bit division (unsigned magnitudes, so only
-- @__udivdi3@ / @__umoddi3@ may be referenced) and variable shifts built from
-- 32-bit half-word shifts (no @__ashldi3@ / @__lshrdi3@ / @__ashrdi3@).
freestandingI64DivShiftHelpers :: [String]
freestandingI64DivShiftHelpers =
  [ "static inline uint64_t afsm_i64_mag(int64_t a) {"
  , "  return (a < 0) ? (0ULL - (uint64_t)a) : (uint64_t)a;"
  , "}"
  , "static inline int64_t afsm_i64_safe_quot(int64_t a, int64_t b) {"
  , "  uint64_t q;"
  , "  if (b == 0) return 0;"
  , "  if (a == AFSM_I64_MIN && b == -1) return AFSM_I64_MAX;"
  , "  q = afsm_i64_mag(a) / afsm_i64_mag(b);"
  , "  return ((a < 0) != (b < 0)) ? afsm_u64_to_i64(0ULL - q) : afsm_u64_to_i64(q);"
  , "}"
  , "static inline int64_t afsm_i64_safe_rem(int64_t a, int64_t b) {"
  , "  uint64_t r;"
  , "  if (b == 0) return 0;"
  , "  if (a == AFSM_I64_MIN && b == -1) return 0;"
  , "  r = afsm_i64_mag(a) % afsm_i64_mag(b);"
  , "  return (a < 0) ? afsm_u64_to_i64(0ULL - r) : afsm_u64_to_i64(r);"
  , "}"
  , "static inline uint64_t afsm_u64_shl_var(uint64_t x, uint32_t k) {"
  , "  uint32_t lo = (uint32_t)x;"
  , "  uint32_t hi = (uint32_t)(x >> 32);"
  , "  if (k == 0U) return x;"
  , "  if (k >= 32U) { hi = lo << (k - 32U); lo = 0U; }"
  , "  else { hi = (hi << k) | (lo >> (32U - k)); lo = lo << k; }"
  , "  return (((uint64_t)hi) << 32) | (uint64_t)lo;"
  , "}"
  , "static inline uint64_t afsm_u64_shr_var(uint64_t x, uint32_t k) {"
  , "  uint32_t lo = (uint32_t)x;"
  , "  uint32_t hi = (uint32_t)(x >> 32);"
  , "  if (k == 0U) return x;"
  , "  if (k >= 32U) { lo = hi >> (k - 32U); hi = 0U; }"
  , "  else { lo = (lo >> k) | (hi << (32U - k)); hi = hi >> k; }"
  , "  return (((uint64_t)hi) << 32) | (uint64_t)lo;"
  , "}"
  , "static inline int64_t afsm_i64_shl(int64_t a, int64_t b) {"
  , "  return afsm_u64_to_i64(afsm_u64_shl_var((uint64_t)a, (uint32_t)(((uint64_t)b) & 63ULL)));"
  , "}"
  , "static inline int64_t afsm_i64_shr_logical(int64_t a, int64_t b) {"
  , "  return afsm_u64_to_i64(afsm_u64_shr_var((uint64_t)a, (uint32_t)(((uint64_t)b) & 63ULL)));"
  , "}"
  , "static inline int64_t afsm_i64_shr_arith(int64_t a, int64_t b) {"
  , "  uint32_t k = (uint32_t)(((uint64_t)b) & 63ULL);"
  , "  uint64_t u = (uint64_t)a;"
  , "  return (a < 0) ? afsm_u64_to_i64(~afsm_u64_shr_var(~u, k)) : afsm_u64_to_i64(afsm_u64_shr_var(u, k));"
  , "}"
  ]

commonHelpers2 :: Bool -> [String]
commonHelpers2 freestanding =
  [ "static inline int64_t afsm_i64_min(int64_t a, int64_t b) { return (a < b) ? a : b; }"
  , "static inline int64_t afsm_i64_max(int64_t a, int64_t b) { return (a > b) ? a : b; }"
  ]
  ++ (if freestanding
        then [ "static inline double afsm_f64_min(double a, double b) { return afsm_f64_lt(a, b) ? a : b; }"
             , "static inline double afsm_f64_max(double a, double b) { return afsm_f64_lt(b, a) ? a : b; }"
             ]
        else [ "static inline double afsm_f64_min(double a, double b) { return (a < b) ? a : b; }"
             , "static inline double afsm_f64_max(double a, double b) { return (a > b) ? a : b; }"
             ])
