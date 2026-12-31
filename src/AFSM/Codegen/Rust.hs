-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Codegen.Rust
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Zero-panic, optionally @#![no_std]@ Rust code generator for 'KernelSpec'.
--
-- === Generated Guarantees
--
-- * Compiles cleanly under @rustc -D warnings@ (zero dead-code, unused-var,
--   or overflow warnings).
-- * Every state, input, output, and enum derives @Copy, Clone, Debug,
--   PartialEq@ (and optionally @serde::Serialize, serde::Deserialize@),
--   making O(1) rollback and snapshot persistence trivial.
-- * Uses explicit @.wrapping_*@ / @.saturating_*@ / total division / exact
--   @i128@ fixed-point multiplication — never panics in debug or release
--   mode on any input bit pattern.
--
-- === Kernel IR v2 (memories, ROMs, write ports, folds)
--
-- * Memories are @[T; N]@ fields of @State@ (still @Copy@, so snapshots stay
--   O(1) value copies); ROMs are @static@ arrays.
-- * Every read and write is total and panic-free: @afsm_rd@ uses
--   @slice::get@ with the declared default, @afsm_wr@ uses @slice::get_mut@
--   and drops out-of-bounds writes. No slice indexing operator is emitted.
-- * Folds become inline blocks with a @for@ loop over a static @i32@ range;
--   @forall@ write ports become loops (evaluated in the commit loop itself,
--   or precomputed into a stack buffer of @hi - lo@ entries when they read a
--   memory written by themselves or an earlier port, see 'kernelWriteModes').
-- * With 'roDeriveSerde', memories are limited to 32 elements (serde's
--   built-in array support).
-- * Output for kernels without v2 features is unchanged.
-----------------------------------------------------------------------------

module AFSM.Codegen.Rust
  ( RustOptions(..)
  , defaultRustOptions
  , emitRust
  , emitRustWithValidation
  ) where

import Data.Int (Int32, Int64)
import Data.List (intercalate)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import Numeric (showHex)

import AFSM.Kernel

-- | Code generation options for "AFSM.Codegen.Rust".
data RustOptions = RustOptions
  { roNoStd       :: !Bool
    -- ^ Emit @#![no_std]@ at the top of the generated module (default: 'False').
  , roDeriveSerde :: !Bool
    -- ^ Derive @serde::Serialize, serde::Deserialize@ on enums and structs
    --   (default: 'False').
  } deriving (Eq, Show)

-- | Default Rust generation options (@std@-compatible, zero external crates).
defaultRustOptions :: RustOptions
defaultRustOptions = RustOptions
  { roNoStd       = False
  , roDeriveSerde = False
  }

-- | Validate and compile a 'KernelSpec' into a self-contained Rust module.
emitRust :: RustOptions -> KernelSpec -> Either [String] String
emitRust = emitRustWithValidation defaultValidateOptions

-- | 'emitRust' validating with explicit 'KValidateOptions' (e.g. to raise the
-- state size cap for kernels with large memories).
emitRustWithValidation :: KValidateOptions -> RustOptions -> KernelSpec -> Either [String] String
emitRustWithValidation vopts opts rawSpec = do
  spec <- validateKernelWith vopts rawSpec
  case [ m | m <- ksMems spec, roDeriveSerde opts, kmSize m > 32 ] of
    (m : _) -> Left [ "Rust codegen: roDeriveSerde supports memories of at most 32 elements (serde array limit); mem '"
                      ++ kmName m ++ "' has " ++ show (kmSize m) ]
    [] -> Right ()
  let name      = ksName spec
      derives   = if roDeriveSerde opts
                    then "#[derive(Copy, Clone, Debug, PartialEq, serde::Serialize, serde::Deserialize)]"
                    else "#[derive(Copy, Clone, Debug, PartialEq)]"
      enumDer   = if roDeriveSerde opts
                    then "#[derive(Copy, Clone, Debug, PartialEq, Eq, serde::Serialize, serde::Deserialize)]"
                    else "#[derive(Copy, Clone, Debug, PartialEq, Eq)]"
      enumsCode = concatMap (renderEnum enumDer) (ksEnums spec)
  wireLines <- mapM (renderWire spec) (ksWires spec)
  outLines  <- mapM (renderOut spec) (ksOutputs spec)
  regLines  <- mapM (renderRegNext spec) (ksRegs spec)
  ports     <- mapM (renderPort spec) (zip3 [0 :: Int ..] (kernelWriteModes spec) (ksWrites spec))
  let v2 = kernelUsesV2 spec
      portEvalLines   = concatMap fst ports
      portCommitLines = concatMap snd ports
      initFields = [ "            " ++ krName r ++ ": " ++ renderLit spec (krInit r) ++ "," | r <- ksRegs spec ]
                   ++ [ "            " ++ kmName m ++ ": " ++ memInitExpr spec m ++ "," | m <- ksMems spec ]
      stateFields = [ "    pub " ++ krName r ++ ": " ++ rustType (krType r) ++ "," | r <- ksRegs spec ]
                    ++ [ "    pub " ++ kmName m ++ ": [" ++ rustType (kmType m) ++ "; " ++ show (kmSize m) ++ "]," | m <- ksMems spec ]
      tables = concatMap (romTable spec) (ksRoms spec)
               ++ concat [ staticTable spec (kmType m) ("afsm_init_" ++ kmName m) vs | m <- ksMems spec, KMemList vs <- [kmInit m] ]
      inFields    = [ "    pub " ++ kfName f ++ ": " ++ rustType (kfType f) ++ "," | f <- ksInputs spec ]
      outFields   = [ "    pub " ++ koName o ++ ": " ++ rustType (koType o) ++ "," | o <- ksOutputs spec ]
      nextFields  = [ "            " ++ krName r ++ ": next_" ++ krName r ++ "," | r <- ksRegs spec ]
      inParam     = if null (ksInputs spec) then "_inp" else "inp"
  Right $ unlines $
    [ "// Generated by AFSM.Codegen.Rust — DO NOT EDIT" ]
    ++ [ "#![no_std]" | roNoStd opts ]
    ++ [ "#![allow(dead_code, unused_parens, non_camel_case_types, non_snake_case)]"
       , ""
       ]
    ++ (if null enumsCode then [] else [enumsCode])
    ++ [ derives
       , "pub struct State {"
       ]
    ++ stateFields
    ++ [ "}"
       , ""
       , derives
       , "pub struct Input {"
       ]
    ++ inFields
    ++ [ "}"
       , ""
       , derives
       , "pub struct Output {"
       ]
    ++ outFields
    ++ [ "}"
       , ""
       , derives
       , "pub struct " ++ name ++ " {"
       , "    state: State,"
       , "}"
       , ""
       , "impl " ++ name ++ " {"
       , "    pub fn new() -> Self {"
       , "        Self { state: Self::init_state() }"
       , "    }"
       , ""
       , "    pub fn init_state() -> State {"
       , "        State {"
       ]
    ++ initFields
    ++ [ "        }"
       , "    }"
       , ""
       , "    pub fn state(&self) -> &State {"
       , "        &self.state"
       , "    }"
       , ""
       , "    pub fn snapshot(&self) -> State {"
       , "        self.state"
       , "    }"
       , ""
       , "    pub fn restore(&mut self, state: State) {"
       , "        self.state = state;"
       , "    }"
       , ""
       , "    pub fn step(&mut self, " ++ inParam ++ ": &Input) -> Output {"
       , "        let st = &self.state;"
       ]
    ++ [ "        let _ = st;" | null (ksRegs spec) || v2 ]
    ++ (if null wireLines then [] else ["        // Phase 1: acyclic combinational wires"] ++ wireLines)
    ++ [ "        // Phase 2a: outputs"
       , "        let out = Output {"
       ]
    ++ outLines
    ++ [ "        };" ]
    ++ (if null regLines then [] else ["        // Phase 2b: synchronous next-register values"] ++ regLines)
    ++ (if null portEvalLines then [] else ["        // Phase 2b': write-port enables / indices / values (pre-tick state)"] ++ portEvalLines)
    ++ (if null portCommitLines then [] else ["        // Phase 2c': memory write commit (declaration order, later writes win)"] ++ portCommitLines)
    ++ (if not v2
          then [ "        // Phase 2c: atomic state commit"
               , "        self.state = State {"
               ]
               ++ nextFields
               ++ [ "        };" ]
          else [ "        // Phase 2c: atomic register commit" | not (null (ksRegs spec)) ]
               ++ [ "        self.state." ++ krName r ++ " = next_" ++ krName r ++ ";" | r <- ksRegs spec ])
    ++ [ "        out"
       , "    }"
       , "}"
       , ""
       , "impl Default for " ++ name ++ " {"
       , "    fn default() -> Self {"
       , "        Self::new()"
       , "    }"
       , "}"
       , ""
       , rustRuntimeHelpers
       ]
    ++ (if v2 then [rustArrayHelpers] else [])
    ++ tables

renderEnum :: String -> (String, [String]) -> String
renderEnum enumDer (eName, ctors) =
  let variants = [ "    " ++ c ++ " = " ++ show idx ++ "," | (idx, c) <- zip [(0 :: Int) ..] ctors ]
      fromArms = [ "            " ++ show idx ++ " => Some(" ++ eName ++ "::" ++ c ++ ")," | (idx, c) <- zip [(0 :: Int) ..] ctors ]
  in unlines $
       [ enumDer
       , "#[repr(i32)]"
       , "pub enum " ++ eName ++ " {"
       ]
       ++ variants
       ++ [ "}"
          , ""
          , "impl " ++ eName ++ " {"
          , "    pub const fn tag(self) -> i32 {"
          , "        self as i32"
          , "    }"
          , "    pub const fn from_tag(tag: i32) -> Option<Self> {"
          , "        match tag {"
          ]
       ++ fromArms
       ++ [ "            _ => None,"
          , "        }"
          , "    }"
          , "}"
          ]

rustType :: KType -> String
rustType KBool         = "bool"
rustType KI32          = "i32"
rustType KI64          = "i64"
rustType (KFixed64 _)  = "i64"
rustType KF64          = "f64"
rustType (KEnum nm _)  = nm

renderWire :: KernelSpec -> KWireDecl -> Either [String] String
renderWire spec w = do
  e <- renderExpr spec (kwExpr w)
  Right ("        let w_" ++ kwName w ++ ": " ++ rustType (kwType w) ++ " = " ++ e ++ ";")

renderOut :: KernelSpec -> KOutDecl -> Either [String] String
renderOut spec o = do
  e <- renderExpr spec (koExpr o)
  Right ("            " ++ koName o ++ ": " ++ e ++ ",")

renderRegNext :: KernelSpec -> KRegDecl -> Either [String] String
renderRegNext spec r = do
  e <- renderExpr spec (krNext r)
  Right ("        let next_" ++ krName r ++ ": " ++ rustType (krType r) ++ " = " ++ e ++ ";")

renderLit :: KernelSpec -> KVal -> String
renderLit _ (VBool True)     = "true"
renderLit _ (VBool False)    = "false"
renderLit _ (VI32 n)         = rustI32Lit n
renderLit _ (VI64 n)         = rustI64Lit n
renderLit _ (VFixed64 _ raw) = rustI64Lit raw
renderLit _ (VF64 d)         =
  let bits = castDoubleToWord64 d
  in "f64::from_bits(0x" ++ showHexWord64 bits ++ "u64)"
renderLit spec (VEnum e tag) =
  case lookup e (ksEnums spec) of
    Just ctors | tag >= 0 && fromIntegral tag < length ctors ->
      e ++ "::" ++ (ctors !! fromIntegral tag)
    _ -> e ++ "::from_tag(" ++ rustI32Lit tag ++ ").unwrap()"

rustI32Lit :: Int32 -> String
rustI32Lit n
  | n == minBound = "i32::MIN"
  | otherwise     = show n ++ "i32"

rustI64Lit :: Int64 -> String
rustI64Lit n
  | n == minBound = "i64::MIN"
  | otherwise     = show n ++ "i64"

showHexWord64 :: Word64 -> String
showHexWord64 w =
  let h = showHex w ""
      pad = replicate (max 0 (16 - length h)) '0'
  in pad ++ h

renderExpr :: KernelSpec -> KExpr -> Either [String] String
renderExpr spec = renderExprIn spec Map.empty

-- | Render an expression with the given scoped locals (fold / forall
-- variables) in scope.
renderExprIn :: KernelSpec -> Map.Map String KType -> KExpr -> Either [String] String
renderExprIn spec locals = go
  where
    infer e = case typecheckExprWith spec locals e of
      Left err -> Left [err]
      Right t  -> Right t

    go (ELit v)  = Right (renderLit spec v)
    go (EIn nm)  = Right ("inp." ++ nm)
    go (EReg nm) = Right ("st." ++ nm)
    go (EVar nm) = Right ("w_" ++ nm)
    go (EUnOp op x) = do
      tx <- infer x
      ex <- go x
      case op of
        OpNot      -> Right ("(!" ++ ex ++ ")")
        OpNegWrap  -> case tx of
          KF64 -> Right ("(-(" ++ ex ++ "))")
          _    -> Right ("(" ++ ex ++ ").wrapping_neg()")
        OpNegSat   -> case tx of
          KF64 -> Right ("(-(" ++ ex ++ "))")
          _    -> Right ("(" ++ ex ++ ").saturating_neg()")
        OpAbsSat   -> case tx of
          KF64 -> Right ("afsm_f64_abs(" ++ ex ++ ")")
          _    -> Right ("(" ++ ex ++ ").saturating_abs()")
        OpI32ToI64 -> Right ("((" ++ ex ++ ") as i64)")
        OpI64ToI32 -> Right ("((" ++ ex ++ ") as i32)")
        OpI64ToF64 -> Right ("((" ++ ex ++ ") as f64)")
        OpEnumTag  -> Right ("((" ++ ex ++ ").tag())")

    go (EBinOp op x y) = do
      tx <- infer x
      ex <- go x
      ey <- go y
      case op of
        OpAddWrap  -> Right ("(" ++ ex ++ ").wrapping_add(" ++ ey ++ ")")
        OpSubWrap  -> Right ("(" ++ ex ++ ").wrapping_sub(" ++ ey ++ ")")
        OpMulWrap  -> Right ("(" ++ ex ++ ").wrapping_mul(" ++ ey ++ ")")
        OpAddSat   -> Right ("(" ++ ex ++ ").saturating_add(" ++ ey ++ ")")
        OpSubSat   -> Right ("(" ++ ex ++ ").saturating_sub(" ++ ey ++ ")")
        OpMulSat   -> Right ("(" ++ ex ++ ").saturating_mul(" ++ ey ++ ")")
        OpSafeQuot -> case tx of
          KI32 -> Right ("afsm_i32_safe_quot(" ++ ex ++ ", " ++ ey ++ ")")
          KI64 -> Right ("afsm_i64_safe_quot(" ++ ex ++ ", " ++ ey ++ ")")
          _    -> Left ["Rust codegen: invalid OpSafeQuot type " ++ show tx]
        OpSafeRem  -> case tx of
          KI32 -> Right ("afsm_i32_safe_rem(" ++ ex ++ ", " ++ ey ++ ")")
          KI64 -> Right ("afsm_i64_safe_rem(" ++ ex ++ ", " ++ ey ++ ")")
          _    -> Left ["Rust codegen: invalid OpSafeRem type " ++ show tx]
        OpBitAnd   -> Right ("((" ++ ex ++ ") & (" ++ ey ++ "))")
        OpBitOr    -> Right ("((" ++ ex ++ ") | (" ++ ey ++ "))")
        OpBitXor   -> Right ("((" ++ ex ++ ") ^ (" ++ ey ++ "))")
        OpShl      -> Right ("(" ++ ex ++ ").wrapping_shl((" ++ ey ++ ") as u32)")
        OpShrLogical -> case tx of
          KI32 -> Right ("(((" ++ ex ++ ") as u32).wrapping_shr((" ++ ey ++ ") as u32) as i32)")
          KI64 -> Right ("(((" ++ ex ++ ") as u64).wrapping_shr((" ++ ey ++ ") as u32) as i64)")
          _    -> Left ["Rust codegen: invalid OpShrLogical type " ++ show tx]
        OpShrArith -> Right ("(" ++ ex ++ ").wrapping_shr((" ++ ey ++ ") as u32)")
        OpFixedMulSat sc ->
          Right ("afsm_fixed_mul_sat(" ++ ex ++ ", " ++ ey ++ ", " ++ rustI64Lit sc ++ ")")
        OpFAdd -> Right ("((" ++ ex ++ ") + (" ++ ey ++ "))")
        OpFSub -> Right ("((" ++ ex ++ ") - (" ++ ey ++ "))")
        OpFMul -> Right ("((" ++ ex ++ ") * (" ++ ey ++ "))")
        OpFDiv -> Right ("((" ++ ex ++ ") / (" ++ ey ++ "))")
        OpMin  -> case tx of
          KI32       -> Right ("afsm_i32_min(" ++ ex ++ ", " ++ ey ++ ")")
          KI64       -> Right ("afsm_i64_min(" ++ ex ++ ", " ++ ey ++ ")")
          KFixed64 _ -> Right ("afsm_i64_min(" ++ ex ++ ", " ++ ey ++ ")")
          KF64       -> Right ("afsm_f64_min(" ++ ex ++ ", " ++ ey ++ ")")
          _          -> Left ["Rust codegen: invalid OpMin type " ++ show tx]
        OpMax  -> case tx of
          KI32       -> Right ("afsm_i32_max(" ++ ex ++ ", " ++ ey ++ ")")
          KI64       -> Right ("afsm_i64_max(" ++ ex ++ ", " ++ ey ++ ")")
          KFixed64 _ -> Right ("afsm_i64_max(" ++ ex ++ ", " ++ ey ++ ")")
          KF64       -> Right ("afsm_f64_max(" ++ ex ++ ", " ++ ey ++ ")")
          _          -> Left ["Rust codegen: invalid OpMax type " ++ show tx]
        OpEq  -> Right ("((" ++ ex ++ ") == (" ++ ey ++ "))")
        OpNe  -> Right ("((" ++ ex ++ ") != (" ++ ey ++ "))")
        OpLt  -> Right ("((" ++ ex ++ ") < (" ++ ey ++ "))")
        OpLe  -> Right ("((" ++ ex ++ ") <= (" ++ ey ++ "))")
        OpGt  -> Right ("((" ++ ex ++ ") > (" ++ ey ++ "))")
        OpGe  -> Right ("((" ++ ex ++ ") >= (" ++ ey ++ "))")
        OpAnd -> Right ("((" ++ ex ++ ") && (" ++ ey ++ "))")
        OpOr  -> Right ("((" ++ ex ++ ") || (" ++ ey ++ "))")

    go (EIf c t f) = do
      ec <- go c
      et <- go t
      ef <- go f
      Right ("(if " ++ ec ++ " { " ++ et ++ " } else { " ++ ef ++ " })")

    go (EClamp x lo hi) = go (EBinOp OpMin (EBinOp OpMax x lo) hi)

    go (EMemRead m ix) = do
      ei <- go ix
      dflt <- maybe (Left ["Rust codegen: unknown mem '" ++ m ++ "'"]) Right
                (lookup m [ (kmName md, kmDefault md) | md <- ksMems spec ])
      Right ("afsm_rd(&st." ++ m ++ ", " ++ ei ++ ", " ++ renderLit spec dflt ++ ")")
    go (ERomRead r ix) = do
      ei <- go ix
      dflt <- maybe (Left ["Rust codegen: unknown rom '" ++ r ++ "'"]) Right
                (lookup r [ (kroName rd, kroDefault rd) | rd <- ksRoms spec ])
      Right ("afsm_rd(&afsm_rom_" ++ r ++ ", " ++ ei ++ ", " ++ renderLit spec dflt ++ ")")
    go (ELocal nm) = Right ("l_" ++ nm)
    go (EFold (KRange v lo hi) acc accT ini body) = do
      eInit <- go ini
      eBody <- renderExprIn spec (Map.insert acc accT (Map.insert v KI32 locals)) body
      let usesVar = Set.member v (exprFreeLocals body)
      Right ("{ let mut l_" ++ acc ++ ": " ++ rustType accT ++ " = " ++ eInit ++ "; for l_" ++ v
             ++ " in " ++ rustI32Lit lo ++ ".." ++ rustI32Lit hi ++ " { "
             ++ (if usesVar then "" else "let _ = l_" ++ v ++ "; ")
             ++ "l_" ++ acc ++ " = " ++ eBody ++ "; } l_" ++ acc ++ " }")

--------------------------------------------------------------------------------
-- Kernel IR v2: memories, ROMs and write ports
--------------------------------------------------------------------------------

-- | Initialiser expression of a memory field.
memInitExpr :: KernelSpec -> KMemDecl -> String
memInitExpr spec m = case kmInit m of
  KMemFill v -> "[" ++ renderLit spec v ++ "; " ++ show (kmSize m) ++ "]"
  KMemList _ -> "afsm_init_" ++ kmName m

staticTable :: KernelSpec -> KType -> String -> [KVal] -> [String]
staticTable spec t nm vals =
  [ "#[allow(non_upper_case_globals)]"
  , "static " ++ nm ++ ": [" ++ rustType t ++ "; " ++ show (length vals) ++ "] = ["
  ]
  ++ [ "    " ++ intercalate ", " (map (renderLit spec) chunk) ++ "," | chunk <- chunksOf 8 vals ]
  ++ [ "];", "" ]

romTable :: KernelSpec -> KRomDecl -> [String]
romTable spec r = staticTable spec (kroType r) ("afsm_rom_" ++ kroName r) (kroValues r)

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf n xs = let (a, b) = splitAt n xs in a : chunksOf n b

-- | Lines evaluating (phase 2b') and committing (phase 2c') one write port.
renderPort :: KernelSpec -> (Int, KWriteMode, KWritePort) -> Either [String] ([String], [String])
renderPort spec (portNo, mode, p) = do
  m <- case [ md | md <- ksMems spec, kmName md == kpMem p ] of
         (md : _) -> Right md
         []       -> Left ["Rust codegen: unknown mem '" ++ kpMem p ++ "'"]
  let t   = rustType (kmType m)
      tgt = "&mut self.state." ++ kmName m
  case (mode, kpRange p) of
    (_, Nothing) -> do
      en  <- renderExpr spec (kpWhen p)
      idx <- renderExpr spec (kpIdx p)
      val <- renderExpr spec (kpVal p)
      let wp = "wp" ++ show portNo
      Right ( [ "        let " ++ wp ++ "_en: bool = " ++ en ++ ";"
              , "        let " ++ wp ++ "_idx: i32 = " ++ idx ++ ";"
              , "        let " ++ wp ++ "_val: " ++ t ++ " = " ++ val ++ ";"
              ]
            , [ "        if " ++ wp ++ "_en { afsm_wr(" ++ tgt ++ ", " ++ wp ++ "_idx, " ++ wp ++ "_val); }" ] )
    (_, Just (KRange _ lo hi)) | lo >= hi -> Right ([], [])
    (WriteLoopBuffered, Just (KRange v lo hi)) -> do
      let locals = Map.singleton v KI32
          len = toInteger hi - toInteger lo
          wp = "wp" ++ show portNo
          lv = "l_" ++ v
      en  <- renderExprIn spec locals (kpWhen p)
      idx <- renderExprIn spec locals (kpIdx p)
      val <- renderExprIn spec locals (kpVal p)
      Right ( [ "        let mut " ++ wp ++ ": [(bool, i32, " ++ t ++ "); " ++ show len ++ "] = [(false, 0i32, "
                  ++ renderLit spec (kTypeZero (kmType m)) ++ "); " ++ show len ++ "];"
              , "        for (afsm_e, " ++ lv ++ ") in " ++ wp ++ ".iter_mut().zip(" ++ rustI32Lit lo ++ ".." ++ rustI32Lit hi ++ ") {"
              , "            let _ = " ++ lv ++ ";"
              , "            *afsm_e = (" ++ en ++ ", " ++ idx ++ ", " ++ val ++ ");"
              , "        }"
              ]
            , [ "        for afsm_e in " ++ wp ++ ".iter() {"
              , "            if afsm_e.0 { afsm_wr(" ++ tgt ++ ", afsm_e.1, afsm_e.2); }"
              , "        }"
              ] )
    (_, Just (KRange v lo hi)) -> do
      let locals = Map.singleton v KI32
          lv = "l_" ++ v
      en  <- renderExprIn spec locals (kpWhen p)
      idx <- renderExprIn spec locals (kpIdx p)
      val <- renderExprIn spec locals (kpVal p)
      Right ( []
            , [ "        for " ++ lv ++ " in " ++ rustI32Lit lo ++ ".." ++ rustI32Lit hi ++ " {"
              , "            let _ = " ++ lv ++ ";"
              , "            let st = &self.state;"
              , "            let _ = st;"
              , "            let afsm_en: bool = " ++ en ++ ";"
              , "            if afsm_en {"
              , "                let afsm_ix: i32 = " ++ idx ++ ";"
              , "                let afsm_v: " ++ t ++ " = " ++ val ++ ";"
              , "                afsm_wr(" ++ tgt ++ ", afsm_ix, afsm_v);"
              , "            }"
              , "        }"
              ] )

rustArrayHelpers :: String
rustArrayHelpers = unlines
  [ "#[inline]"
  , "fn afsm_rd<T: Copy>(a: &[T], i: i32, d: T) -> T {"
  , "    if i < 0 {"
  , "        d"
  , "    } else {"
  , "        match a.get(i as usize) {"
  , "            Some(v) => *v,"
  , "            None => d,"
  , "        }"
  , "    }"
  , "}"
  , ""
  , "#[inline]"
  , "fn afsm_wr<T: Copy>(a: &mut [T], i: i32, v: T) {"
  , "    if i >= 0 {"
  , "        if let Some(x) = a.get_mut(i as usize) {"
  , "            *x = v;"
  , "        }"
  , "    }"
  , "}"
  ]

--------------------------------------------------------------------------------
-- Zero-Panic Rust Helpers (no_std compatible)
--------------------------------------------------------------------------------

rustRuntimeHelpers :: String
rustRuntimeHelpers = unlines
  [ "#[inline]"
  , "fn afsm_i32_safe_quot(a: i32, b: i32) -> i32 {"
  , "    if b == 0 {"
  , "        0"
  , "    } else if a == i32::MIN && b == -1 {"
  , "        i32::MAX"
  , "    } else {"
  , "        a / b"
  , "    }"
  , "}"
  , ""
  , "#[inline]"
  , "fn afsm_i32_safe_rem(a: i32, b: i32) -> i32 {"
  , "    if b == 0 {"
  , "        0"
  , "    } else if a == i32::MIN && b == -1 {"
  , "        0"
  , "    } else {"
  , "        a % b"
  , "    }"
  , "}"
  , ""
  , "#[inline]"
  , "fn afsm_i64_safe_quot(a: i64, b: i64) -> i64 {"
  , "    if b == 0 {"
  , "        0"
  , "    } else if a == i64::MIN && b == -1 {"
  , "        i64::MAX"
  , "    } else {"
  , "        a / b"
  , "    }"
  , "}"
  , ""
  , "#[inline]"
  , "fn afsm_i64_safe_rem(a: i64, b: i64) -> i64 {"
  , "    if b == 0 {"
  , "        0"
  , "    } else if a == i64::MIN && b == -1 {"
  , "        0"
  , "    } else {"
  , "        a % b"
  , "    }"
  , "}"
  , ""
  , "#[inline]"
  , "fn afsm_fixed_mul_sat(a: i64, b: i64, scale: i64) -> i64 {"
  , "    if scale <= 0 || a == 0 || b == 0 {"
  , "        return 0;"
  , "    }"
  , "    let q: i128 = ((a as i128) * (b as i128)) / (scale as i128);"
  , "    if q < (i64::MIN as i128) {"
  , "        i64::MIN"
  , "    } else if q > (i64::MAX as i128) {"
  , "        i64::MAX"
  , "    } else {"
  , "        q as i64"
  , "    }"
  , "}"
  , ""
  , "#[inline]"
  , "fn afsm_i32_min(a: i32, b: i32) -> i32 { if a < b { a } else { b } }"
  , "#[inline]"
  , "fn afsm_i32_max(a: i32, b: i32) -> i32 { if a > b { a } else { b } }"
  , "#[inline]"
  , "fn afsm_i64_min(a: i64, b: i64) -> i64 { if a < b { a } else { b } }"
  , "#[inline]"
  , "fn afsm_i64_max(a: i64, b: i64) -> i64 { if a > b { a } else { b } }"
  , "#[inline]"
  , "fn afsm_f64_abs(x: f64) -> f64 { f64::from_bits(x.to_bits() & 0x7fff_ffff_ffff_ffffu64) }"
  , "#[inline]"
  , "fn afsm_f64_min(a: f64, b: f64) -> f64 { if a < b { a } else { b } }"
  , "#[inline]"
  , "fn afsm_f64_max(a: f64, b: f64) -> f64 { if a > b { a } else { b } }"
  ]
