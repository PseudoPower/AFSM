{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE KindSignatures #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Circuit
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  non-portable (GADTs, KindSignatures)
--
-- Typed circuit reification, structural analysis, compilation, and diagram
-- rendering (Mermaid, Graphviz DOT, and ASCII), fulfilling AFSM's 2016
-- @Control.AFSM.Draft.SMP@ and @Pretty@ roadmap.
--
-- 'CircuitF' is parameterized over an underlying component representation @f@:
--
-- * @'Circuit' m = 'CircuitF' ('SomePSM' m)@ compiles to fast existential
--   'SomePSM' machines.
-- * @'SnapCircuit' m = 'CircuitF' ('SnapPSM' m)@ lets a __single__ @proc@
--   definition both render to Mermaid/DOT/ASCII topology diagrams __and__
--   compile directly to a whole-network JSON-snapshottable 'SnapPSM'.
-----------------------------------------------------------------------------

module AFSM.Circuit
  ( -- * Typed Circuit GADT
    CircuitF(..)
  , Circuit
  , SnapCircuit

    -- * Smart Constructors
  , component
  , snapComponent
  , primCircuit
  , namedArr
  , namedLoop

    -- * Compilation to Executable State Machines
  , compileCircuitF
  , compileAcyclicCircuitF
  , compileCircuit
  , compileSnapCircuit

    -- * Structural Inspection & Metrics
  , CircuitStats(..)
  , circuitStats
  , componentNames

    -- * Topology Rendering
  , renderMermaid
  , renderDot
  , renderASCII
  ) where

import Control.Arrow (Arrow(..), ArrowChoice(..), ArrowLoop(..))
import Control.Category (Category(..))
import Control.Monad.Fix (MonadFix)
import Control.Monad.Trans.State.Strict (State, execState, get, modify')
import Data.Aeson (FromJSON, ToJSON)
import Data.Kind (Type)
import Prelude hiding (id, (.))

import AFSM.Para
import AFSM.Snapshot

--------------------------------------------------------------------------------
-- Typed Circuit GADT
--------------------------------------------------------------------------------

-- | Reified arrow circuit AST parameterized over a primitive machine type
-- @f :: Type -> Type -> Type@.
data CircuitF (f :: Type -> Type -> Type) a b where
  CId     :: CircuitF f a a
  CArr    :: String -> (a -> b) -> CircuitF f a b
  CPrim   :: String -> f a b -> CircuitF f a b
  CSeq    :: CircuitF f a b -> CircuitF f b c -> CircuitF f a c
  CFirst  :: CircuitF f a b -> CircuitF f (a, c) (b, c)
  CSecond :: CircuitF f a b -> CircuitF f (c, a) (c, b)
  CPar    :: CircuitF f a b -> CircuitF f c d -> CircuitF f (a, c) (b, d)
  CFanout :: CircuitF f a b -> CircuitF f a c -> CircuitF f a (b, c)
  CLeft   :: CircuitF f a b -> CircuitF f (Either a c) (Either b c)
  CRight  :: CircuitF f a b -> CircuitF f (Either c a) (Either c b)
  CChoice :: CircuitF f a b -> CircuitF f c d -> CircuitF f (Either a c) (Either b d)
  CFanin  :: CircuitF f a c -> CircuitF f b c -> CircuitF f (Either a b) c
  CLoop   :: String -> CircuitF f (a, c) (b, c) -> CircuitF f a b

-- | Typed circuit over 'SomePSM' components.
type Circuit m = CircuitF (SomePSM m)

-- | Typed circuit over JSON-snapshottable 'SnapPSM' components.
type SnapCircuit m = CircuitF (SnapPSM m)

--------------------------------------------------------------------------------
-- Smart Constructors
--------------------------------------------------------------------------------

-- | Lift a named 'PSM' into a 'Circuit'.
component :: String -> PSM m s a b -> Circuit m a b
component name psm = CPrim name (hidePSM psm)

-- | Lift a named JSON-serializable 'PSM' into a 'SnapCircuit'.
snapComponent :: (ToJSON s, FromJSON s) => String -> PSM m s a b -> SnapCircuit m a b
snapComponent name psm = CPrim name (snapPSM psm)

-- | Lift an arbitrary primitive arrow/machine @f a b@ into 'CircuitF'.
primCircuit :: String -> f a b -> CircuitF f a b
primCircuit = CPrim

-- | Lift a pure function with a human-readable diagram label.
namedArr :: String -> (a -> b) -> CircuitF f a b
namedArr = CArr

-- | Construct a feedback loop with an explicit human-readable diagram label.
namedLoop :: String -> CircuitF f (a, c) (b, c) -> CircuitF f a b
namedLoop = CLoop

--------------------------------------------------------------------------------
-- Instances (Zero Constraints Required at AST Construction Time)
--------------------------------------------------------------------------------

instance Functor (CircuitF f a) where
  fmap g c = CSeq c (CArr "fmap" g)

instance Applicative (CircuitF f a) where
  pure b = CArr "const" (const b)
  cf <*> cx = CSeq (CFanout cf cx) (CArr "ap" (uncurry ($)))

instance Category (CircuitF f) where
  id = CId
  g . f = CSeq f g

instance Arrow (CircuitF f) where
  arr = CArr "arr"
  first = CFirst
  second = CSecond
  (***) = CPar
  (&&&) = CFanout

instance ArrowChoice (CircuitF f) where
  left = CLeft
  right = CRight
  (+++) = CChoice
  (|||) = CFanin

instance ArrowLoop (CircuitF f) where
  loop = CLoop "loop"

--------------------------------------------------------------------------------
-- Compilation
--------------------------------------------------------------------------------

-- | Compile a 'CircuitF' AST into any target supporting 'ArrowChoice' and
-- 'ArrowLoop'.
compileCircuitF :: (ArrowChoice f, ArrowLoop f) => CircuitF f a b -> f a b
compileCircuitF CId              = id
compileCircuitF (CArr _ fn)      = arr fn
compileCircuitF (CPrim _ prim)   = prim
compileCircuitF (CSeq c1 c2)     = compileCircuitF c2 . compileCircuitF c1
compileCircuitF (CFirst c)       = first (compileCircuitF c)
compileCircuitF (CSecond c)      = second (compileCircuitF c)
compileCircuitF (CPar c1 c2)     = compileCircuitF c1 *** compileCircuitF c2
compileCircuitF (CFanout c1 c2)  = compileCircuitF c1 &&& compileCircuitF c2
compileCircuitF (CLeft c)        = left (compileCircuitF c)
compileCircuitF (CRight c)       = right (compileCircuitF c)
compileCircuitF (CChoice c1 c2)  = compileCircuitF c1 +++ compileCircuitF c2
compileCircuitF (CFanin c1 c2)   = compileCircuitF c1 ||| compileCircuitF c2
compileCircuitF (CLoop _ body)   = loop (compileCircuitF body)

-- | Compile a loop-free 'CircuitF' AST into a target that only implements
-- 'ArrowChoice' (without requiring 'ArrowLoop' / 'MonadFix').
-- Returns 'Nothing' if the circuit contains any 'CLoop' feedback nodes.
compileAcyclicCircuitF :: ArrowChoice f => CircuitF f a b -> Maybe (f a b)
compileAcyclicCircuitF CId             = Just id
compileAcyclicCircuitF (CArr _ fn)     = Just (arr fn)
compileAcyclicCircuitF (CPrim _ prim)  = Just prim
compileAcyclicCircuitF (CSeq c1 c2)    = (.) <$> compileAcyclicCircuitF c2 <*> compileAcyclicCircuitF c1
compileAcyclicCircuitF (CFirst c)      = first <$> compileAcyclicCircuitF c
compileAcyclicCircuitF (CSecond c)     = second <$> compileAcyclicCircuitF c
compileAcyclicCircuitF (CPar c1 c2)    = (***) <$> compileAcyclicCircuitF c1 <*> compileAcyclicCircuitF c2
compileAcyclicCircuitF (CFanout c1 c2) = (&&&) <$> compileAcyclicCircuitF c1 <*> compileAcyclicCircuitF c2
compileAcyclicCircuitF (CLeft c)       = left <$> compileAcyclicCircuitF c
compileAcyclicCircuitF (CRight c)      = right <$> compileAcyclicCircuitF c
compileAcyclicCircuitF (CChoice c1 c2) = (+++) <$> compileAcyclicCircuitF c1 <*> compileAcyclicCircuitF c2
compileAcyclicCircuitF (CFanin c1 c2)  = (|||) <$> compileAcyclicCircuitF c1 <*> compileAcyclicCircuitF c2
compileAcyclicCircuitF (CLoop _ _)     = Nothing

-- | Compile a 'Circuit' into a flat existential 'SomePSM'.
compileCircuit :: MonadFix m => Circuit m a b -> SomePSM m a b
compileCircuit = compileCircuitF

-- | Compile a 'SnapCircuit' into a flat JSON-snapshottable 'SnapPSM'.
compileSnapCircuit :: MonadFix m => SnapCircuit m a b -> SnapPSM m a b
compileSnapCircuit = compileCircuitF

--------------------------------------------------------------------------------
-- Structural Inspection & Metrics
--------------------------------------------------------------------------------

-- | Summary statistics describing a reified 'CircuitF' topology.
data CircuitStats = CircuitStats
  { csPrimitives    :: !Int
  , csPureArrows    :: !Int
  , csIdentities    :: !Int
  , csBranches      :: !Int
  , csFeedbackLoops :: !Int
  , csMaxDepth      :: !Int
  } deriving (Eq, Show)

combineStats :: Int -> CircuitStats -> CircuitStats -> CircuitStats
combineStats extraBranch s1 s2 = CircuitStats
  { csPrimitives    = csPrimitives s1 + csPrimitives s2
  , csPureArrows    = csPureArrows s1 + csPureArrows s2
  , csIdentities    = csIdentities s1 + csIdentities s2
  , csBranches      = csBranches s1 + csBranches s2 + extraBranch
  , csFeedbackLoops = csFeedbackLoops s1 + csFeedbackLoops s2
  , csMaxDepth      = 1 + max (csMaxDepth s1) (csMaxDepth s2)
  }

bumpDepth :: Int -> Int -> CircuitStats -> CircuitStats
bumpDepth extraBranch extraLoop s = s
  { csBranches      = csBranches s + extraBranch
  , csFeedbackLoops = csFeedbackLoops s + extraLoop
  , csMaxDepth      = 1 + csMaxDepth s
  }

-- | Compute structural metrics for a 'CircuitF' AST.
circuitStats :: CircuitF f a b -> CircuitStats
circuitStats CId              = CircuitStats 0 0 1 0 0 1
circuitStats (CArr _ _)       = CircuitStats 0 1 0 0 0 1
circuitStats (CPrim _ _)      = CircuitStats 1 0 0 0 0 1
circuitStats (CSeq c1 c2)     = combineStats 0 (circuitStats c1) (circuitStats c2)
circuitStats (CFirst c)       = bumpDepth 0 0 (circuitStats c)
circuitStats (CSecond c)      = bumpDepth 0 0 (circuitStats c)
circuitStats (CPar c1 c2)     = combineStats 0 (circuitStats c1) (circuitStats c2)
circuitStats (CFanout c1 c2)  = combineStats 0 (circuitStats c1) (circuitStats c2)
circuitStats (CLeft c)        = bumpDepth 1 0 (circuitStats c)
circuitStats (CRight c)       = bumpDepth 1 0 (circuitStats c)
circuitStats (CChoice c1 c2)  = combineStats 1 (circuitStats c1) (circuitStats c2)
circuitStats (CFanin c1 c2)   = combineStats 1 (circuitStats c1) (circuitStats c2)
circuitStats (CLoop _ body)   = bumpDepth 0 1 (circuitStats body)

-- | Extract all 'CPrim' component names in left-to-right structural order.
componentNames :: CircuitF f a b -> [String]
componentNames = flip go []
  where
    go :: CircuitF f x y -> [String] -> [String]
    go CId acc              = acc
    go (CArr _ _) acc       = acc
    go (CPrim name _) acc   = name : acc
    go (CSeq c1 c2) acc     = go c1 (go c2 acc)
    go (CFirst c) acc       = go c acc
    go (CSecond c) acc      = go c acc
    go (CPar c1 c2) acc     = go c1 (go c2 acc)
    go (CFanout c1 c2) acc  = go c1 (go c2 acc)
    go (CLeft c) acc        = go c acc
    go (CRight c) acc       = go c acc
    go (CChoice c1 c2) acc  = go c1 (go c2 acc)
    go (CFanin c1 c2) acc   = go c1 (go c2 acc)
    go (CLoop _ body) acc   = go body acc

--------------------------------------------------------------------------------
-- Internal Netlist Lowering for Mermaid & Graphviz DOT
--------------------------------------------------------------------------------

data NodeKind
  = PrimNode
  | PureNode
  | JunctionNode
  | LoopNode
  deriving (Eq, Show)

data GNode = GNode !String !NodeKind !String

data EdgeStyle
  = SolidEdge
  | ChoiceEdge
  | FeedbackEdge
  deriving (Eq, Show)

data GEdge = GEdge !String !String !EdgeStyle !(Maybe String)

data Wire = Wire !String !EdgeStyle !(Maybe String)

wirePort :: Wire -> String
wirePort (Wire p _ _) = p

data GraphBuilder = GraphBuilder
  { gbNextId :: !Int
  , gbNodes  :: ![GNode]
  , gbEdges  :: ![GEdge]
  }

allocNode :: NodeKind -> String -> State GraphBuilder String
allocNode kind lbl = do
  gb <- get
  let !k   = gbNextId gb
      !nid = "n" ++ show k
      !nd  = GNode nid kind lbl
  modify' $ \s -> s
    { gbNextId = k + 1
    , gbNodes  = nd : gbNodes s
    }
  pure nid

emitEdge :: Wire -> String -> Maybe String -> State GraphBuilder ()
emitEdge (Wire src st mLbl) dst fallbackLbl =
  let chosenLbl = case mLbl of
        Just _  -> mLbl
        Nothing -> fallbackLbl
      !edge = GEdge src dst st chosenLbl
  in modify' $ \s -> s { gbEdges = edge : gbEdges s }

lowerNet :: CircuitF f a b -> Wire -> State GraphBuilder Wire
lowerNet CId inWire = pure inWire
lowerNet (CArr lbl _) inWire = do
  nid <- allocNode PureNode lbl
  emitEdge inWire nid Nothing
  pure (Wire nid SolidEdge Nothing)
lowerNet (CPrim name _) inWire = do
  nid <- allocNode PrimNode name
  emitEdge inWire nid Nothing
  pure (Wire nid SolidEdge Nothing)
lowerNet (CSeq c1 c2) inWire = do
  midWire <- lowerNet c1 inWire
  lowerNet c2 midWire
lowerNet (CFirst c) inWire = do
  splitId <- allocNode JunctionNode "split"
  emitEdge inWire splitId Nothing
  w1 <- lowerNet c (Wire splitId SolidEdge (Just "fst"))
  joinId <- allocNode JunctionNode "pair"
  emitEdge w1 joinId (Just "fst")
  emitEdge (Wire splitId SolidEdge (Just "snd (pass)")) joinId Nothing
  pure (Wire joinId SolidEdge Nothing)
lowerNet (CSecond c) inWire = do
  splitId <- allocNode JunctionNode "split"
  emitEdge inWire splitId Nothing
  w2 <- lowerNet c (Wire splitId SolidEdge (Just "snd"))
  joinId <- allocNode JunctionNode "pair"
  emitEdge (Wire splitId SolidEdge (Just "fst (pass)")) joinId Nothing
  emitEdge w2 joinId (Just "snd")
  pure (Wire joinId SolidEdge Nothing)
lowerNet (CPar c1 c2) inWire = do
  splitId <- allocNode JunctionNode "split"
  emitEdge inWire splitId Nothing
  w1 <- lowerNet c1 (Wire splitId SolidEdge (Just "fst"))
  w2 <- lowerNet c2 (Wire splitId SolidEdge (Just "snd"))
  joinId <- allocNode JunctionNode "pair"
  emitEdge w1 joinId (Just "fst")
  emitEdge w2 joinId (Just "snd")
  pure (Wire joinId SolidEdge Nothing)
lowerNet (CFanout c1 c2) inWire = do
  forkId <- allocNode JunctionNode "fanout"
  emitEdge inWire forkId Nothing
  w1 <- lowerNet c1 (Wire forkId SolidEdge (Just "1"))
  w2 <- lowerNet c2 (Wire forkId SolidEdge (Just "2"))
  joinId <- allocNode JunctionNode "pair"
  emitEdge w1 joinId (Just "1")
  emitEdge w2 joinId (Just "2")
  pure (Wire joinId SolidEdge Nothing)
lowerNet (CLeft c) inWire = do
  brId <- allocNode JunctionNode "either"
  emitEdge inWire brId Nothing
  wL <- lowerNet c (Wire brId ChoiceEdge (Just "Left"))
  mgId <- allocNode JunctionNode "merge"
  emitEdge wL mgId (Just "Left")
  emitEdge (Wire brId ChoiceEdge (Just "Right (pass)")) mgId Nothing
  pure (Wire mgId SolidEdge Nothing)
lowerNet (CRight c) inWire = do
  brId <- allocNode JunctionNode "either"
  emitEdge inWire brId Nothing
  wR <- lowerNet c (Wire brId ChoiceEdge (Just "Right"))
  mgId <- allocNode JunctionNode "merge"
  emitEdge (Wire brId ChoiceEdge (Just "Left (pass)")) mgId Nothing
  emitEdge wR mgId (Just "Right")
  pure (Wire mgId SolidEdge Nothing)
lowerNet (CChoice c1 c2) inWire = do
  brId <- allocNode JunctionNode "either"
  emitEdge inWire brId Nothing
  wL <- lowerNet c1 (Wire brId ChoiceEdge (Just "Left"))
  wR <- lowerNet c2 (Wire brId ChoiceEdge (Just "Right"))
  mgId <- allocNode JunctionNode "merge"
  emitEdge wL mgId (Just "Left")
  emitEdge wR mgId (Just "Right")
  pure (Wire mgId SolidEdge Nothing)
lowerNet (CFanin c1 c2) inWire = do
  brId <- allocNode JunctionNode "fanin"
  emitEdge inWire brId Nothing
  wL <- lowerNet c1 (Wire brId ChoiceEdge (Just "Left"))
  wR <- lowerNet c2 (Wire brId ChoiceEdge (Just "Right"))
  mgId <- allocNode JunctionNode "merge"
  emitEdge wL mgId (Just "Left")
  emitEdge wR mgId (Just "Right")
  pure (Wire mgId SolidEdge Nothing)
lowerNet (CLoop name body) inWire = do
  loopIn <- allocNode LoopNode ("loop: " ++ name)
  emitEdge inWire loopIn Nothing
  wBody <- lowerNet body (Wire loopIn SolidEdge Nothing)
  loopOut <- allocNode LoopNode ("exit: " ++ name)
  emitEdge wBody loopOut (Just "out")
  emitEdge (Wire (wirePort wBody) FeedbackEdge (Just "feedback")) loopIn Nothing
  pure (Wire loopOut SolidEdge Nothing)

buildNetlist :: CircuitF f a b -> ([GNode], [GEdge])
buildNetlist circuit =
  let initBuilder = GraphBuilder 1 [] []
      finalBuilder = execState
        (do outWire <- lowerNet circuit (Wire "in" SolidEdge Nothing)
            emitEdge outWire "out" Nothing)
        initBuilder
  in (reverse (gbNodes finalBuilder), reverse (gbEdges finalBuilder))

sanitizeQuote :: String -> String
sanitizeQuote = concatMap escapeChar
  where
    escapeChar '"'  = "'"
    escapeChar '\\' = "/"
    escapeChar '\n' = " "
    escapeChar c    = [c]

--------------------------------------------------------------------------------
-- Mermaid, Graphviz DOT & ASCII Renderers
--------------------------------------------------------------------------------

-- | Render a 'CircuitF' topology as a Mermaid @flowchart LR@ diagram with
-- quoted labels and dashed choice/feedback edges.
renderMermaid :: CircuitF f a b -> String
renderMermaid circuit =
  let (nodes, edges) = buildNetlist circuit
      header =
        [ "flowchart LR"
        , "  in([\"in\"])"
        , "  out([\"out\"])"
        ]
      nodeLines = map formatMermaidNode nodes
      edgeLines = map formatMermaidEdge edges
  in unlines (header ++ nodeLines ++ edgeLines)
  where
    formatMermaidNode (GNode nid _ lbl) =
      "  " ++ nid ++ "[\"" ++ sanitizeQuote lbl ++ "\"]"

    formatMermaidEdge (GEdge src dst style mLbl) =
      let arrow = case style of
            SolidEdge    -> "-->"
            ChoiceEdge   -> "-.->"
            FeedbackEdge -> "-.->"
          labelPart = case mLbl of
            Nothing  -> ""
            Just lbl -> "|\"" ++ sanitizeQuote lbl ++ "\"|"
      in "  " ++ src ++ " " ++ arrow ++ labelPart ++ " " ++ dst

-- | Render a 'CircuitF' topology as a Graphviz DOT @digraph AFSM@.
renderDot :: CircuitF f a b -> String
renderDot circuit =
  let (nodes, edges) = buildNetlist circuit
      header =
        [ "digraph AFSM {"
        , "  rankdir=LR;"
        , "  in [label=\"in\", shape=oval];"
        , "  out [label=\"out\", shape=oval];"
        ]
      nodeLines = map formatDotNode nodes
      edgeLines = map formatDotEdge edges
  in unlines (header ++ nodeLines ++ edgeLines ++ ["}"])
  where
    formatDotNode (GNode nid kind lbl) =
      let shapeAttr = case kind of
            PrimNode     -> "shape=box, style=bold"
            PureNode     -> "shape=box, style=rounded"
            JunctionNode -> "shape=diamond"
            LoopNode     -> "shape=hexagon"
      in "  " ++ nid ++ " [label=\"" ++ sanitizeQuote lbl ++ "\", " ++ shapeAttr ++ "];"

    formatDotEdge (GEdge src dst style mLbl) =
      let attrs = case (style, mLbl) of
            (SolidEdge, Nothing)    -> ""
            (SolidEdge, Just l)     -> " [label=\"" ++ sanitizeQuote l ++ "\"]"
            (ChoiceEdge, Nothing)   -> " [style=dashed]"
            (ChoiceEdge, Just l)    -> " [style=dashed, label=\"" ++ sanitizeQuote l ++ "\"]"
            (FeedbackEdge, Nothing) -> " [style=dashed, constraint=false]"
            (FeedbackEdge, Just l)  -> " [style=dashed, constraint=false, label=\"" ++ sanitizeQuote l ++ "\"]"
      in "  " ++ src ++ " -> " ++ dst ++ attrs ++ ";"

-- | Render a 'CircuitF' topology as a human-readable ASCII signal-flow diagram.
renderASCII :: CircuitF f a b -> String
renderASCII circuit =
  unlines (["[in]", "  |", "  v"] ++ indentBlock 0 (asciiCircuit circuit) ++ ["  |", "  v", "[out]"])
  where
    indentBlock :: Int -> [String] -> [String]
    indentBlock n = map (replicate n ' ' ++)

    asciiCircuit :: CircuitF f x y -> [String]
    asciiCircuit CId =
      ["(id)"]
    asciiCircuit (CArr lbl _) =
      ["(" ++ lbl ++ ")"]
    asciiCircuit (CPrim name _) =
      let inner = "[ " ++ name ++ " ]"
          bar   = "+" ++ replicate (length inner) '-' ++ "+"
      in [bar, "|" ++ inner ++ "|", bar]
    asciiCircuit (CSeq c1 c2) =
      asciiCircuit c1 ++ ["  |", "  v"] ++ asciiCircuit c2
    asciiCircuit (CFirst c) =
      ["+-- split (fst / snd) --+"]
        ++ indentBlock 2 (["|-- fst -->"] ++ indentBlock 4 (asciiCircuit c))
        ++ indentBlock 2 ["|-- snd --> (pass)"]
        ++ ["+-- pair ---------------+"]
    asciiCircuit (CSecond c) =
      ["+-- split (fst / snd) --+"]
        ++ indentBlock 2 ["|-- fst --> (pass)"]
        ++ indentBlock 2 (["|-- snd -->"] ++ indentBlock 4 (asciiCircuit c))
        ++ ["+-- pair ---------------+"]
    asciiCircuit (CPar c1 c2) =
      ["+-- parallel (***) -----+"]
        ++ indentBlock 2 (["|-- fst -->"] ++ indentBlock 4 (asciiCircuit c1))
        ++ indentBlock 2 (["|-- snd -->"] ++ indentBlock 4 (asciiCircuit c2))
        ++ ["+-- pair ---------------+"]
    asciiCircuit (CFanout c1 c2) =
      ["+-- fanout (&&&) -------+"]
        ++ indentBlock 2 (["|-- (1) -->"] ++ indentBlock 4 (asciiCircuit c1))
        ++ indentBlock 2 (["|-- (2) -->"] ++ indentBlock 4 (asciiCircuit c2))
        ++ ["+-- pair ---------------+"]
    asciiCircuit (CLeft c) =
      ["+-- choice (left) ------+"]
        ++ indentBlock 2 (["|-? Left  -->"] ++ indentBlock 4 (asciiCircuit c))
        ++ indentBlock 2 ["|-? Right --> (pass)"]
        ++ ["+-- merge --------------+"]
    asciiCircuit (CRight c) =
      ["+-- choice (right) -----+"]
        ++ indentBlock 2 ["|-? Left  --> (pass)"]
        ++ indentBlock 2 (["|-? Right -->"] ++ indentBlock 4 (asciiCircuit c))
        ++ ["+-- merge --------------+"]
    asciiCircuit (CChoice c1 c2) =
      ["+-- choice (+++) -------+"]
        ++ indentBlock 2 (["|-? Left  -->"] ++ indentBlock 4 (asciiCircuit c1))
        ++ indentBlock 2 (["|-? Right -->"] ++ indentBlock 4 (asciiCircuit c2))
        ++ ["+-- merge --------------+"]
    asciiCircuit (CFanin c1 c2) =
      ["+-- fanin (|||) --------+"]
        ++ indentBlock 2 (["|-? Left  -->"] ++ indentBlock 4 (asciiCircuit c1))
        ++ indentBlock 2 (["|-? Right -->"] ++ indentBlock 4 (asciiCircuit c2))
        ++ ["+-- merge --------------+"]
    asciiCircuit (CLoop name body) =
      ["+==<< loop: " ++ name ++ " <<==+"]
        ++ indentBlock 2 (asciiCircuit body)
        ++ ["+==>> feedback (" ++ name ++ ") >>==+"]
