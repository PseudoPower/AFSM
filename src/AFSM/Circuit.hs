{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExistentialQuantification #-}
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
-- Portability :  non-portable (ExistentialQuantification, GADTs, KindSignatures)
--
-- Typed circuit reification, structural analysis, compilation, schema-hashed
-- named checkpointing, and diagram rendering (Mermaid, Graphviz DOT, and
-- ASCII), fulfilling AFSM's 2016 @Control.AFSM.Draft.SMP@ and @Pretty@
-- roadmap.
--
-- 'CircuitF' is parameterized over an underlying component representation @f@:
--
-- * @'Circuit' m = 'CircuitF' ('SomePSM' m)@ compiles to fast existential
--   'SomePSM' machines.
-- * @'SnapCircuit' m = 'CircuitF' ('SnapPSM' m)@ lets a __single__ @proc@
--   definition render to Mermaid/DOT/ASCII topology diagrams, compile to a
--   whole-network JSON-snapshottable 'SnapPSM', or compile to a
--   schema-hashed, component-keyed 'NamedSnapPSM' resilient to pure refactors.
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
  , componentKeys
  , circuitSchemaHash

    -- * Versioned, Schema-Hashed Named Checkpoints
  , CircuitSnapshot(..)
  , circuitSnapshotVersion
  , snapshotSnapCircuit
  , checkpointSnapCircuitJSON
  , restoreSnapCircuitFrom
  , restoreSnapCircuitJSON

    -- * Runtime Named & Schema-Hashed Compiled Machine
  , NamedSnapPSM
  , compileNamedSnapCircuit
  , namedSchemaHash
  , namedComponentKeys
  , stepNamedSnapPSM
  , execNamedSnapPSM
  , evalNamedSnapPSM
  , stepPureNamedSnapPSM
  , execPureNamedSnapPSM
  , evalPureNamedSnapPSM
  , checkpointNamedSnapshot
  , checkpointNamedJSON
  , restoreNamedSnapshot
  , restoreNamedJSON

    -- * Topology Rendering
  , renderMermaid
  , renderDot
  , renderASCII
  ) where

import Control.Arrow (Arrow(..), ArrowChoice(..), ArrowLoop(..))
import Control.Category (Category(..))
import Control.Monad.Fix (MonadFix)
import Control.Monad.Trans.State.Strict (State, StateT(..), evalState, evalStateT, execState, get, modify', put)
import Data.Aeson (FromJSON(..), ToJSON(..), Value, (.:), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import Data.Bits (shiftR, xor)
import qualified Data.ByteString.Lazy as BL
import Data.Char (ord)
import Data.Functor.Identity (Identity(..))
import Data.Kind (Type)
import qualified Data.List as List
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Word (Word32, Word64, Word8)
import Numeric (showHex)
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
-- Collision-Free Keys, Canonical Schema Hashing & Named Checkpoints
--------------------------------------------------------------------------------

-- | Current format version for 'CircuitSnapshot'.
circuitSnapshotVersion :: Int
circuitSnapshotVersion = 1

-- | Versioned, schema-hashed, component-keyed snapshot of a 'SnapCircuit' or
-- 'NamedSnapPSM'.
--
-- Encodes to a JSON object with explicit fields @"version"@, @"schemaHash"@,
-- and @"components"@.
data CircuitSnapshot = CircuitSnapshot
  { csVersion    :: !Int
  , csSchemaHash :: !String
  , csEntries    :: !(Map String Value)
  } deriving (Eq, Show)

instance ToJSON CircuitSnapshot where
  toJSON snap = Aeson.object
    [ Key.fromString "version"    .= csVersion snap
    , Key.fromString "schemaHash" .= csSchemaHash snap
    , Key.fromString "components" .= csEntries snap
    ]

instance FromJSON CircuitSnapshot where
  parseJSON = Aeson.withObject "CircuitSnapshot" $ \obj -> do
    ver     <- obj .: Key.fromString "version"
    hash    <- obj .: Key.fromString "schemaHash"
    entries <- obj .: Key.fromString "components"
    pure CircuitSnapshot
      { csVersion    = ver
      , csSchemaHash = hash
      , csEntries    = entries
      }

data KeyAlloc = KeyAlloc
  { kaCounts :: !(Map String Int)
  , kaUsed   :: !(Set String)
  , kaNext   :: !(Map String Int)
  }

initKeyAlloc :: CircuitF f a b -> KeyAlloc
initKeyAlloc circuit =
  let names  = componentNames circuit
      counts = List.foldl' (\m n -> Map.insertWith (+) n (1 :: Int) m) Map.empty names
  in KeyAlloc
       { kaCounts = counts
       , kaUsed   = Set.fromList names
       , kaNext   = Map.empty
       }

allocKeyWith :: Monad m => String -> StateT KeyAlloc m String
allocKeyWith name = do
  ka <- get
  let count = Map.findWithDefault 0 name (kaCounts ka)
  if count <= 1
    then pure name
    else do
      let start               = Map.findWithDefault 1 name (kaNext ka)
          (chosen, nextStart) = pickFree (kaUsed ka) start
      put ka
        { kaUsed = Set.insert chosen (kaUsed ka)
        , kaNext = Map.insert name nextStart (kaNext ka)
        }
      pure chosen
  where
    pickFree used !k =
      let candidate = name ++ "#" ++ show k
      in if Set.member candidate used
           then pickFree used (k + 1)
           else (candidate, k + 1)

-- | Assign globally unique, collision-free keys to every 'CPrim' node in
-- left-to-right structural order (matching 'componentNames').
--
-- Raw names occurring exactly once keep their literal name. Duplicate raw
-- names are disambiguated with @\"#1\"@, @\"#2\"@, ... while skipping any
-- candidate that collides with another component's literal name or a
-- previously assigned key.
componentKeys :: CircuitF f a b -> [String]
componentKeys circuit =
  evalState (traverse allocKeyWith (componentNames circuit)) (initKeyAlloc circuit)

data SchemaNode
  = SEmpty
  | SPrim !String
  | SSeq ![SchemaNode]
  | SFirst !SchemaNode
  | SSecond !SchemaNode
  | SPar !SchemaNode !SchemaNode
  | SFanout !SchemaNode !SchemaNode
  | SLeft !SchemaNode
  | SRight !SchemaNode
  | SChoice !SchemaNode !SchemaNode
  | SFanin !SchemaNode !SchemaNode
  | SLoop !String !SchemaNode
  deriving (Eq, Show)

seqSchemaNodes :: SchemaNode -> SchemaNode -> SchemaNode
seqSchemaNodes SEmpty s2 = s2
seqSchemaNodes s1 SEmpty = s1
seqSchemaNodes s1 s2 =
  case flatten s1 ++ flatten s2 of
    []  -> SEmpty
    [x] -> x
    xs  -> SSeq xs
  where
    flatten (SSeq ys) = ys
    flatten y         = [y]

firstSchemaNode :: SchemaNode -> SchemaNode
firstSchemaNode SEmpty = SEmpty
firstSchemaNode s      = SFirst s

secondSchemaNode :: SchemaNode -> SchemaNode
secondSchemaNode SEmpty = SEmpty
secondSchemaNode s      = SSecond s

parSchemaNodes :: SchemaNode -> SchemaNode -> SchemaNode
parSchemaNodes SEmpty SEmpty = SEmpty
parSchemaNodes s1 s2         = SPar s1 s2

fanoutSchemaNodes :: SchemaNode -> SchemaNode -> SchemaNode
fanoutSchemaNodes SEmpty SEmpty = SEmpty
fanoutSchemaNodes s1 s2         = SFanout s1 s2

buildSchema :: CircuitF f x y -> State KeyAlloc SchemaNode
buildSchema CId               = pure SEmpty
buildSchema (CArr _ _)        = pure SEmpty
buildSchema (CPrim rawName _) = SPrim <$> allocKeyWith rawName
buildSchema (CSeq c1 c2)      = seqSchemaNodes <$> buildSchema c1 <*> buildSchema c2
buildSchema (CFirst c)        = firstSchemaNode <$> buildSchema c
buildSchema (CSecond c)       = secondSchemaNode <$> buildSchema c
buildSchema (CPar c1 c2)      = parSchemaNodes <$> buildSchema c1 <*> buildSchema c2
buildSchema (CFanout c1 c2)   = fanoutSchemaNodes <$> buildSchema c1 <*> buildSchema c2
buildSchema (CLeft c)         = SLeft <$> buildSchema c
buildSchema (CRight c)        = SRight <$> buildSchema c
buildSchema (CChoice c1 c2)   = SChoice <$> buildSchema c1 <*> buildSchema c2
buildSchema (CFanin c1 c2)    = SFanin <$> buildSchema c1 <*> buildSchema c2
buildSchema (CLoop name body) = SLoop name <$> buildSchema body

fnvOffsetBasis64 :: Word64
fnvOffsetBasis64 = 0xcbf29ce484222325

fnvPrime64 :: Word64
fnvPrime64 = 0x100000001b3

fnvByte :: Word64 -> Word8 -> Word64
fnvByte !h !b = (h `xor` fromIntegral b) * fnvPrime64

fnvWord32 :: Word64 -> Word32 -> Word64
fnvWord32 !h !w =
  let !h1 = fnvByte h  (fromIntegral w)
      !h2 = fnvByte h1 (fromIntegral (w `shiftR` 8))
      !h3 = fnvByte h2 (fromIntegral (w `shiftR` 16))
  in fnvByte h3 (fromIntegral (w `shiftR` 24))

fnvString :: Word64 -> String -> Word64
fnvString !h0 s =
  let !len = fromIntegral (length s) :: Word32
      !h1  = fnvWord32 h0 len
  in List.foldl' (\h c -> fnvWord32 h (fromIntegral (ord c))) h1 s

hashSchemaNode :: Word64 -> SchemaNode -> Word64
hashSchemaNode !h SEmpty = fnvByte h 0x00
hashSchemaNode !h (SPrim key) = fnvString (fnvByte h 0x01) key
hashSchemaNode !h (SSeq xs) =
  List.foldl' hashSchemaNode (fnvWord32 (fnvByte h 0x02) (fromIntegral (length xs))) xs
hashSchemaNode !h (SFirst s) = hashSchemaNode (fnvByte h 0x03) s
hashSchemaNode !h (SSecond s) = hashSchemaNode (fnvByte h 0x04) s
hashSchemaNode !h (SPar s1 s2) =
  hashSchemaNode (hashSchemaNode (fnvByte h 0x05) s1) s2
hashSchemaNode !h (SFanout s1 s2) =
  hashSchemaNode (hashSchemaNode (fnvByte h 0x06) s1) s2
hashSchemaNode !h (SLeft s) = hashSchemaNode (fnvByte h 0x07) s
hashSchemaNode !h (SRight s) = hashSchemaNode (fnvByte h 0x08) s
hashSchemaNode !h (SChoice s1 s2) =
  hashSchemaNode (hashSchemaNode (fnvByte h 0x09) s1) s2
hashSchemaNode !h (SFanin s1 s2) =
  hashSchemaNode (hashSchemaNode (fnvByte h 0x0A) s1) s2
hashSchemaNode !h (SLoop name s) =
  hashSchemaNode (fnvString (fnvByte h 0x0B) name) s

formatHex64 :: Word64 -> String
formatHex64 w =
  let hex = showHex w ""
  in replicate (16 - length hex) '0' ++ hex

-- | Compute a deterministic 16-character lowercase hex FNV-1a 64-bit hash of
-- a circuit's canonical stateful topology.
--
-- Pure wrappers ('CId', 'CArr'), empty @first@/@second@, and associative
-- 'CSeq' groupings are normalized away so pure refactors (such as
-- @m >>> arr f@ vs @fmap f m@) yield identical schema hashes, while stateful
-- combinator slots, branch structure, loop names, and disambiguated component
-- keys remain hash-significant.
circuitSchemaHash :: CircuitF f a b -> String
circuitSchemaHash circuit =
  let schema = evalState (buildSchema circuit) (initKeyAlloc circuit)
      seed   = fnvString fnvOffsetBasis64 "AFSM-CIRCUIT-SCHEMA-1"
  in formatHex64 (hashSchemaNode seed schema)

collectSnapValues :: SnapCircuit m a b -> [Value]
collectSnapValues = flip go []
  where
    go :: SnapCircuit m x y -> [Value] -> [Value]
    go CId acc              = acc
    go (CArr _ _) acc       = acc
    go (CPrim _ prim) acc   = checkpointValue prim : acc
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

validateSnapshot :: String -> [String] -> CircuitSnapshot -> Either String (Map String Value)
validateSnapshot expectedHash expectedKeys snap
  | csVersion snap /= circuitSnapshotVersion =
      Left $ "CircuitSnapshot version mismatch: expected "
        ++ show circuitSnapshotVersion
        ++ ", got "
        ++ show (csVersion snap)
  | csSchemaHash snap /= expectedHash =
      Left $ "CircuitSnapshot schema hash mismatch: expected "
        ++ expectedHash
        ++ ", got "
        ++ csSchemaHash snap
  | not (Set.null missing) || not (Set.null extra) =
      Left $ "CircuitSnapshot component key mismatch:"
        ++ (if Set.null missing then "" else " missing keys " ++ show (Set.toAscList missing))
        ++ (if Set.null extra   then "" else " unexpected keys " ++ show (Set.toAscList extra))
  | otherwise = Right actualEntries
  where
    expectedSet   = Set.fromList expectedKeys
    actualEntries = csEntries snap
    actualSet     = Map.keysSet actualEntries
    missing       = Set.difference expectedSet actualSet
    extra         = Set.difference actualSet expectedSet

-- | Snapshot all 'CPrim' states in a 'SnapCircuit' into a versioned,
-- schema-hashed, component-keyed 'CircuitSnapshot' (omitting stateless 'CId'
-- and 'CArr' nodes).
snapshotSnapCircuit :: SnapCircuit m a b -> CircuitSnapshot
snapshotSnapCircuit circuit =
  let keys   = componentKeys circuit
      values = collectSnapValues circuit
  in CircuitSnapshot
       { csVersion    = circuitSnapshotVersion
       , csSchemaHash = circuitSchemaHash circuit
       , csEntries    = Map.fromList (zip keys values)
       }

-- | Encode a 'SnapCircuit' snapshot as lazy JSON bytes.
checkpointSnapCircuitJSON :: SnapCircuit m a b -> BL.ByteString
checkpointSnapCircuitJSON = Aeson.encode . snapshotSnapCircuit

-- | Strictly validate a 'CircuitSnapshot' and restore its component states into
-- a matching 'SnapCircuit' AST, preserving original raw node names.
restoreSnapCircuitFrom :: CircuitSnapshot -> SnapCircuit m a b -> Either String (SnapCircuit m a b)
restoreSnapCircuitFrom snap circuit = do
  let expectedHash = circuitSchemaHash circuit
      expectedKeys = componentKeys circuit
  entries <- validateSnapshot expectedHash expectedKeys snap
  evalStateT (go entries circuit) (initKeyAlloc circuit)
  where
    go :: Map String Value -> SnapCircuit n x y -> StateT KeyAlloc (Either String) (SnapCircuit n x y)
    go _ CId = pure CId
    go _ (CArr lbl fn) = pure (CArr lbl fn)
    go entries (CPrim rawName prim) = do
      key <- allocKeyWith rawName
      case Map.lookup key entries of
        Nothing  -> StateT $ \_ -> Left ("Missing snapshot entry for component '" ++ key ++ "'")
        Just val -> case restoreValue val prim of
          Left err    -> StateT $ \_ -> Left ("Component '" ++ key ++ "': " ++ err)
          Right prim' -> pure (CPrim rawName prim')
    go entries (CSeq c1 c2)      = CSeq <$> go entries c1 <*> go entries c2
    go entries (CFirst c)        = CFirst <$> go entries c
    go entries (CSecond c)       = CSecond <$> go entries c
    go entries (CPar c1 c2)      = CPar <$> go entries c1 <*> go entries c2
    go entries (CFanout c1 c2)   = CFanout <$> go entries c1 <*> go entries c2
    go entries (CLeft c)         = CLeft <$> go entries c
    go entries (CRight c)        = CRight <$> go entries c
    go entries (CChoice c1 c2)   = CChoice <$> go entries c1 <*> go entries c2
    go entries (CFanin c1 c2)    = CFanin <$> go entries c1 <*> go entries c2
    go entries (CLoop name body) = CLoop name <$> go entries body

-- | Decode JSON bytes and strictly restore them into a 'SnapCircuit'.
restoreSnapCircuitJSON :: BL.ByteString -> SnapCircuit m a b -> Either String (SnapCircuit m a b)
restoreSnapCircuitJSON bs circuit =
  Aeson.eitherDecode bs >>= (`restoreSnapCircuitFrom` circuit)

--------------------------------------------------------------------------------
-- Runtime Named & Schema-Hashed Compiled Machine
--------------------------------------------------------------------------------

-- | Compiled executable machine paired with its canonical schema hash,
-- disambiguated component keys, and checkpoint encoder/decoder closures.
--
-- Stepping only invokes 'nsMachine'; encoding and decoding closures run solely
-- on checkpoint and restore, adding zero per-tick overhead.
data NamedSnapPSM m a b = forall s. NamedSnapPSM
  { nsSchemaHash :: !String
  , nsKeys       :: ![String]
  , nsEncode     :: s -> Map String Value
  , nsDecode     :: Map String Value -> Either String s
  , nsMachine    :: !(PSM m s a b)
  }

strictPair' :: a -> b -> (a, b)
strictPair' !a !b = (a, b)
{-# INLINE strictPair' #-}

statelessNamed :: PSM m () x y -> NamedSnapPSM m x y
statelessNamed psm = NamedSnapPSM
  { nsSchemaHash = ""
  , nsKeys       = []
  , nsEncode     = const Map.empty
  , nsDecode     = const (Right ())
  , nsMachine    = psm
  }

pairNamed
  :: (s1 -> Map String Value)
  -> (Map String Value -> Either String s1)
  -> (s2 -> Map String Value)
  -> (Map String Value -> Either String s2)
  -> PSM m (s1, s2) x y
  -> NamedSnapPSM m x y
pairNamed e1 d1 e2 d2 psm = NamedSnapPSM
  { nsSchemaHash = ""
  , nsKeys       = []
  , nsEncode     = \(s1, s2) -> Map.union (e1 s1) (e2 s2)
  , nsDecode     = \entries -> do
      s1 <- d1 entries
      s2 <- d2 entries
      Right (strictPair' s1 s2)
  , nsMachine    = psm
  }

-- | Compile a 'SnapCircuit' into a fast, runtime-steppable 'NamedSnapPSM'
-- carrying its canonical schema hash and collision-free component keys.
compileNamedSnapCircuit :: MonadFix m => SnapCircuit m a b -> NamedSnapPSM m a b
compileNamedSnapCircuit circuit =
  let expectedHash = circuitSchemaHash circuit
      expectedKeys = componentKeys circuit
  in case evalState (compileNode circuit) (initKeyAlloc circuit) of
       NamedSnapPSM _ _ enc dec psm ->
         NamedSnapPSM expectedHash expectedKeys enc dec psm
  where
    compileNode :: MonadFix n => SnapCircuit n x y -> State KeyAlloc (NamedSnapPSM n x y)
    compileNode CId = pure (statelessNamed idPSM)
    compileNode (CArr _ fn) = pure (statelessNamed (arrPSM fn))
    compileNode (CPrim rawName (SnapPSM psm)) = do
      key <- allocKeyWith rawName
      pure NamedSnapPSM
        { nsSchemaHash = ""
        , nsKeys       = [key]
        , nsEncode     = \s -> Map.singleton key (Aeson.toJSON s)
        , nsDecode     = \entries ->
            case Map.lookup key entries of
              Nothing  -> Left ("Missing snapshot entry for component '" ++ key ++ "'")
              Just val -> case Aeson.fromJSON val of
                Aeson.Error err -> Left ("Component '" ++ key ++ "': " ++ err)
                Aeson.Success s -> Right s
        , nsMachine    = psm
        }
    compileNode (CSeq c1 c2) = do
      n1 <- compileNode c1
      n2 <- compileNode c2
      pure $ case (n1, n2) of
        (NamedSnapPSM _ _ e1 d1 m1, NamedSnapPSM _ _ e2 d2 m2) ->
          pairNamed e1 d1 e2 d2 (m1 >>>> m2)
    compileNode (CFirst c) = do
      n <- compileNode c
      pure $ case n of
        NamedSnapPSM _ _ e d m -> NamedSnapPSM "" [] e d (firstPSM m)
    compileNode (CSecond c) = do
      n <- compileNode c
      pure $ case n of
        NamedSnapPSM _ _ e d m -> NamedSnapPSM "" [] e d (secondPSM m)
    compileNode (CPar c1 c2) = do
      n1 <- compileNode c1
      n2 <- compileNode c2
      pure $ case (n1, n2) of
        (NamedSnapPSM _ _ e1 d1 m1, NamedSnapPSM _ _ e2 d2 m2) ->
          pairNamed e1 d1 e2 d2 (productPSM m1 m2)
    compileNode (CFanout c1 c2) = do
      n1 <- compileNode c1
      n2 <- compileNode c2
      pure $ case (n1, n2) of
        (NamedSnapPSM _ _ e1 d1 m1, NamedSnapPSM _ _ e2 d2 m2) ->
          pairNamed e1 d1 e2 d2 (fanoutPSM m1 m2)
    compileNode (CLeft c) = do
      n <- compileNode c
      pure $ case n of
        NamedSnapPSM _ _ e d m -> NamedSnapPSM "" [] e d (leftPSM m)
    compileNode (CRight c) = do
      n <- compileNode c
      pure $ case n of
        NamedSnapPSM _ _ e d m -> NamedSnapPSM "" [] e d (rightPSM m)
    compileNode (CChoice c1 c2) = do
      n1 <- compileNode c1
      n2 <- compileNode c2
      pure $ case (n1, n2) of
        (NamedSnapPSM _ _ e1 d1 m1, NamedSnapPSM _ _ e2 d2 m2) ->
          pairNamed e1 d1 e2 d2 (sumPSM m1 m2)
    compileNode (CFanin c1 c2) = do
      n1 <- compileNode c1
      n2 <- compileNode c2
      pure $ case (n1, n2) of
        (NamedSnapPSM _ _ e1 d1 m1, NamedSnapPSM _ _ e2 d2 m2) ->
          pairNamed e1 d1 e2 d2 (faninPSM m1 m2)
    compileNode (CLoop _ body) = do
      n <- compileNode body
      pure $ case n of
        NamedSnapPSM _ _ e d m -> NamedSnapPSM "" [] e d (loopPSM m)

-- | Return the canonical stateful schema hash of a compiled 'NamedSnapPSM'.
namedSchemaHash :: NamedSnapPSM m a b -> String
namedSchemaHash (NamedSnapPSM hash _ _ _ _) = hash

-- | Return the disambiguated unique component keys of a compiled 'NamedSnapPSM'.
namedComponentKeys :: NamedSnapPSM m a b -> [String]
namedComponentKeys (NamedSnapPSM _ keys _ _ _) = keys

-- | Step a 'NamedSnapPSM' on a single input.
stepNamedSnapPSM :: Monad m => NamedSnapPSM m a b -> a -> m (NamedSnapPSM m a b, b)
stepNamedSnapPSM (NamedSnapPSM hash keys enc dec psm) a = do
  (psm', b) <- stepPSM psm a
  pure (NamedSnapPSM hash keys enc dec psm', b)
{-# INLINE stepNamedSnapPSM #-}

-- | Execute a 'NamedSnapPSM' across a list of inputs.
execNamedSnapPSM :: Monad m => NamedSnapPSM m a b -> [a] -> m (NamedSnapPSM m a b, [b])
execNamedSnapPSM (NamedSnapPSM hash keys enc dec psm) xs = do
  (psm', ys) <- execPSM psm xs
  pure (NamedSnapPSM hash keys enc dec psm', ys)

-- | Execute a 'NamedSnapPSM' across a list of inputs and return only the outputs.
evalNamedSnapPSM :: Monad m => NamedSnapPSM m a b -> [a] -> m [b]
evalNamedSnapPSM (NamedSnapPSM _ _ _ _ psm) = evalPSM psm

-- | Pure specialization of 'stepNamedSnapPSM' for 'Identity'.
stepPureNamedSnapPSM :: NamedSnapPSM Identity a b -> a -> (NamedSnapPSM Identity a b, b)
stepPureNamedSnapPSM ns a = runIdentity (stepNamedSnapPSM ns a)
{-# INLINE stepPureNamedSnapPSM #-}

-- | Pure specialization of 'execNamedSnapPSM' for 'Identity'.
execPureNamedSnapPSM :: NamedSnapPSM Identity a b -> [a] -> (NamedSnapPSM Identity a b, [b])
execPureNamedSnapPSM ns xs = runIdentity (execNamedSnapPSM ns xs)

-- | Pure specialization of 'evalNamedSnapPSM' for 'Identity'.
evalPureNamedSnapPSM :: NamedSnapPSM Identity a b -> [a] -> [b]
evalPureNamedSnapPSM ns xs = runIdentity (evalNamedSnapPSM ns xs)

-- | Capture a versioned, schema-hashed, component-keyed 'CircuitSnapshot' of a
-- compiled 'NamedSnapPSM'.
checkpointNamedSnapshot :: NamedSnapPSM m a b -> CircuitSnapshot
checkpointNamedSnapshot (NamedSnapPSM hash _ enc _ psm) =
  CircuitSnapshot
    { csVersion    = circuitSnapshotVersion
    , csSchemaHash = hash
    , csEntries    = enc (getState psm)
    }

-- | Encode a 'NamedSnapPSM' checkpoint as lazy JSON bytes.
checkpointNamedJSON :: NamedSnapPSM m a b -> BL.ByteString
checkpointNamedJSON = Aeson.encode . checkpointNamedSnapshot

-- | Strictly validate a 'CircuitSnapshot' and hot-restore it into a compiled
-- 'NamedSnapPSM'.
restoreNamedSnapshot :: CircuitSnapshot -> NamedSnapPSM m a b -> Either String (NamedSnapPSM m a b)
restoreNamedSnapshot snap (NamedSnapPSM hash keys enc dec psm) = do
  entries <- validateSnapshot hash keys snap
  s'      <- dec entries
  Right (NamedSnapPSM hash keys enc dec (setState s' psm))

-- | Decode JSON bytes and strictly restore them into a compiled 'NamedSnapPSM'.
restoreNamedJSON :: BL.ByteString -> NamedSnapPSM m a b -> Either String (NamedSnapPSM m a b)
restoreNamedJSON bs machine =
  Aeson.eitherDecode bs >>= (`restoreNamedSnapshot` machine)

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
