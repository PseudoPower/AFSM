{-# LANGUAGE BangPatterns #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  AFSM.Trace
-- Copyright   :  (c) Hanzhong Xu, Meng Meng 2016-2026
-- License     :  MIT License
--
-- Maintainer  :  hanzh.xu@gmail.com
-- Stability   :  experimental
-- Portability :  portable
--
-- Delta-compressed execution recording and branching counterfactual timelines
-- for 'NamedSnapPSM' circuits.
--
-- Unlike 'AFSM.Snapshot.TimeTravel' (which retains full Haskell state @s@
-- copies per step), 'CircuitRecorder' stores a base 'CircuitSnapshot' plus
-- minimal component-keyed 'SnapshotDiff' frames ('TraceFrame') and supports
-- named counterfactual forks ('forkRecorderBranch') that export cleanly to
-- JSON and to the offline interactive debugger in "AFSM.Debug.HTML".
-----------------------------------------------------------------------------

module AFSM.Trace
  ( -- * Branching Trace Data Model
    TraceFrame(..)
  , BranchTrace(..)
  , CircuitTrace(..)
  , reconstructSnapshotAt
  , reconstructAllSnapshots

    -- * Delta-Compressed Circuit Recorder
  , CircuitRecorder
  , mkCircuitRecorder
  , currentRecorderStep
  , currentRecorderSnapshot
  , activeBranchName
  , listRecorderBranches
  , stepRecorder
  , execRecorder
  , stepPureRecorder
  , execPureRecorder
  , rewindRecorderTo
  , forkRecorderBranch
  , forkPureRecorderBranch
  , exportCircuitTrace
  , exportCircuitTraceJSON
  ) where

import Control.Monad (foldM)
import Data.Aeson (FromJSON(..), ToJSON(..), Value, (.:), (.:?), (.=))
import qualified Data.Aeson as Aeson
import qualified Data.Aeson.Key as Key
import qualified Data.ByteString.Lazy as BL
import Data.Functor.Identity (Identity(..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import AFSM.Circuit
import AFSM.Migrate

--------------------------------------------------------------------------------
-- Branching Trace Data Model
--------------------------------------------------------------------------------

-- | One recorded execution tick storing JSON-encoded input/output and the
-- exact component-level 'SnapshotDiff' applied during this tick.
data TraceFrame = TraceFrame
  { tfStep        :: !Int
  , tfInput       :: !Value
  , tfOutput      :: !Value
  , tfDelta       :: !SnapshotDiff
  , tfChangedKeys :: ![String]
  , tfNote        :: !(Maybe String)
  } deriving (Eq, Show)

instance ToJSON TraceFrame where
  toJSON f = Aeson.object
    [ Key.fromString "step"        .= tfStep f
    , Key.fromString "input"       .= tfInput f
    , Key.fromString "output"      .= tfOutput f
    , Key.fromString "delta"       .= tfDelta f
    , Key.fromString "changedKeys" .= tfChangedKeys f
    , Key.fromString "note"        .= tfNote f
    ]

instance FromJSON TraceFrame where
  parseJSON = Aeson.withObject "TraceFrame" $ \obj -> do
    st   <- obj .:  Key.fromString "step"
    inp  <- obj .:  Key.fromString "input"
    out  <- obj .:  Key.fromString "output"
    delt <- obj .:  Key.fromString "delta"
    chgs <- obj .:  Key.fromString "changedKeys"
    note <- obj .:? Key.fromString "note"
    pure TraceFrame
      { tfStep        = st
      , tfInput       = inp
      , tfOutput      = out
      , tfDelta       = delt
      , tfChangedKeys = chgs
      , tfNote        = note
      }

-- | One named timeline branch rooted at 'btBaseStep' with base snapshot
-- 'btBaseSnapshot' followed by incremental 'btFrames'.
data BranchTrace = BranchTrace
  { btName         :: !String
  , btParent       :: !(Maybe (String, Int))
  , btBaseStep     :: !Int
  , btBaseSnapshot :: !CircuitSnapshot
  , btFrames       :: ![TraceFrame]
  , btNote         :: !(Maybe String)
  } deriving (Eq, Show)

instance ToJSON BranchTrace where
  toJSON b = Aeson.object
    [ Key.fromString "name"         .= btName b
    , Key.fromString "parent"       .= fmap (\(p, s) -> Aeson.object
                                        [ Key.fromString "branch" .= p
                                        , Key.fromString "step"   .= s
                                        ]) (btParent b)
    , Key.fromString "baseStep"     .= btBaseStep b
    , Key.fromString "baseSnapshot" .= btBaseSnapshot b
    , Key.fromString "frames"       .= btFrames b
    , Key.fromString "note"         .= btNote b
    ]

instance FromJSON BranchTrace where
  parseJSON = Aeson.withObject "BranchTrace" $ \obj -> do
    nm     <- obj .:  Key.fromString "name"
    mParV  <- obj .:? Key.fromString "parent"
    mPar   <- case mParV of
      Nothing -> pure Nothing
      Just Aeson.Null -> pure Nothing
      Just v -> Aeson.withObject "BranchParent" (\pObj -> do
        pName <- pObj .: Key.fromString "branch"
        pStep <- pObj .: Key.fromString "step"
        pure (Just (pName, pStep))) v
    baseSt <- obj .:  Key.fromString "baseStep"
    baseSn <- obj .:  Key.fromString "baseSnapshot"
    frames <- obj .:  Key.fromString "frames"
    note   <- obj .:? Key.fromString "note"
    pure BranchTrace
      { btName         = nm
      , btParent       = mPar
      , btBaseStep     = baseSt
      , btBaseSnapshot = baseSn
      , btFrames       = frames
      , btNote         = note
      }

-- | Complete multi-branch execution trace for a named circuit.
data CircuitTrace = CircuitTrace
  { ctTitle         :: !String
  , ctSchemaHash    :: !String
  , ctComponentKeys :: ![String]
  , ctBranches      :: ![BranchTrace]
  } deriving (Eq, Show)

instance ToJSON CircuitTrace where
  toJSON t = Aeson.object
    [ Key.fromString "title"         .= ctTitle t
    , Key.fromString "schemaHash"    .= ctSchemaHash t
    , Key.fromString "componentKeys" .= ctComponentKeys t
    , Key.fromString "branches"      .= ctBranches t
    ]

instance FromJSON CircuitTrace where
  parseJSON = Aeson.withObject "CircuitTrace" $ \obj -> do
    title <- obj .: Key.fromString "title"
    hash  <- obj .: Key.fromString "schemaHash"
    keys  <- obj .: Key.fromString "componentKeys"
    brs   <- obj .: Key.fromString "branches"
    pure CircuitTrace
      { ctTitle         = title
      , ctSchemaHash    = hash
      , ctComponentKeys = keys
      , ctBranches      = brs
      }

-- | Reconstruct the full 'CircuitSnapshot' at @targetStep@ along a
-- 'BranchTrace' by replaying its incremental 'SnapshotDiff's from
-- 'btBaseSnapshot'.
reconstructSnapshotAt :: BranchTrace -> Int -> Either String CircuitSnapshot
reconstructSnapshotAt br targetStep
  | targetStep < btBaseStep br =
      Left $ "reconstructSnapshotAt: step " ++ show targetStep
        ++ " precedes branch '" ++ btName br ++ "' base step " ++ show (btBaseStep br)
  | targetStep > maxStep =
      Left $ "reconstructSnapshotAt: step " ++ show targetStep
        ++ " exceeds branch '" ++ btName br ++ "' last step " ++ show maxStep
  | otherwise =
      foldM stepApply (btBaseSnapshot br) neededFrames
  where
    maxStep      = btBaseStep br + length (btFrames br)
    neededFrames = take (targetStep - btBaseStep br) (btFrames br)
    stepApply snap frame = applySnapshotDiff (tfDelta frame) snap

-- | Reconstruct every @(stepIndex, CircuitSnapshot)@ pair along a 'BranchTrace'
-- in ascending step order.
reconstructAllSnapshots :: BranchTrace -> Either String [(Int, CircuitSnapshot)]
reconstructAllSnapshots br = go (btBaseStep br) (btBaseSnapshot br) (btFrames br) []
  where
    go !st !snap [] acc = Right (reverse ((st, snap) : acc))
    go !st !snap (f : fs) acc = do
      snap' <- applySnapshotDiff (tfDelta f) snap
      go (tfStep f) snap' fs ((st, snap) : acc)

--------------------------------------------------------------------------------
-- Delta-Compressed Circuit Recorder
--------------------------------------------------------------------------------

-- | Stateful recorder wrapping a compiled 'NamedSnapPSM', tracking a primary
-- @"main"@ timeline plus any number of named counterfactual branches.
data CircuitRecorder m a b = CircuitRecorder
  { crTitle         :: !String
  , crTemplate      :: !(NamedSnapPSM m a b)
  , crActiveMachine :: !(NamedSnapPSM m a b)
  , crActiveBranch  :: !String
  , crCurrentStep   :: !Int
  , crCurrentSnap   :: !CircuitSnapshot
  , crBranches      :: !(Map String BranchTrace)
  , crBranchOrder   :: ![String]
  }

-- | Initialize a 'CircuitRecorder' at step @0@ on branch @"main"@.
mkCircuitRecorder :: String -> NamedSnapPSM m a b -> CircuitRecorder m a b
mkCircuitRecorder title machine =
  let snap0  = checkpointNamedSnapshot machine
      mainBr = BranchTrace
        { btName         = "main"
        , btParent       = Nothing
        , btBaseStep     = 0
        , btBaseSnapshot = snap0
        , btFrames       = []
        , btNote         = Nothing
        }
  in CircuitRecorder
       { crTitle         = title
       , crTemplate      = machine
       , crActiveMachine = machine
       , crActiveBranch  = "main"
       , crCurrentStep   = 0
       , crCurrentSnap   = snap0
       , crBranches      = Map.singleton "main" mainBr
       , crBranchOrder   = ["main"]
       }

-- | Current step index of the active branch.
currentRecorderStep :: CircuitRecorder m a b -> Int
currentRecorderStep = crCurrentStep

-- | Current 'CircuitSnapshot' of the active branch.
currentRecorderSnapshot :: CircuitRecorder m a b -> CircuitSnapshot
currentRecorderSnapshot = crCurrentSnap

-- | Name of the active branch (initially @"main"@).
activeBranchName :: CircuitRecorder m a b -> String
activeBranchName = crActiveBranch

-- | All recorded branch names in creation order.
listRecorderBranches :: CircuitRecorder m a b -> [String]
listRecorderBranches = crBranchOrder

-- | Step the active branch on one input and record its incremental 'TraceFrame'.
stepRecorder
  :: (Monad m, ToJSON a, ToJSON b)
  => CircuitRecorder m a b
  -> a
  -> m (CircuitRecorder m a b, b)
stepRecorder rec inp = do
  (m', out) <- stepNamedSnapPSM (crActiveMachine rec) inp
  let !nextStep = crCurrentStep rec + 1
      !prevSnap = crCurrentSnap rec
      !nextSnap = checkpointNamedSnapshot m'
      !delta    = diffSnapshots prevSnap nextSnap
      !frame    = TraceFrame
        { tfStep        = nextStep
        , tfInput       = Aeson.toJSON inp
        , tfOutput      = Aeson.toJSON out
        , tfDelta       = delta
        , tfChangedKeys = changedKeys delta
        , tfNote        = Nothing
        }
      !brName   = crActiveBranch rec
      !brs'     = Map.adjust (\b -> b { btFrames = btFrames b ++ [frame] }) brName (crBranches rec)
      !rec'     = rec
        { crActiveMachine = m'
        , crCurrentStep   = nextStep
        , crCurrentSnap   = nextSnap
        , crBranches      = brs'
        }
  pure (rec', out)

-- | Execute a sequence of inputs on the active branch.
execRecorder
  :: (Monad m, ToJSON a, ToJSON b)
  => CircuitRecorder m a b
  -> [a]
  -> m (CircuitRecorder m a b, [b])
execRecorder rec0 = go rec0 []
  where
    go !r acc []       = pure (r, reverse acc)
    go !r acc (x : xs) = do
      (r', y) <- stepRecorder r x
      go r' (y : acc) xs

-- | Pure specialization of 'stepRecorder' for 'Identity'.
stepPureRecorder
  :: (ToJSON a, ToJSON b)
  => CircuitRecorder Identity a b
  -> a
  -> (CircuitRecorder Identity a b, b)
stepPureRecorder r a = runIdentity (stepRecorder r a)

-- | Pure specialization of 'execRecorder' for 'Identity'.
execPureRecorder
  :: (ToJSON a, ToJSON b)
  => CircuitRecorder Identity a b
  -> [a]
  -> (CircuitRecorder Identity a b, [b])
execPureRecorder r xs = runIdentity (execRecorder r xs)

-- | Rewind the active branch to @targetStep@, restoring the active machine
-- snapshot and pruning frames strictly after @targetStep@.
rewindRecorderTo :: Int -> CircuitRecorder m a b -> Either String (CircuitRecorder m a b)
rewindRecorderTo targetStep rec = do
  let brName = crActiveBranch rec
  br <- case Map.lookup brName (crBranches rec) of
    Nothing -> Left ("rewindRecorderTo: unknown active branch '" ++ brName ++ "'")
    Just b  -> Right b
  snap <- reconstructSnapshotAt br targetStep
  m'   <- restoreNamedSnapshot snap (crTemplate rec)
  let keepCount = targetStep - btBaseStep br
      br'       = br { btFrames = take keepCount (btFrames br) }
  Right rec
    { crActiveMachine = m'
    , crCurrentStep   = targetStep
    , crCurrentSnap   = snap
    , crBranches      = Map.insert brName br' (crBranches rec)
    }

-- | Fork a new counterfactual branch named @newBranch@ from @sourceBranch@ at
-- @forkStep@, replay @altInputs@, and attach the resulting 'BranchTrace' to the
-- recorder without modifying @sourceBranch@ or the active branch.
forkRecorderBranch
  :: (Monad m, ToJSON a, ToJSON b)
  => String -- ^ Name of the new counterfactual branch (must be unique)
  -> String -- ^ Source branch name (e.g. @"main"@)
  -> Int    -- ^ Step index on @sourceBranch@ to fork from
  -> [a]    -- ^ Counterfactual inputs to replay from @forkStep@
  -> CircuitRecorder m a b
  -> m (Either String (CircuitRecorder m a b, [b]))
forkRecorderBranch newName srcName forkStep altInputs rec
  | Map.member newName (crBranches rec) =
      pure (Left ("forkRecorderBranch: branch '" ++ newName ++ "' already exists"))
  | otherwise =
      case Map.lookup srcName (crBranches rec) of
        Nothing ->
          pure (Left ("forkRecorderBranch: unknown source branch '" ++ srcName ++ "'"))
        Just srcBr ->
          case reconstructSnapshotAt srcBr forkStep >>= (`restoreNamedSnapshot` crTemplate rec) of
            Left err -> pure (Left err)
            Right baseMachine -> do
              let baseSnap = checkpointNamedSnapshot baseMachine
              (frames, outputs) <- runFork forkStep baseMachine baseSnap altInputs [] []
              let newBr = BranchTrace
                    { btName         = newName
                    , btParent       = Just (srcName, forkStep)
                    , btBaseStep     = forkStep
                    , btBaseSnapshot = baseSnap
                    , btFrames       = frames
                    , btNote         = Nothing
                    }
                  rec' = rec
                    { crBranches    = Map.insert newName newBr (crBranches rec)
                    , crBranchOrder = crBranchOrder rec ++ [newName]
                    }
              pure (Right (rec', outputs))
  where
    runFork !_ !_ !_ [] fAcc oAcc = pure (reverse fAcc, reverse oAcc)
    runFork !st !m !prevSnap (x : xs) fAcc oAcc = do
      (m', y) <- stepNamedSnapPSM m x
      let !st'      = st + 1
          !nextSnap = checkpointNamedSnapshot m'
          !delta    = diffSnapshots prevSnap nextSnap
          !frame    = TraceFrame
            { tfStep        = st'
            , tfInput       = Aeson.toJSON x
            , tfOutput      = Aeson.toJSON y
            , tfDelta       = delta
            , tfChangedKeys = changedKeys delta
            , tfNote        = Nothing
            }
      runFork st' m' nextSnap xs (frame : fAcc) (y : oAcc)

-- | Pure specialization of 'forkRecorderBranch' for 'Identity'.
forkPureRecorderBranch
  :: (ToJSON a, ToJSON b)
  => String
  -> String
  -> Int
  -> [a]
  -> CircuitRecorder Identity a b
  -> Either String (CircuitRecorder Identity a b, [b])
forkPureRecorderBranch newName srcName forkStep altInputs rec =
  runIdentity (forkRecorderBranch newName srcName forkStep altInputs rec)

-- | Export the complete multi-branch 'CircuitTrace' from a 'CircuitRecorder'.
exportCircuitTrace :: CircuitRecorder m a b -> CircuitTrace
exportCircuitTrace rec = CircuitTrace
  { ctTitle         = crTitle rec
  , ctSchemaHash    = namedSchemaHash (crTemplate rec)
  , ctComponentKeys = namedComponentKeys (crTemplate rec)
  , ctBranches      = [ b | nm <- crBranchOrder rec, Just b <- [Map.lookup nm (crBranches rec)] ]
  }

-- | Encode a 'CircuitRecorder''s complete trace as lazy JSON bytes.
exportCircuitTraceJSON :: CircuitRecorder m a b -> BL.ByteString
exportCircuitTraceJSON = Aeson.encode . exportCircuitTrace
