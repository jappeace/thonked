-- | The debugger side: pauses the debuggee via ghc-debug and takes a
-- photograph of the heap graph reachable from the closure the
-- debuggee registered with @saveClosures@.
module ThunkInspection
  ( PhasePhotograph(..)
  , photographSavedClosure
  , closureTypeCensus
  , isThunkClosureType
  , isFunctionClosureType
  ) where

import Data.IntMap.Strict qualified as IntMap
import Data.Map.Strict qualified as Map
import GHC.Debug.Client
  ( ClosurePtr
  , DebugM
  , Debuggee
  , buildHeapGraph
  , ppHeapGraph
  , precacheBlocks
  , run
  , savedObjects
  , withPause
  )
import GHC.Debug.Types.Closures
  ( ClosureType(..)
  , DebugClosure(..)
  , Size(..)
  , StgInfoTable(..)
  , StgInfoTableWithPtr(..)
  )
import GHC.Debug.Types.Graph
  ( HeapGraph(..)
  , HeapGraphEntry(..)
  , HeapGraphIndex
  , lookupHeapGraph
  )
import PhaseHandshake (ObservationPhase)

-- | One heap photograph of the saved closure at a given phase.
data PhasePhotograph = PhasePhotograph
  { photographPhase :: ObservationPhase
    -- | Closure type of the saved closure itself, with update-frame
    -- indirections followed, so a forced thunk reads as what it was
    -- overwritten with rather than as IND.
  , photographRootType :: ClosureType
    -- | Closure types of everything reachable from the saved closure
    -- within 'photographDepth'.
  , photographReachableTypes :: [ClosureType]
    -- | Human readable rendering of the heap graph, sizes in bytes.
  , photographRendered :: String
  }
  deriving stock (Show)

-- | How deep 'buildHeapGraph' descends from the saved closure. Six
-- levels comfortably covers partial application -> captured thunk ->
-- list generator while keeping the rendering readable.
photographDepth :: Int
photographDepth = 6

photographSavedClosure :: ObservationPhase -> Debuggee -> IO PhasePhotograph
photographSavedClosure phase debuggee =
  withPause debuggee (run debuggee (photographDebugM phase))

photographDebugM :: ObservationPhase -> DebugM PhasePhotograph
photographDebugM phase = do
  _ <- precacheBlocks
  savedPointers <- savedObjects
  rootPointer <- case savedPointers of
    [] -> error "photographDebugM: debuggee registered no saved closures"
    (firstSaved : _) -> pure firstSaved
  heapGraph <- buildHeapGraph (Just photographDepth) rootPointer
  -- The Left cases are invariant violations (corrupt or truncated
  -- graph); crash loudly here at the monadic boundary.
  case renderPhotograph phase rootPointer heapGraph of
    Left failure -> error ("photographDebugM: " <> renderPhotographFailure failure)
    Right photograph -> pure photograph

-- | Everything that can go wrong while resolving the photographed
-- root; all of these are invariant violations of the heap graph.
data PhotographFailure
  = PointerMissingFromGraph HeapGraphIndex
  | IndirectionChainExceedsFuel
  | IndirectionTargetTruncated

renderPhotographFailure :: PhotographFailure -> String
renderPhotographFailure failure = case failure of
  PointerMissingFromGraph pointer ->
    "pointer missing from heap graph: " <> show pointer
  IndirectionChainExceedsFuel ->
    "indirection chain longer than " <> show indirectionFuel
  IndirectionTargetTruncated ->
    "indirection target truncated by photograph depth"

renderPhotograph :: ObservationPhase -> ClosurePtr -> HeapGraph Size -> Either PhotographFailure PhasePhotograph
renderPhotograph phase rootPointer heapGraph = do
  rootEntry <- entryAt heapGraph rootPointer
  resolvedRoot <- entryAfterIndirections heapGraph indirectionFuel rootEntry
  Right PhasePhotograph
    { photographPhase = phase
    , photographRootType = entryClosureType resolvedRoot
    , photographReachableTypes =
        map entryClosureType (IntMap.elems (graph heapGraph))
    , photographRendered = ppHeapGraph renderSizeAnnotation heapGraph
    }

renderSizeAnnotation :: Size -> String
renderSizeAnnotation size = show (getSize size) <> " bytes"

entryClosureType :: HeapGraphEntry Size -> ClosureType
entryClosureType entry = tipe (decodedTable (info (hgeClosure entry)))

entryAt :: HeapGraph Size -> HeapGraphIndex -> Either PhotographFailure (HeapGraphEntry Size)
entryAt heapGraph pointer = case lookupHeapGraph pointer heapGraph of
  Nothing -> Left (PointerMissingFromGraph pointer)
  Just entry -> Right entry

-- | Bounds 'entryAfterIndirections' so a cyclic graph is reported
-- instead of looping forever.
indirectionFuel :: Int
indirectionFuel = 100

-- | Forcing a thunk overwrites it with an indirection to the result;
-- follow those so we report the result's closure type. All closure
-- constructors other than the two indirection forms are returned
-- as-is, hence the one catch-all case.
entryAfterIndirections :: HeapGraph Size -> Int -> HeapGraphEntry Size -> Either PhotographFailure (HeapGraphEntry Size)
entryAfterIndirections heapGraph fuel entry =
  if fuel <= 0
    then Left IndirectionChainExceedsFuel
    else case hgeClosure entry of
      IndClosure {indirectee = nextIndex} -> do
        nextEntry <- indirecteeEntry heapGraph nextIndex
        entryAfterIndirections heapGraph (fuel - 1) nextEntry
      BlackholeClosure {indirectee = nextIndex} -> do
        nextEntry <- indirecteeEntry heapGraph nextIndex
        entryAfterIndirections heapGraph (fuel - 1) nextEntry
      _ -> Right entry

indirecteeEntry :: HeapGraph Size -> Maybe HeapGraphIndex -> Either PhotographFailure (HeapGraphEntry Size)
indirecteeEntry heapGraph maybeIndex = case maybeIndex of
  Nothing -> Left IndirectionTargetTruncated
  Just index -> entryAt heapGraph index

closureTypeCensus :: [ClosureType] -> [(ClosureType, Int)]
closureTypeCensus closureTypes =
  Map.toList (Map.fromListWith (+) (map countOne closureTypes))

countOne :: ClosureType -> (ClosureType, Int)
countOne closureType = (closureType, 1)

thunkClosureTypes :: [ClosureType]
thunkClosureTypes =
  [ THUNK
  , THUNK_1_0
  , THUNK_0_1
  , THUNK_2_0
  , THUNK_1_1
  , THUNK_0_2
  , THUNK_STATIC
  , THUNK_SELECTOR
  , AP
  ]

isThunkClosureType :: ClosureType -> Bool
isThunkClosureType closureType = closureType `elem` thunkClosureTypes

-- | Function values in WHNF: plain functions and partial applications.
functionClosureTypes :: [ClosureType]
functionClosureTypes =
  [ FUN
  , FUN_1_0
  , FUN_0_1
  , FUN_2_0
  , FUN_1_1
  , FUN_0_2
  , FUN_STATIC
  , PAP
  ]

isFunctionClosureType :: ClosureType -> Bool
isFunctionClosureType closureType = closureType `elem` functionClosureTypes
