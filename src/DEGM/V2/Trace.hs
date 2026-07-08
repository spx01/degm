-- | Trace and topology types for DEGM v2.
--
-- Everything here is deliberately free of the sealing parameter @s@: traces
-- and topologies must escape the seal so humans (and tests) can look at them.
-- Values are rendered to 'String' at the edge, using the @Show@ dictionary
-- captured when the wire was connected.
module DEGM.V2.Trace (
  NodeId (..), PinId (..), EdgeId (..),
  WireKind (..),
  EdgeInfo (..),
  TraceEvent (..),
  Trace,
  TickResult (..),
  HotReport (..), HotEdge (..),
  Topology (..),
  renderTrace, renderEvent, renderTopology, renderHotReport,
) where

import Data.List (intercalate)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M

newtype NodeId = NodeId Int deriving (Show, Eq, Ord)
newtype PinId = PinId Int deriving (Show, Eq, Ord)
newtype EdgeId = EdgeId Int deriving (Show, Eq, Ord)

-- | The receiver's declared view of an emission (a property of the edge,
-- never of the pin).
data WireKind
  = Event -- ^ fire-and-forget; every emission is its own dispatch, never coalesced
  | Latched -- ^ wire holds one value; at most one pending dispatch, overwritten in place
  | LatchedCutoff -- ^ latched, plus @Eq@-cutoff: unchanged value ⇒ no dispatch at all
  deriving (Show, Eq, Ord)

-- | Rendered identity of an edge: everything a human needs to read a trace.
data EdgeInfo = EdgeInfo
  { eiId :: EdgeId
  , eiKind :: WireKind
  , eiFrom :: String -- ^ @"node.outPin"@
  , eiTo :: String -- ^ @"node.inPin"@
  }
  deriving (Show, Eq, Ord)

data TraceEvent
  = -- | An injection landed at tick start: pin label, rendered value.
    TInject String String
  | -- | A dispatch was delivered over an edge: rendered value.
    TDispatch EdgeInfo String
  | -- | A node swapped behavior to a labeled phase: node label, new phase.
    TBecome String String
  | -- | A latched edge's pending dispatch was overwritten in place.
    TCoalesce EdgeInfo String
  | -- | An @Eq@-cutoff edge suppressed an unchanged value.
    TCutoff EdgeInfo String
  deriving (Show, Eq)

type Trace = [TraceEvent]

-- | Result of one tick: the trace of the settle, and whether it reached
-- quiescence.  When the budget trips instead, the hot subgraph is diagnosed.
data TickResult = TickResult
  { trTrace :: Trace
  , trQuiescent :: Bool
  , trHot :: Maybe HotReport
  }
  deriving (Show, Eq)

-- | \"Report the hot subgraph, not a number\": which edges kept firing over
-- the final waves of a budget-tripped settle.
data HotReport = HotReport
  { hrBudget :: Int
  , hrWindow :: Int -- ^ how many trailing dispatches were analyzed
  , hrEdges :: [HotEdge] -- ^ hottest first
  }
  deriving (Show, Eq)

data HotEdge = HotEdge
  { heEdge :: EdgeInfo
  , heFires :: Int
  , heLastValues :: [String] -- ^ most recent last
  }
  deriving (Show, Eq)

-- | The machine's shape, renderable after sealing.  Fan-out order is shown
-- because it is observable (documented smell beats hidden smell).
data Topology = Topology
  { tNodes :: Map NodeId String
  , tPins :: Map PinId String -- ^ qualified @"node.pin"@
  , tEdges :: [EdgeInfo] -- ^ in connect order, which is fan-out order
  }
  deriving (Show, Eq)

--------------------------------------------------------------------------------
-- Rendering
--------------------------------------------------------------------------------

renderEvent :: TraceEvent -> String
renderEvent = \case
  TInject pin v -> "inject " <> pin <> " <- " <> v
  TDispatch ei v -> eiFrom ei <> " ~> " <> eiTo ei <> " : " <> v <> kindTag ei
  TBecome n l -> n <> " became " <> l
  TCoalesce ei v -> "coalesce " <> eiFrom ei <> " ~> " <> eiTo ei <> " : " <> v
  TCutoff ei v -> "cutoff " <> eiFrom ei <> " ~> " <> eiTo ei <> " : " <> v
  where
    kindTag ei = case eiKind ei of
      Event -> ""
      Latched -> "  [latched]"
      LatchedCutoff -> "  [latched=]"

renderTrace :: Trace -> String
renderTrace = unlines . map renderEvent

renderTopology :: Topology -> String
renderTopology t =
  unlines $
    ("nodes: " <> intercalate ", " (M.elems (tNodes t)))
      : map render1 (zip [0 :: Int ..] (tEdges t))
  where
    render1 (i, ei) =
      "  [" <> show i <> "] " <> eiFrom ei <> " -> " <> eiTo ei <> case eiKind ei of
        Event -> ""
        Latched -> "  (latched)"
        LatchedCutoff -> "  (latched, eq-cutoff)"

renderHotReport :: HotReport -> String
renderHotReport hr =
  unlines $
    ( "settle budget ("
        <> show (hrBudget hr)
        <> " dispatches) tripped; hottest edges over the final "
        <> show (hrWindow hr)
        <> " dispatches:"
    )
      : map render1 (hrEdges hr)
  where
    render1 he =
      "  "
        <> eiFrom (heEdge he)
        <> " -> "
        <> eiTo (heEdge he)
        <> " fired "
        <> show (heFires he)
        <> "x, last values: "
        <> intercalate ", " (heLastValues he)
