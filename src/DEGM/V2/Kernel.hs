{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralisedNewtypeDeriving #-}

-- | DEGM v2 kernel: schematic = node table + edge table.
--
-- Emission is decoupled from addressing: nodes emit only on their own out-pins
-- and never know who listens.  Wiring is a separate build-phase act stored in
-- an explicit edge table.  Topology is data, fixed at seal; behavior is
-- dynamic forever (Mealy-with-become).
--
-- Determinism is the keystone invariant: same injections, same order ⇒ same
-- settle, same trace, same probe state.  Scheduling is FIFO, fully specified:
--
--   1. Dispatches are processed in queue order.
--   2. A dispatch's emissions enqueue in emission order.
--   3. Fan-out of one emission enqueues one dispatch per edge, in connect order.
--   4. Injections enqueue at tick start in arrival order (recorded, for replay).
--
-- SOP machinery is banned from this surface; the only exotic thing a user ever
-- sees is the rank-2 @s@ (the vault key, inherited from v1 with the same
-- 'unsafeCoerce' proof: pins of type @p s a@ can only be minted by the build
-- that owns @s@, so the erased value stored behind a pin id is always the type
-- the pin says it is).
module DEGM.V2.Kernel (
  -- * Building
  BuildM,
  NodeM,
  node,
  inPin,
  outPin,
  begin,
  input,
  probe,
  connect,
  connectLatched,
  connectCutoff,
  connectOpaque,
  seal,
  Sealed,
  topology,

  -- * Pins
  InPin,
  OutPin,
  Probe,
  Injector,

  -- * Behaviors
  Behave,
  behave,
  labeled,
  fixed,
  stateless,
  EmitM,
  emit,

  -- * Running
  RunM,
  withMachine,
  tick,
  tickWith,
  defaultBudget,
  TickIn (..),
  readProbe,
  reset,
  injectionLog,
  replay,
) where

import Control.Monad (when)
import Control.Monad.State.Strict
import Control.Monad.Writer.Strict
import Data.Kind (Type)
import Data.Foldable (toList, traverse_)
import Data.List (sortOn)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe)
import Data.Ord (Down (..))
import Data.Sequence (Seq (..))
import qualified Data.Sequence as Sq
import Data.Set (Set)
import qualified Data.Set as St
import GHC.Exts (Any)
import Unsafe.Coerce (unsafeCoerce)

import DEGM.V2.Trace

--------------------------------------------------------------------------------
-- Pins and behaviors
--------------------------------------------------------------------------------

-- | An output pin: a capability to emit, owned by exactly one node.  Handing
-- it to 'connect' does not confer the right to emit on it — the kernel checks
-- ownership at dispatch time.
data OutPin s (a :: Type) = OutPin !PinId !NodeId

opId :: OutPin s a -> PinId
opId (OutPin pid _) = pid

-- | An input pin: an injection into its node's input sum.  A node with
-- several in-pins is the v2 rendering of multi-input shared state.
data InPin s (a :: Type) = InPin
  { ipId :: !PinId
  , ipNode :: !NodeId
  , ipXform :: Any -> Any -- a -> i, erased; vault-key proof
  }

newtype Probe s (a :: Type) = Probe PinId

-- | A handle for injecting boundary events into the tick-start mailbox.
data Injector s (a :: Type) = Injector !PinId String (a -> String)

-- | One boundary injection: @injector :=> value@.
data TickIn s where
  (:=>) :: Injector s a -> a -> TickIn s

infix 1 :=>

-- | A behavior: what a node does with one delivered value, returning its
-- continuation ("become").  The optional label makes behavior swaps — the
-- app's most interesting state transitions — appear in the trace.
data Behave s m i = Behave
  { bLabel :: Maybe String
  , bRun :: i -> EmitM s m (Behave s m i)
  }

data SomeBehave s m where
  SomeBehave :: Behave s m i -> SomeBehave s m

-- | The monad a behavior runs in: emissions (in order) over the app monad @m@.
type EmitM s m = WriterT [Emission] m

data Emission = Emission !PinId Any

-- | Emit a value on one of your own out-pins.
emit :: (Monad m) => OutPin s a -> a -> EmitM s m ()
emit p a = tell [Emission (opId p) (unsafeCoerce a)]

-- | An unlabeled behavior.
behave :: (i -> EmitM s m (Behave s m i)) -> Behave s m i
behave = Behave Nothing

-- | Label a behavior as a phase; installing it (via 'begin' or become) with a
-- label different from the node's current one produces a trace event.
labeled :: String -> Behave s m i -> Behave s m i
labeled l b = b {bLabel = Just l}

-- | Fixed-state handler as sugar over become.
fixed :: (Monad m) => st -> (i -> st -> EmitM s m st) -> Behave s m i
fixed st0 f = go st0
  where
    go st = behave $ \i -> go <$> f i st

-- | A behavior with no state at all.
stateless :: (Monad m) => (i -> EmitM s m ()) -> Behave s m i
stateless f = go
  where
    go = behave $ \i -> go <$ f i

--------------------------------------------------------------------------------
-- Edges
--------------------------------------------------------------------------------

data Edge = Edge
  { edInfo :: EdgeInfo
  , edTarget :: !NodeId
  , edXform :: Any -> Any -- a -> i of the target node
  , edShow :: Any -> String
  , edEq :: Maybe (Any -> Any -> Bool)
  }

--------------------------------------------------------------------------------
-- Build phase
--------------------------------------------------------------------------------

data Build s m = Build
  { bNextNode :: !Int
  , bNextPin :: !Int
  , bNextEdge :: !Int
  , bBehaviors :: Map NodeId (SomeBehave s m)
  , bNodeLabels :: Map NodeId String
  , bPinLabels :: Map PinId String -- qualified "node.pin"
  , bPinOwners :: Map PinId NodeId
  , bEdges :: Map EdgeId Edge
  , bEdgesFrom :: Map PinId (Seq EdgeId) -- connect order = fan-out order
  , bEdgeOrder :: Seq EdgeId -- global connect order, for topology
  , bProbed :: Set PinId
  }

emptyBuild :: Build s m
emptyBuild = Build 0 0 0 M.empty M.empty M.empty M.empty M.empty M.empty Sq.empty St.empty

newtype BuildM s m a = BuildM (State (Build s m) a)
  deriving newtype (Functor, Applicative, Monad)

freshNode :: String -> BuildM s m NodeId
freshNode lbl = BuildM $ do
  b <- get
  let nid = NodeId (bNextNode b)
  put b {bNextNode = bNextNode b + 1, bNodeLabels = M.insert nid lbl (bNodeLabels b)}
  pure nid

freshPin :: NodeId -> String -> BuildM s m PinId
freshPin nid lbl = BuildM $ do
  b <- get
  let pid = PinId (bNextPin b)
      q = fromMaybe "?" (M.lookup nid (bNodeLabels b)) <> "." <> lbl
  put
    b
      { bNextPin = bNextPin b + 1
      , bPinLabels = M.insert pid q (bPinLabels b)
      , bPinOwners = M.insert pid nid (bPinOwners b)
      }
  pure pid

-- | The sub-builder for one node: allocate its pins, then 'begin' its initial
-- behavior.  Whatever it returns is what 'node' returns — typically the pins
-- the component wants to expose.
newtype NodeM s m i a = NodeM (StateT (Maybe (Behave s m i)) (StateT NodeId (State (Build s m))) a)
  deriving newtype (Functor, Applicative, Monad)

-- | Add a node: label, pins, initial behavior.
node :: String -> NodeM s m i r -> BuildM s m r
node lbl (NodeM act) = do
  nid <- freshNode lbl
  BuildM $ do
    (r, mb) <- evalStateT (runStateT act Nothing) nid
    case mb of
      Nothing -> error ("node \"" <> lbl <> "\": missing begin (no initial behavior)")
      Just b -> do
        modify' $ \bu -> bu {bBehaviors = M.insert nid (SomeBehave b) (bBehaviors bu)}
        pure r

liftBuild :: BuildM s m a -> NodeM s m i a
liftBuild (BuildM a) = NodeM (lift (lift a))

currentNode :: NodeM s m i NodeId
currentNode = NodeM (lift get)

-- | Declare an in-pin: a labeled injection into this node's input sum.
-- The primary pin of a single-input node is @inPin "in" id@.
inPin :: String -> (a -> i) -> NodeM s m i (InPin s a)
inPin lbl f = do
  nid <- currentNode
  pid <- liftBuild (freshPin nid lbl)
  pure (InPin pid nid (unsafeCoerce f))

-- | Declare an out-pin owned by this node.
outPin :: String -> NodeM s m i (OutPin s a)
outPin lbl = do
  nid <- currentNode
  pid <- liftBuild (freshPin nid lbl)
  pure (OutPin pid nid)

-- | Set the node's initial behavior.  Exactly one 'begin' per node.
begin :: Behave s m i -> NodeM s m i ()
begin b = NodeM $ get >>= \case
  Just _ -> do
    nid <- lift get
    lbl <- lift . lift $ gets (fromMaybe "?" . M.lookup nid . bNodeLabels)
    error ("node \"" <> lbl <> "\": begin called twice")
  Nothing -> put (Just b)

-- | A boundary input: external events land here via the tick-start mailbox
-- and fan out over ordinary wires.  Time enters as data through one of these.
input :: (Show a) => String -> BuildM s m (Injector s a, OutPin s a)
input lbl = do
  nid <- freshNode lbl
  pid <- freshPin nid "in"
  qlbl <- BuildM $ gets (fromMaybe "?" . M.lookup pid . bPinLabels)
  pure (Injector pid qlbl show, OutPin pid nid)

-- | Mark an out-pin for probing.  Rendering is a pure function of quiescent
-- probe state, read after settle.
probe :: OutPin s a -> BuildM s m (Probe s a)
probe p = BuildM $ do
  modify' $ \b -> b {bProbed = St.insert (opId p) (bProbed b)}
  pure (Probe (opId p))

addEdge :: WireKind -> Maybe (a -> a -> Bool) -> (a -> String) -> OutPin s a -> InPin s a -> BuildM s m ()
addEdge kind eqF showF op ip = BuildM $ do
  b <- get
  let eid = EdgeId (bNextEdge b)
      lbl pid = fromMaybe "?" (M.lookup pid (bPinLabels b))
      info = EdgeInfo eid kind (lbl (opId op)) (lbl (ipId ip))
      edge =
        Edge
          { edInfo = info
          , edTarget = ipNode ip
          , edXform = ipXform ip
          , edShow = unsafeCoerce showF
          , edEq = unsafeCoerce eqF
          }
  put
    b
      { bNextEdge = bNextEdge b + 1
      , bEdges = M.insert eid edge (bEdges b)
      , bEdgesFrom = M.insertWith (flip (<>)) (opId op) (Sq.singleton eid) (bEdgesFrom b)
      , bEdgeOrder = bEdgeOrder b :|> eid
      }

-- | An event wire: fire-and-forget, never coalesced.  Dropping events is a
-- bug, not an optimization.
connect :: (Show a) => OutPin s a -> InPin s a -> BuildM s m ()
connect = addEdge Event Nothing show

-- | An event wire for payloads without 'Show'; the trace shows @_@.
connectOpaque :: OutPin s a -> InPin s a -> BuildM s m ()
connectOpaque = addEdge Event Nothing (const "_")

-- | A latched wire: holds one value; a new emission overwrites the pending
-- dispatch in place (keeping its queue position).
connectLatched :: (Show a) => OutPin s a -> InPin s a -> BuildM s m ()
connectLatched = addEdge Latched Nothing show

-- | A latched wire with @Eq@-cutoff: an unchanged value causes no dispatch.
connectCutoff :: (Eq a, Show a) => OutPin s a -> InPin s a -> BuildM s m ()
connectCutoff = addEdge LatchedCutoff (Just (==)) show

--------------------------------------------------------------------------------
-- Sealing
--------------------------------------------------------------------------------

-- | The s-free part of a sealed machine.
data Static = Static
  { sEdges :: Map EdgeId Edge
  , sEdgesFrom :: Map PinId (Seq EdgeId)
  , sPinLabels :: Map PinId String
  , sPinOwners :: Map PinId NodeId
  , sNodeLabels :: Map NodeId String
  , sProbed :: Set PinId
  , sTopology :: Topology
  }

data Machine s m = Machine
  { mStatic :: Static
  , mBehaviors0 :: Map NodeId (SomeBehave s m)
  , mPhases0 :: Map NodeId (Maybe String)
  }

data Sealed m h where
  Sealed :: Machine s m -> h s -> Sealed m h

-- | Seal a build: topology becomes data, fixed forever.
seal :: (forall s. BuildM s m (h s)) -> Sealed m h
seal (BuildM act) = Sealed machine h
  where
    (h, b) = runState act emptyBuild
    machine =
      Machine
        { mStatic =
            Static
              { sEdges = bEdges b
              , sEdgesFrom = bEdgesFrom b
              , sPinLabels = bPinLabels b
              , sPinOwners = bPinOwners b
              , sNodeLabels = bNodeLabels b
              , sProbed = bProbed b
              , sTopology =
                  Topology
                    { tNodes = bNodeLabels b
                    , tPins = bPinLabels b
                    , tEdges = [edInfo (bEdges b M.! e) | e <- toList (bEdgeOrder b)]
                    }
              }
        , mBehaviors0 = bBehaviors b
        , mPhases0 = M.map (\(SomeBehave bh) -> bLabel bh) (bBehaviors b)
        }

-- | The machine's shape, renderable (including fan-out order).
topology :: Sealed m h -> Topology
topology (Sealed m _) = sTopology (mStatic m)

--------------------------------------------------------------------------------
-- Run phase
--------------------------------------------------------------------------------

data QEntry
  = QEvent !EdgeId Any
  | QLatched !EdgeId

data Run s m = Run
  { rMachine :: Machine s m -- pristine, for reset/replay
  , rBehaviors :: Map NodeId (SomeBehave s m)
  , rPhases :: Map NodeId (Maybe String)
  , rQueue :: Seq QEntry
  , rLatch :: Map EdgeId Any -- the value a latched wire holds
  , rPending :: Set EdgeId -- latched edges with a queued dispatch
  , rProbes :: Map PinId Any
  , rTraceRev :: [TraceEvent] -- current tick, reversed
  , rLog :: Seq [TickIn s] -- boundary injections, per tick
  }

type RunM s m = StateT (Run s m) m

freshRun :: Machine s m -> Run s m
freshRun m =
  Run
    { rMachine = m
    , rBehaviors = mBehaviors0 m
    , rPhases = mPhases0 m
    , rQueue = Sq.empty
    , rLatch = M.empty
    , rPending = St.empty
    , rProbes = M.empty
    , rTraceRev = []
    , rLog = Sq.empty
    }

-- | Run actions against a sealed machine, starting from its pristine state.
withMachine :: (Monad m) => Sealed m h -> (forall s. h s -> RunM s m r) -> m r
withMachine (Sealed m h) f = evalStateT (f h) (freshRun m)

-- | Restore the pristine machine (behaviors, latches, probes, log).  Together
-- with 'injectionLog' and 'replay', this is the debugger.
reset :: (Monad m) => RunM s m ()
reset = modify' (freshRun . rMachine)

-- | Every boundary injection so far, in tick and arrival order.
injectionLog :: (Monad m) => RunM s m [[TickIn s]]
injectionLog = gets (toList . rLog)

-- | Re-run a recorded injection log.  Total deterministic replay of
-- everything, closures included, without serializing a closure.
replay :: (Monad m) => [[TickIn s]] -> RunM s m [TickResult]
replay = traverse tick

-- | Read a probe after settle.  'Nothing' before the pin's first emission.
readProbe :: (Monad m) => Probe s a -> RunM s m (Maybe a)
readProbe (Probe pid) = gets (fmap unsafeCoerce . M.lookup pid . rProbes)

defaultBudget :: Int
defaultBudget = 10000

-- | One tick: drain the mailbox (injections land at tick start only, never
-- mid-settle), settle to quiescence or budget, return the trace.
tick :: (Monad m) => [TickIn s] -> RunM s m TickResult
tick = tickWith defaultBudget

tickWith :: (Monad m) => Int -> [TickIn s] -> RunM s m TickResult
tickWith budget ins = do
  modify' $ \r -> r {rTraceRev = [], rLog = rLog r :|> ins}
  traverse_ injectOne ins
  _spent <- settle budget 0
  r <- get
  let trace = reverse (rTraceRev r)
      quiescent = Sq.null (rQueue r)
  pure
    TickResult
      { trTrace = trace
      , trQuiescent = quiescent
      , trHot = if quiescent then Nothing else Just (hotReport budget trace)
      }

injectOne :: (Monad m) => TickIn s -> RunM s m ()
injectOne (Injector pid lbl shw :=> a) = do
  traceEv (TInject lbl (shw a))
  let v = unsafeCoerce a :: Any
  updateProbe pid v
  fanOut pid v

traceEv :: (Monad m) => TraceEvent -> RunM s m ()
traceEv e = modify' $ \r -> r {rTraceRev = e : rTraceRev r}

updateProbe :: (Monad m) => PinId -> Any -> RunM s m ()
updateProbe pid v = modify' $ \r ->
  if St.member pid (sProbed (mStatic (rMachine r)))
    then r {rProbes = M.insert pid v (rProbes r)}
    else r

-- | Fan out one emission: one dispatch per edge, in connect order.
-- Coalescing is a property of the latch, applied here.
fanOut :: (Monad m) => PinId -> Any -> RunM s m ()
fanOut pid v = do
  st <- gets (mStatic . rMachine)
  traverse_ (feedEdge v) (fromMaybe Sq.empty (M.lookup pid (sEdgesFrom st)))

feedEdge :: (Monad m) => Any -> EdgeId -> RunM s m ()
feedEdge v eid = do
  r <- get
  let edge = sEdges (mStatic (rMachine r)) M.! eid
  case eiKind (edInfo edge) of
    Event -> put r {rQueue = rQueue r :|> QEvent eid v}
    _latchy ->
      let unchanged = case (edEq edge, M.lookup eid (rLatch r)) of
            (Just eq, Just held) -> eq held v
            _ -> False
       in if unchanged
            then traceEv (TCutoff (edInfo edge) (edShow edge v))
            else do
              put r {rLatch = M.insert eid v (rLatch r)}
              if St.member eid (rPending r)
                then traceEv (TCoalesce (edInfo edge) (edShow edge v))
                else modify' $ \r' ->
                  r'
                    { rPending = St.insert eid (rPending r')
                    , rQueue = rQueue r' :|> QLatched eid
                    }

settle :: (Monad m) => Int -> Int -> RunM s m Int
settle budget spent = do
  q <- gets rQueue
  case q of
    Empty -> pure spent
    _ | spent >= budget -> pure spent
    entry :<| rest -> do
      modify' $ \r -> r {rQueue = rest}
      case entry of
        QEvent eid v -> deliver eid v
        QLatched eid -> do
          r <- get
          put r {rPending = St.delete eid (rPending r)}
          deliver eid (rLatch r M.! eid)
      settle budget (spent + 1)

deliver :: (Monad m) => EdgeId -> Any -> RunM s m ()
deliver eid v = do
  st <- gets (mStatic . rMachine)
  let edge = sEdges st M.! eid
      nid = edTarget edge
  traceEv (TDispatch (edInfo edge) (edShow edge v))
  SomeBehave b <- gets ((M.! nid) . rBehaviors)
  (b', emissions) <- lift (runWriterT (bRun b (unsafeCoerce (edXform edge v))))
  recordBecome nid (bLabel b')
  modify' $ \r -> r {rBehaviors = M.insert nid (SomeBehave b') (rBehaviors r)}
  traverse_ (emitFrom st nid) emissions

recordBecome :: (Monad m) => NodeId -> Maybe String -> RunM s m ()
recordBecome nid newLabel = case newLabel of
  Nothing -> pure () -- unlabeled continuation: same phase
  Just l -> do
    r <- get
    let st = mStatic (rMachine r)
    when (M.findWithDefault Nothing nid (rPhases r) /= Just l) $ do
      traceEv (TBecome (fromMaybe "?" (M.lookup nid (sNodeLabels st))) l)
      modify' $ \r' -> r' {rPhases = M.insert nid (Just l) (rPhases r')}

emitFrom :: (Monad m) => Static -> NodeId -> Emission -> RunM s m ()
emitFrom st nid (Emission pid v)
  | M.lookup pid (sPinOwners st) /= Just nid =
      error $
        "node \""
          <> lbl (sNodeLabels st) nid
          <> "\" emitted on pin \""
          <> fromMaybe "?" (M.lookup pid (sPinLabels st))
          <> "\", which it does not own"
  | otherwise = updateProbe pid v >> fanOut pid v
  where
    lbl m k = fromMaybe "?" (M.lookup k m)

--------------------------------------------------------------------------------
-- Budget diagnosis: the hot subgraph, not a number
--------------------------------------------------------------------------------

hotReport :: Int -> Trace -> HotReport
hotReport budget trace = HotReport budget (length window) hot
  where
    dispatches = [(ei, v) | TDispatch ei v <- trace]
    window = drop (length dispatches - windowSize) dispatches
    windowSize = max 100 (budget `div` 10)
    grouped =
      M.fromListWith
        (\(vs, n) (vs', n') -> (vs <> vs', n + n'))
        [(ei, ([v], 1 :: Int)) | (ei, v) <- reverse window]
    hot =
      [ HotEdge ei n (take 3 vs)
      | (ei, (vs, n)) <- sortOn (Down . snd . snd) (M.toList grouped)
      ]
