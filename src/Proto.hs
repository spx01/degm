{-# LANGUAGE ViewPatterns #-}
module Proto where

import qualified Data.Sequence as S
import qualified Data.Map.Strict as M
import Data.Sequence (Seq(..))
import Control.Monad.State.Strict
import Data.Maybe
import Unsafe.Coerce
import Control.Monad.Writer.Strict
import Data.Functor.Contravariant
import Optics
import GHC.Generics
import Optics.State.Operators

type SendM s = WriterT [Dispatch s]

data Node s m a = Node
  { runNode :: !(a -> SendM s m (Node s m a))
  }

instance (Functor m) => Contravariant (Node s m) where
  contramap f (Node g) = Node (fmap (contramap f) . g . f)

data SomeNode s m where
  SomeNode :: Node s m a -> SomeNode s m

data Dispatch s where
  Send :: a -> Port s a -> Dispatch s

type PortID = Int
data Port s a = Port PortID
type TopoT s m = State (TopoState s m)
type SomeNode' = SomeNode ()
type MachineAct s m = StateT (Machine s m) m

data TopoState s m = TopoState
  { tsNextID :: !PortID
  , tsNodes  :: !(M.Map PortID (SomeNode s m))
  }

data Machine s m = Machine
  { mNodes :: !(M.Map PortID (SomeNode s m))
  , mQueue :: !(Seq (Dispatch s))
  } deriving (Generic)

data Built m a where
  Built :: Machine s m -> a s -> Built m a

getNode :: Port s a -> TopoT s m (Node s m a)
getNode (Port num) = unwrap . M.lookup num <$> gets tsNodes
  where
    unwrap (fromJust -> SomeNode n) = unsafeCoerce n

machGetNode :: Port s a -> Machine s m -> Node s m a
machGetNode (Port num) m = unwrap . M.lookup num . mNodes $ m
  where
    unwrap (fromJust -> SomeNode n) = unsafeCoerce n

machUpdateNode :: (Node s m a -> Node s m a) -> Port s a -> Machine s m -> Machine s m
machUpdateNode f (Port num) m = m & #mNodes % at num %~ transform
  where
    transform (Just (SomeNode n)) = Just (SomeNode (f (unsafeCoerce n)))
    transform Nothing = undefined

incID :: TopoT s m PortID
incID = do
  cur <- gets tsNextID
  modify $ \s -> s{tsNextID = tsNextID s + 1}
  pure cur

addNode :: Node s m a -> TopoT s m (Port s a)
addNode node = do
  num <- incID
  modify $ \s -> s{tsNodes = M.insert num (SomeNode node) (tsNodes s)}
  pure (Port num)

buildMachine :: (forall s. TopoT s m (actions s)) -> Built m actions
buildMachine build = Built machine acts
  where
    (acts, topo) = build `runState` TopoState 0 mempty
    machine   = Machine (tsNodes topo) mempty

send' :: (Monad m) => Dispatch s -> SendM s m ()
send' = tell . (: [])

send :: (Monad m) => a -> Port s a -> SendM s m ()
send msg port = send' (Send msg port)

mkNode :: (Monad m) => (a -> st -> SendM s m st) -> st -> Node s m a
mkNode step st0 = Node $ \a -> do
  st' <- step a st0
  pure (mkNode step st')

pureNode :: (Functor m) => (a -> SendM s m ()) -> Node s m a
pureNode f = Node (fmap (const (pureNode f)) . f)

sumNode :: (Monad m) => Node s m a -> Node s m b -> Node s m (Either a b)
sumNode (Node na) (Node nb) = mkNode f (na, nb)
  where
    f (Left a) st = traverseOf _1 (fmap runNode . ($ a)) st
    f (Right b) st = traverseOf _2 (fmap runNode . ($ b)) st

enqueueSend :: (Monad m) => a -> Port s a -> MachineAct s m ()
enqueueSend a port = #mQueue %= (:|> Send a port)

stepMachine :: forall s m. (Monad m) => MachineAct s m ()
stepMachine = gets mQueue >>= go
  where
    go :: Seq (Dispatch s) -> MachineAct s m ()
    go S.Empty = pure ()
    go (Send a port :<| rest) = do
      Node n <- gets $ machGetNode port
      (node', dispatches) <- lift $ runWriterT (n a)
      #mQueue .= (rest <> S.fromList dispatches)
      modify (machUpdateNode (const node') port)

machSend :: (Monad m) => a -> Port s a -> MachineAct s m ()
machSend a port = enqueueSend a port >> go
  where
    go = gets mQueue >>= \case
      S.Empty -> pure ()
      _ -> stepMachine
