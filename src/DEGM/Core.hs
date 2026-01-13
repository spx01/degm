{-# LANGUAGE StrictData #-}
{-# LANGUAGE FunctionalDependencies #-}

module DEGM.Core (
  Port, Node(..), Handler(..), Handler', Sealed(..),
  EmitM, BuildM, RunM, Handler'W(..),

  settle, enqueueSend, singleStep, emit, seal, withSealed,

  addH, stateless, addN, send, fromHandler, addStateless, mkH, broadcastP,
  placeholder,
) where

import qualified Data.Sequence as S
import qualified GHC.Generics as GHC
import Data.Sequence (Seq(..))
import Control.Monad.Writer.Strict
import Control.Monad.State.Strict
import Data.Map.Strict (Map)
import Optics
import Optics.State.Operators
import Unsafe.Coerce (unsafeCoerce)
import Data.Functor.Contravariant
import Control.Monad
import Data.Foldable

data Dispatch s where
  Send :: a -> Port s a -> Dispatch s

newtype Port s a = Port { portId :: PortId }

newtype Node s m a = Node
  { runNode :: a -> EmitM s m (Node s m a)
  }

instance (Functor m) => Contravariant (Node s m) where
  contramap f (Node g) = Node (fmap (contramap f) . g . f)

data SomeNode s m where
  SomeNode :: Node s m a -> SomeNode s m

data Handler s m st a = Handler
  { runHandler :: Handler' s m st a
  , hInitState :: st
  }

instance Contravariant (Handler s m st) where
  contramap f (Handler h st0) = Handler (h . f) st0

newtype Handler'W s m st a = Handler'W { runHandlerW :: Handler' s m st a }

instance Contravariant (Handler'W s m st) where
  contramap f (Handler'W h) = Handler'W (h . f)

type Handler' s m st a = a -> st -> EmitM s m st

type EmitM s = WriterT [Dispatch s]

type PortId = Int

type BuildM s m = State (Build s m)

type RunM s m = StateT (Machine s m) m

data Build s m = Build
  { bNextId :: PortId
  , bNodes  :: Map PortId (SomeNode s m)
  } deriving (GHC.Generic)

data Machine s m = Machine
  { mNodes :: Map PortId (SomeNode s m)
  , mQueue :: Seq (Dispatch s)
  } deriving (GHC.Generic)

data Sealed m a where
  Sealed :: Machine s m -> a s -> Sealed m a

placeholder :: f s m st a -> BuildM s m ()
placeholder _ = pure ()

mkH :: st -> Handler' s m st a -> Handler s m st a
mkH = flip Handler

addH :: (Functor m) => Handler s m st a -> BuildM s m (Port s a)
addH = addN . fromHandler

addN :: Node s m a -> BuildM s m (Port s a)
addN node = do
  num <- incId
  #bNodes %= set (at num) (Just (SomeNode node))
  pure (Port num)

addStateless :: (Functor m) => (a -> EmitM s m ()) -> BuildM s m (Port s a)
addStateless = addH . stateless

fromHandler :: (Functor m) => Handler s m st a -> Node s m a
fromHandler (Handler h st0) = Node (run st0)
  where
    run st a = fromHandler . Handler h <$> h a st

incId :: BuildM s m PortId
incId = #bNextId <<%= (+ 1)

send :: (Monad m) => a -> Port s a -> EmitM s m ()
send msg port = tell [Send msg port]

stateless :: (Functor m) => (a -> EmitM s m ()) -> Handler s m () a
stateless f = mkH () $ \a _ -> void (f a)

enqueueSend :: (Monad m) => a -> Port s a -> RunM s m ()
enqueueSend a port = #mQueue %= (:|> Send a port)

getNode :: forall s a m. (Monad m) => Port s a -> RunM s m (Node s m a)
getNode port = do
  sn <- use (#mNodes % at (portId port))
  case sn of
    Just (SomeNode n) -> pure (unsafeCoerce n)
    Nothing           -> error "invalid port"

stepNode :: (Monad m) => (Node s m a -> Node s m a) -> Port s a -> RunM s m ()
stepNode f port = #mNodes % at (portId port) %= fmap upd
  where
    upd (SomeNode n) = SomeNode (f (unsafeCoerce n))

singleStep :: (Monad m) => RunM s m ()
singleStep = gets mQueue >>= go
  where
    go S.Empty = pure ()
    go (Send a port :<| rest) = do
      n <- getNode port
      (node', dispatches) <- lift $ runWriterT (runNode n a)
      #mQueue .= (rest <> S.fromList dispatches)
      stepNode (const node') port

settle :: (Monad m) => RunM s m ()
settle = gets mQueue >>= \case
  S.Empty -> pure ()
  _       -> singleStep >> settle

seal :: (forall s. BuildM s m (a s)) -> Sealed m a
seal build = Sealed m a
  where
    (a, b) = build `runState` Build 0 mempty
    m      = Machine (bNodes b) mempty

emit :: (Monad m) => a -> Port s a -> RunM s m ()
emit a port = enqueueSend a port >> settle

withSealed :: (Monad m) => Sealed m a -> (forall s. a s -> RunM s m r) -> m r
withSealed (Sealed machine actions) f = evalStateT (f actions) machine

broadcastP :: (Monad m) => [Port s a] -> Handler s m () a
broadcastP ports = stateless $ \a -> traverse_ (send a) ports
