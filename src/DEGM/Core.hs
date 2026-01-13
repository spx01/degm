{-# LANGUAGE StrictData #-}
{-# LANGUAGE FunctionalDependencies #-}

module DEGM.Core (
  Port, Node(..), Handler(..), Handler', HandlerU(..), (-:), NP(..), Sealed(..),
  EmitM, BuildM, RunM, I(..), Handler'W(..),
  shared, settle, enqueueSend, emit, seal, router, withSealed, routerP, addH,
  stateless, addN, send, fromHandler, singleStep, routerPFor, addStateless,
  addShared, mkH, broadcast, broadcastP, placeholder, magnifyH, magnifyH',
  barrier, barrier', fromNP
) where

import qualified Data.List.Singletons as SI
import qualified Data.Function.Singletons as SI
import qualified Data.Sequence as S
import qualified GHC.Generics as GHC
import qualified Generics.SOP as SOP
import Data.Sequence (Seq(..))
import Control.Monad.Writer.Strict
import Control.Monad.State.Strict
import Data.Map.Strict (Map)
import Optics
import Optics.State.Operators
import Unsafe.Coerce (unsafeCoerce)
import Generics.SOP
import Data.Functor.Contravariant
import Data.Kind
import Data.Tuple.Singletons (Fst, Snd)
import Control.Monad
import Data.Foldable
import Data.Coerce
import Data.Maybe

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

newtype HandlerU s m (p :: (Type, Type)) =
  HandlerU (Handler s m (Fst p) (Snd p))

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

runHandler' :: (Coercible h (Handler s m st a)) => h -> Handler' s m st a
runHandler' = runHandler . coerce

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

addShared :: (Monad m, SListI xs)
  => st
  -> NP (Handler'W s m st) xs
  -> BuildM s m (NP (Port s) xs)
addShared st0 hs = shared st0 hs >>= htraverse' addH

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

splitSum :: forall s m xs. (SListI xs, Monad m)
  => Port s (NS I xs)
  -> NP (Handler s m ()) xs
splitSum outPort = hmap (mkForwarder outPort) injections
  where
    mkForwarder :: Port s (NS I xs) -> Injection I xs a -> Handler s m () a
    mkForwarder iPort (Fn inj) =
      stateless (\a -> send (unK (inj (I a))) iPort)

shared :: forall m s st xs. (Monad m, SListI xs)
  => st
  -> NP (Handler'W s m st) xs
  -> BuildM s m (NP (Handler s m ()) xs)
shared st0 hs = do
  internalPort <- addH . mkH st0 . runHandlerW $ apHandlers hs
  pure (splitSum internalPort)

apHandlers :: forall m xs s st. (SListI xs)
  => NP (Handler'W s m st) xs
  -> Handler'W s m st (NS I xs)
apHandlers hs = Handler'W (aux hs)
  where
    aux :: forall xs. (SListI xs)
      => NP (Handler'W s m st) xs
      -> Handler' s m st (NS I xs)
    aux (Handler'W h :* _) (Z (I a)) st = h a st
    aux (_ :* hs)        (S ns)    st = aux hs ns st
    aux Nil              ns        _  = case ns of

seal :: (forall s. BuildM s m (a s)) -> Sealed m a
seal build = Sealed m a
  where
    (a, b) = build `runState` Build 0 mempty
    m      = Machine (bNodes b) mempty

emit :: (Monad m) => a -> Port s a -> RunM s m ()
emit a port = enqueueSend a port >> settle

withSealed :: (Monad m) => Sealed m a -> (forall s. a s -> RunM s m r) -> m r
withSealed (Sealed machine actions) f = evalStateT (f actions) machine

class (Fst a ~ b) => IsFstOf a b
instance (Fst a ~ b) => IsFstOf a b

class (Snd a ~ b) => IsSndOf a b
instance (Snd a ~ b) => IsSndOf a b

extractStates :: (AllZip IsFstOf ps sts) => NP (HandlerU s m) ps -> NP I sts
extractStates = htrans (Proxy @IsFstOf) $ I . (\(HandlerU h) -> hInitState h)

router :: forall xs sts as s m.
  (Functor m, AllZip IsFstOf xs sts, AllZip IsSndOf xs as)
  => NP (HandlerU s m) xs
  -> Handler s m (NP I sts) (NS I as)
router handlers = Handler (go handlers) (extractStates handlers)
  where
    go :: forall xs' sts' as'.
      (AllZip IsFstOf xs' sts', AllZip IsSndOf xs' as')
      => NP (HandlerU s m) xs'
      -> Handler' s m (NP I sts') (NS I as')
    go (hu :* _)  (Z (I a)) (I st :* sts) =
      (\st' -> I st' :* sts) <$> runHandler' hu a st
    go (_ :* hus) (S ns)    (I st :* sts) =
      (I st :*) <$> go hus ns sts
    go Nil        ns        _             =
      case ns of

routerP :: forall s m xs. (Monad m)
  => NP (Port s) xs
  -> Handler s m () (NS I xs)
routerP ports = stateless (go ports)
  where
    go :: forall xs. NP (Port s) xs -> NS I xs -> EmitM s m ()
    go (p :* _)  (Z (I a)) = send a p
    go (_ :* ps) (S as)    = go ps as
    go Nil       as        = case as of

type MapSingleton (xs :: [k]) = SI.Map (SI.FlipSym2 (SI.:@#@$) ('[] :: [k])) xs

class FlattenSOP (xs :: [Type]) where
  flattenNS :: NS (NP I) (MapSingleton xs) -> NS I xs

instance FlattenSOP '[] where
  flattenNS ns = case ns of

instance (FlattenSOP xs) => FlattenSOP (x ': xs) where
  flattenNS (Z (I a :* Nil)) = Z (I a)
  flattenNS (S rest)         = S (flattenNS rest)

type SimpleSum a xs = (Generic a, Code a ~ MapSingleton xs, FlattenSOP xs)

sumToNS :: (SimpleSum a xs) => a -> NS I xs
sumToNS = flattenNS . unSOP . from

routerPFor :: forall a s m xs. (SimpleSum a xs, Monad m)
  => NP (Port s) xs
  -> Handler s m () a
routerPFor = forSum . routerP

forSum :: forall a xs f.
  (Contravariant f, SimpleSum a xs)
  => f (NS I xs)
  -> f a
forSum = contramap sumToNS

class Wrappable source wrapper idx | source -> wrapper idx where
  wrap :: source -> wrapper idx

infixr 5 -:
(-:) :: (Wrappable source wrapper idx)
  => source
  -> NP wrapper xs
  -> NP wrapper (idx ': xs)
x -: xs = wrap x :* xs

instance Wrappable (Handler s m st a) (HandlerU s m) '(st, a) where
  wrap = HandlerU

instance Wrappable (Handler' s m st a) (Handler'W s m st) a where
  wrap = Handler'W

broadcastP :: (Monad m) => [Port s a] -> Handler s m () a
broadcastP ports = stateless $ \a -> traverse_ (send a) ports

class (Snd p ~ a) => SndIs a (p :: (Type, Type))
instance (Snd p ~ a) => SndIs a p

broadcast :: forall xs sts a s m.
  (Monad m, AllZip IsFstOf xs sts, All (SndIs a) xs)
  => NP (HandlerU s m) xs
  -> Handler s m (NP I sts) a
broadcast handlers = Handler (go handlers) (extractStates handlers)
  where
    go :: forall xs' sts'.
      (AllZip IsFstOf xs' sts', All (SndIs a) xs')
      => NP (HandlerU s m) xs'
      -> Handler' s m (NP I sts') a
    go (HandlerU h :* hs) a (I st :* sts) = do
      st' <- runHandler h a st
      (I st' :*) <$> go hs a sts
    go Nil _ Nil = pure Nil

    extractStates :: forall xs' sts'.
      AllZip IsFstOf xs' sts'
      => NP (HandlerU s m) xs'
      -> NP I sts'
    extractStates (HandlerU h :* hs) = I (hInitState h) :* extractStates hs
    extractStates Nil = Nil

magnifyH' :: (Monad m)
  => Lens' big small -> Handler' s m small a -> Handler' s m big a
magnifyH' l h a big = do
  small <- h a (view l big)
  pure (set l small big)

magnifyH :: (Monad m)
  => Lens' big small -> big -> Handler s m small a -> Handler s m big a
magnifyH l st0 h = Handler (magnifyH' l (runHandler h)) st0

heads :: (SListI xs) => NP [] xs -> Maybe (NP I xs)
heads xs = hsequence (hmap listToMaybe xs)

barrier' :: forall st s m xs. (Applicative m, SListI xs)
  => Handler s m st (NP I xs)
  -> Handler s m (st, NP [] xs) (NS I xs)
barrier' h = mkH (hInitState h, hpure []) run
  where
    run a (st, buf) =  do
      let buf' = put a buf
      case heads buf' of
        Just complete -> (, buf') <$> runHandler h complete st
        Nothing       -> pure (st, buf')
    put :: forall xs'. ()
      => NS I xs'
      -> NP [] xs'
      -> NP [] xs'
    put (Z (I x)) (front :* rest) = (x : front) :* rest
    put (S s)     (front :* rest) = front :* put s rest

barrier :: forall st s m xs. (SListI xs, Monad m)
  => Handler s m st (NP I xs)
  -> BuildM s m (NP (Handler s m ()) xs)
barrier h = do
  internalPort <- addH (barrier' h)
  pure (splitSum internalPort)

fromNP :: (Generic a, Code a ~ '[xs]) => NP I xs -> a
fromNP np = SOP.to (SOP (Z np))
