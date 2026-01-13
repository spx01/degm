{-# LANGUAGE StrictData #-}
{-# LANGUAGE FunctionalDependencies #-}

module DEGM.SOP (
  (-:), broadcast, shared, addShared, router, routerPFor, bufBarrier, fromNP,
  splitSum,
  NP(..), NS(..)
) where

import DEGM.Core

import qualified Data.List.Singletons as SI
import qualified Data.Function.Singletons as SI
import qualified Generics.SOP as SOP
import Generics.SOP
import Data.Functor.Contravariant
import Data.Kind
import Data.Tuple.Singletons (Fst, Snd)
import Data.Coerce
import Data.Maybe

class (Fst a ~ b) => IsFstOf a b
instance (Fst a ~ b) => IsFstOf a b

class (Snd a ~ b) => IsSndOf a b
instance (Snd a ~ b) => IsSndOf a b

class (Snd p ~ a) => SndIs a (p :: (Type, Type))
instance (Snd p ~ a) => SndIs a p

type MapSingleton (xs :: [k]) = SI.Map (SI.FlipSym2 (SI.:@#@$) ('[] :: [k])) xs

class FlattenSOP (xs :: [Type]) where
  flattenNS :: NS (NP I) (MapSingleton xs) -> NS I xs

instance FlattenSOP '[] where
  flattenNS ns = case ns of

instance (FlattenSOP xs) => FlattenSOP (x ': xs) where
  flattenNS (Z (I a :* Nil)) = Z (I a)
  flattenNS (S rest)         = S (flattenNS rest)

instance Wrappable (Handler s m st a) (HandlerU s m) '(st, a) where
  wrap = HandlerU

instance Wrappable (Handler' s m st a) (Handler'W s m st) a where
  wrap = Handler'W

type SimpleSum a xs = (Generic a, Code a ~ MapSingleton xs, FlattenSOP xs)

newtype HandlerU s m (p :: (Type, Type)) =
  HandlerU (Handler s m (Fst p) (Snd p))

runHandler' :: (Coercible h (Handler s m st a)) => h -> Handler' s m st a
runHandler' = runHandler . coerce

addShared :: (Monad m, SListI xs)
  => st
  -> NP (Handler'W s m st) xs
  -> BuildM s m (NP (Port s) xs)
addShared st0 hs = shared st0 hs >>= htraverse' addH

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

heads :: (SListI xs) => (forall a. f a -> Maybe a) -> NP f xs -> Maybe (NP I xs)
heads safeHead xs = hsequence (hmap safeHead xs)

bufBarrier :: forall f st s m xs.
  (Applicative m, SListI xs)
  => (forall a. f a)
  -> (forall a. a -> f a -> f a)
  -> (forall a. f a -> Maybe (a, f a))
  -> Handler s m st (NP I xs)
  -> Handler s m (st, NP f xs) (NS I xs)
bufBarrier empty push pop h = mkH (hInitState h, hpure empty) run
  where
    run a (st, buf) =  do
      let buf' = put a buf
      case heads head' buf' of
        Just complete -> (, hmap pop' buf') <$> runHandler h complete st
        Nothing       -> pure (st, buf')
    put :: forall xs'. ()
      => NS I xs'
      -> NP f xs'
      -> NP f xs'
    put (Z (I x)) (front :* rest) = (push x front) :* rest
    put (S s)     (front :* rest) = front :* put s rest

    pop' :: f a -> f a
    pop' q = fromMaybe q (snd <$> pop q)

    head' :: f a -> Maybe a
    head'  = fmap fst . pop

fromNP :: (Generic a, Code a ~ '[xs]) => NP I xs -> a
fromNP np = SOP.to (SOP (Z np))
