module Examples.Helpers (fifoBarrier, keepLastBarrier) where

import DEGM.Core
import DEGM.SOP

import qualified Data.Sequence as S
import Generics.SOP

unconsS :: S.Seq a -> Maybe (a, S.Seq a)
unconsS (x S.:<| xs) = Just (x, xs)
unconsS _            = Nothing

fifoBarrier :: forall st s m xs. (SListI xs, Monad m)
  => Handler s m st (NP I xs)
  -> BuildM s m (NP (Handler s m ()) xs)
fifoBarrier h = do
  internalPort <- addH (bufBarrier mempty (flip (S.:|>)) unconsS h)
  pure (splitSum internalPort)

keepLastBarrier :: forall st s m xs. (SListI xs, Monad m)
  => Handler s m st (NP I xs)
  -> BuildM s m (NP (Handler s m ()) xs)
keepLastBarrier h = do
  internalPort <- addH (bufBarrier Nothing (const . Just) (const Nothing) h)
  pure (splitSum internalPort)
