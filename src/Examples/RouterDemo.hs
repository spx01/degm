{-# LANGUAGE DeriveGeneric #-}
module Examples.RouterDemo where

import Control.Monad.Writer.Strict
import Data.Functor.Identity
import Generics.SOP
import qualified GHC.Generics as GHC

import DEGM.Core
import DEGM.SOP

-- | Minimal router' example showing Generic sum type support
--
-- router' @Input (boolPort :* intPort :* Nil) creates a Port s Input
-- that dispatches SetToggle to boolPort and AddAmount to intPort.

--------------------------------------------------------------------------------
-- Types
--------------------------------------------------------------------------------

-- | Input sum type - each constructor has exactly one field
data Input
  = SetToggle Bool
  | AddAmount Int
  deriving (Show, GHC.Generic)

instance Generic Input

data Output
  = ToggleChanged Bool
  | CounterChanged Int
  deriving (Show, Eq)

type M = Writer [Output]

--------------------------------------------------------------------------------
-- System
--------------------------------------------------------------------------------

newtype Actions s = Actions { inputPort :: Port s Input }

build :: Sealed M Actions
build = seal $ do
  -- Output port
  out <- addStateless $ \e -> lift (tell [e])

  -- Two independent handler ports
  togglePort <- addStateless $ \b -> send (ToggleChanged b) out
  counterPort <- addStateless $ \n -> send (CounterChanged n) out

  -- router' @Input automatically converts Input -> dispatch to correct port
  inPort <- addH $ routerPFor @Input (togglePort :* counterPort :* Nil)

  pure $ Actions inPort

--------------------------------------------------------------------------------
-- Test
--------------------------------------------------------------------------------

test :: [Output]
test = runIdentity $ execWriterT $
  withSealed build $ \a -> do
    emit (SetToggle True) (inputPort a)
    emit (AddAmount 5) (inputPort a)
    emit (AddAmount 3) (inputPort a)
    emit (SetToggle False) (inputPort a)

{-
>>> test
[ToggleChanged True,CounterChanged 5,CounterChanged 3,ToggleChanged False]
-}
