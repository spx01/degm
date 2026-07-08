{-# LANGUAGE DeriveGeneric #-}
module Main (main) where

import Test.Hspec
import Control.Monad.Writer.Strict
import Data.Functor.Identity
import Generics.SOP
import qualified GHC.Generics as GHC

import DEGM.Core
import DEGM.SOP
import qualified Examples.CardGame as CG
import qualified Examples.Inventory as Inv
import DragSliceSpec (dragSliceTests)
import V2Spec (v2Tests)

main :: IO ()
main = hspec $ do
  describe "DEGM.V2" $ do
    v2Tests
  describe "DEGM.V2 acceptance slice" $ do
    dragSliceTests
  describe "DEGM.Core" $ do
    coreTests
  describe "Examples.CardGame" $ do
    cardGameTests
  describe "Examples.Inventory" $ do
    inventoryTests
  describe "portRouterFor" $ do
    routerTests

--------------------------------------------------------------------------------
-- Wrapper types for tests (seal requires `forall s. BuildM s m (a s)`)
--------------------------------------------------------------------------------

newtype SinglePort a s = SinglePort { _getPort :: Port s a }

data TwoPorts a b s = TwoPorts (Port s a) (Port s b)

--------------------------------------------------------------------------------
-- Core Tests
--------------------------------------------------------------------------------

coreTests :: Spec
coreTests = do
  it "stateless handler processes messages without state" $ do
    let result = runIdentity $ execWriterT $
          withSealed (seal $ do
            p <- addStateless $ \n -> lift (tell [n :: Int])
            pure $ SinglePort p
          ) $ \(SinglePort p) ->
            emit (42 :: Int) p
    result `shouldBe` [42]

  it "stateful handler maintains state across messages" $ do
    let counter = mkH (0 :: Int) $ \n st -> do
          let st' = st + n
          lift (tell [st'])
          pure st'
        result = runIdentity $ execWriterT $
          withSealed (seal $ do
            p <- addH counter
            pure $ SinglePort p
          ) $ \(SinglePort p) -> do
            emit (1 :: Int) p
            emit 2 p
            emit 3 p
    result `shouldBe` [1, 3, 6]

  it "send dispatches to correct port" $ do
    let result = runIdentity $ execWriterT $
          withSealed (seal $ do
            p1 <- addStateless $ \s -> lift (tell ["p1: " ++ s])
            p2 <- addStateless $ \s -> lift (tell ["p2: " ++ s])
            pure $ TwoPorts p1 p2
          ) $ \(TwoPorts p1 p2) -> do
            emit "hello" p1
            emit "world" p2
    result `shouldBe` ["p1: hello", "p2: world"]

  it "messages are processed in FIFO order" $ do
    let result = runIdentity $ execWriterT $
          withSealed (seal $ do
            out <- addStateless $ \n -> lift (tell [n :: Int])
            mid <- addStateless $ \n -> send (n * 10) out >> send (n * 100) out
            pure $ SinglePort mid
          ) $ \(SinglePort p) -> do
            emit (1 :: Int) p
            emit 2 p
    -- 1 -> mid -> sends 10, 100; then 2 -> mid -> sends 20, 200
    -- FIFO: 10, 100, 20, 200
    result `shouldBe` [10, 100, 20, 200]

--------------------------------------------------------------------------------
-- CardGame Tests
--------------------------------------------------------------------------------

cardGameTests :: Spec
cardGameTests = do
  it "draws cards from deck to hand" $ do
    let result = CG.testBasicGame
    result `shouldContain` [CG.Drew [CG.Card "Fire" 3, CG.Card "Ice" 2]]

  it "plays cards and accumulates score" $ do
    let result = CG.testBasicGame
    result `shouldContain` [CG.Played (CG.Card "Fire" 3) 3]
    result `shouldContain` [CG.Played (CG.Card "Ice" 2) 5]
    result `shouldContain` [CG.TurnEnded 5]

  it "reports error when playing card not in hand" $ do
    let result = CG.testErrors
    result `shouldContain` [CG.Error "No card: Ghost"]

  it "reports error when drawing from empty deck" $ do
    let result = CG.testErrors
    result `shouldContain` [CG.Error "Deck empty"]

--------------------------------------------------------------------------------
-- Inventory Tests
--------------------------------------------------------------------------------

inventoryTests :: Spec
inventoryTests = do
  it "adds products and tracks stock" $ do
    let result = Inv.testBasic
    result `shouldContain` [Inv.EvtOut (Inv.ProductAdded "apple" "Fresh Apples" 100)]
    result `shouldContain` [Inv.EvtOut (Inv.StockRemoved "apple" 20 80)]

  it "triggers low stock alert and auto-restocks" $ do
    let result = Inv.testChainReaction
    result `shouldContain` [Inv.AlertOut (Inv.LowStock "milk" 3)]
    result `shouldContain` [Inv.AutoRestock "milk" 10]
    result `shouldContain` [Inv.EvtOut (Inv.Restocked "milk" 10 13)]

  it "triggers out-of-stock with larger restock" $ do
    let result = Inv.testOutOfStock
    result `shouldContain` [Inv.AlertOut (Inv.OutOfStock "eggs")]
    result `shouldContain` [Inv.AutoRestock "eggs" 20]

  it "rejects invalid commands" $ do
    let result = Inv.testValidation
    -- Product not found
    result `shouldContain` [Inv.EvtOut (Inv.CommandRejected (Inv.RemoveStock "ghost" 5) "Product not found")]
    -- Duplicate
    result `shouldContain` [Inv.EvtOut (Inv.CommandRejected (Inv.AddProduct "water" "Duplicate" 10) "Product already exists")]

--------------------------------------------------------------------------------
-- Router Tests
--------------------------------------------------------------------------------

data TestInput
  = InputA Int
  | InputB String
  deriving (Show, Eq, GHC.Generic)

instance Generic TestInput

newtype RouterActions s = RouterActions { routerPort :: Port s TestInput }

data SharedActions s = SharedActions (Port s Int) (Port s Int)

routerTests :: Spec
routerTests = do
  it "routes sum type to correct ports" $ do
    let result = runIdentity $ execWriterT $
          withSealed (seal $ do
            pA <- addStateless $ \n -> lift (tell ["A: " ++ show (n :: Int)])
            pB <- addStateless $ \s -> lift (tell ["B: " ++ s])
            p <- addH $ routerPFor @TestInput (pA :* pB :* Nil)
            pure $ RouterActions p
          ) $ \a -> do
            emit (InputA 42) (routerPort a)
            emit (InputB "hello") (routerPort a)
            emit (InputA 99) (routerPort a)
    result `shouldBe` ["A: 42", "B: hello", "A: 99"]

  it "works with shared state handlers" $ do
    let result = runIdentity $ execWriterT $
          withSealed (seal $ do
            out <- addStateless $ \n -> lift (tell [n :: Int])
            -- Two handlers sharing Int state
            let h1 n st = send (st + n) out >> pure (st + n)
                h2 n st = send (st * n) out >> pure (st * n)
            ports <- addShared (1 :: Int) (h1 -: h2 -: Nil)
            let (p1 :* p2 :* Nil) = ports
            pure $ SharedActions p1 p2
          ) $ \(SharedActions p1 p2) -> do
            emit (5 :: Int) p1   -- st=1, send 1+5=6, st becomes 6
            emit (2 :: Int) p2   -- st=6, send 6*2=12, st becomes 12
            emit (3 :: Int) p1   -- st=12, send 12+3=15, st becomes 15
    result `shouldBe` [6, 12, 15]
