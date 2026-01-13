{-# LANGUAGE RecursiveDo #-}
module Examples.Inventory where

import Control.Monad.Writer.Strict
import Data.Functor.Identity
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as M

import DEGM.Core
import DEGM.SOP

-- | Event-Sourced Inventory System
--
-- Demonstrates:
--   • RecursiveDo for cyclic message flow
--   • Intermediary processing (command validation)
--   • Shared state (inventory projection)
--   • Chain reactions (low stock → auto-restock → events → possibly more alerts)
--
-- Topology:
--
--     ┌─────────────────────────────────────────────┐
--     │                                             ▼
--   Command ──▶ CommandHandler ──▶ InventoryProjection ──▶ AlertHandler
--     ▲              │                                          │
--     │              ▼                                          │
--     │          EventLog                                       │
--     └─────────────────────────────────────────────────────────┘
--
-- The cycle: AlertHandler detects low stock → sends RestockCommand →
-- CommandHandler emits RestockedEvent → Projection updates →
-- might trigger more alerts (or break the cycle when stock is sufficient)

--------------------------------------------------------------------------------
-- Domain Types
--------------------------------------------------------------------------------

type ProductId = String

data Command
  = AddProduct ProductId String Int    -- id, name, initial quantity
  | RemoveStock ProductId Int          -- id, quantity to remove
  | Restock ProductId Int              -- id, quantity to add
  deriving (Show, Eq)

data Event
  = ProductAdded ProductId String Int
  | StockRemoved ProductId Int Int     -- id, removed, remaining
  | Restocked ProductId Int Int        -- id, added, new total
  | CommandRejected Command String     -- failed command with reason
  deriving (Show, Eq)

data Alert
  = LowStock ProductId Int             -- id, current quantity
  | OutOfStock ProductId
  deriving (Show, Eq)

-- Projection state: product info and current quantities
data Inventory = Inventory
  { products   :: Map ProductId (String, Int)  -- name, quantity
  , lowThreshold :: Int
  , restockAmount :: Int
  } deriving (Show)

--------------------------------------------------------------------------------
-- Output: Everything that happened
--------------------------------------------------------------------------------

data Output
  = EvtOut Event
  | AlertOut Alert
  | AutoRestock ProductId Int          -- automatic restock was triggered
  deriving (Show, Eq)

type M = Writer [Output]

--------------------------------------------------------------------------------
-- System Construction
--------------------------------------------------------------------------------

newtype Actions s = Actions
  { commandPort :: Port s Command
  }

buildInventory :: Int -> Int -> Sealed M Actions
buildInventory threshold restock = seal $ mdo
  -- Event log: terminal node that records events
  eventLog <- addStateless $ \e -> lift $ tell [EvtOut e]

  -- Inventory projection: processes events, maintains state, emits alerts
  ports <- addShared (Inventory M.empty threshold restock)
    (onEvent alertHandler -: onAlertHandled -: Nil)
  let (eventIn :* alertIn :* Nil) = ports

  -- Command handler: validates commands, emits events
  cmdHandler <- addH $ commandHandler eventIn eventLog

  -- Alert handler: receives alerts, may trigger auto-restock
  alertHandler <- addH $ alertHandlerNode cmdHandler alertIn

  pure $ Actions cmdHandler

--------------------------------------------------------------------------------
-- Command Handler: Validates and transforms commands into events
--------------------------------------------------------------------------------

commandHandler
  :: Port s Event           -- send events to projection
  -> Port s Event           -- send events to log
  -> Handler s M (Map ProductId Int) Command
commandHandler projectionPort logPort = mkH M.empty handle
  where
    -- Track known products for validation (local state, separate from projection)
    handle cmd known = case cmd of

      AddProduct pid name qty
        | M.member pid known -> do
            emit' (CommandRejected cmd "Product already exists")
            pure known
        | qty < 0 -> do
            emit' (CommandRejected cmd "Quantity cannot be negative")
            pure known
        | otherwise -> do
            emit' (ProductAdded pid name qty)
            pure $ M.insert pid qty known

      RemoveStock pid qty
        | qty <= 0 -> do
            emit' (CommandRejected cmd "Must remove positive quantity")
            pure known
        | otherwise -> case M.lookup pid known of
            Nothing -> do
              emit' (CommandRejected cmd "Product not found")
              pure known
            Just current
              | qty > current -> do
                  emit' (CommandRejected cmd $
                    "Insufficient stock: have " ++ show current ++ ", need " ++ show qty)
                  pure known
              | otherwise -> do
                  let remaining = current - qty
                  emit' (StockRemoved pid qty remaining)
                  pure $ M.insert pid remaining known

      Restock pid qty
        | qty <= 0 -> do
            emit' (CommandRejected cmd "Must restock positive quantity")
            pure known
        | otherwise -> case M.lookup pid known of
            Nothing -> do
              emit' (CommandRejected cmd "Product not found")
              pure known
            Just current -> do
              let newTotal = current + qty
              emit' (Restocked pid qty newTotal)
              pure $ M.insert pid newTotal known

      where
        emit' evt = do
          send evt projectionPort
          send evt logPort

--------------------------------------------------------------------------------
-- Inventory Projection: Maintains state, detects low stock
--------------------------------------------------------------------------------

onEvent :: Port s Alert -> Handler' s M Inventory Event
onEvent alertPort evt inv = case evt of
  ProductAdded pid name qty -> do
    let inv' = inv { products = M.insert pid (name, qty) (products inv) }
    checkStock alertPort pid qty inv'
    pure inv'

  StockRemoved pid _ remaining -> do
    let inv' = inv { products = M.adjust (\(n, _) -> (n, remaining)) pid (products inv) }
    checkStock alertPort pid remaining inv'
    pure inv'

  Restocked pid _ newTotal -> do
    let inv' = inv { products = M.adjust (\(n, _) -> (n, newTotal)) pid (products inv) }
    -- Don't check stock after restock - breaks the cycle when stock is sufficient
    pure inv'

  CommandRejected _ _ ->
    pure inv  -- Rejections don't change state

checkStock :: Port s Alert -> ProductId -> Int -> Inventory -> EmitM s M ()
checkStock alertPort pid qty inv
  | qty == 0                   = send (OutOfStock pid) alertPort
  | qty <= lowThreshold inv    = send (LowStock pid qty) alertPort
  | otherwise                  = pure ()

-- When an alert has been handled, we just note it (no state change needed)
onAlertHandled :: Handler' s M Inventory Alert
onAlertHandled _alert = pure

--------------------------------------------------------------------------------
-- Alert Handler: Reacts to alerts, may auto-restock
--------------------------------------------------------------------------------

alertHandlerNode
  :: Port s Command          -- send restock commands
  -> Port s Alert            -- notify projection that alert was handled
  -> Handler s M () Alert
alertHandlerNode cmdPort projPort = stateless $ \alert -> do
  lift $ tell [AlertOut alert]
  case alert of
    OutOfStock pid -> do
      -- Auto-restock out-of-stock items with a larger amount
      lift $ tell [AutoRestock pid 20]
      send (Restock pid 20) cmdPort
      send alert projPort

    LowStock pid _qty -> do
      -- Auto-restock low items with standard amount
      lift $ tell [AutoRestock pid 10]
      send (Restock pid 10) cmdPort
      send alert projPort

--------------------------------------------------------------------------------
-- Tests
--------------------------------------------------------------------------------

-- Helper to run commands and collect all output
runInventory :: [Command] -> [Output]
runInventory cmds = runIdentity $ execWriterT $
  withSealed (buildInventory 5 10) $ \a ->
    mapM_ (\c -> emit c (commandPort a)) cmds

-- Basic test: add products, remove some stock
testBasic :: [Output]
testBasic = runInventory
  [ AddProduct "apple" "Fresh Apples" 100
  , AddProduct "bread" "Whole Wheat" 10
  , RemoveStock "apple" 20
  , RemoveStock "bread" 3
  ]
{-
>>> testBasic
[ EvtOut (ProductAdded "apple" "Fresh Apples" 100)
, EvtOut (ProductAdded "bread" "Whole Wheat" 10)
, EvtOut (StockRemoved "apple" 20 80)
, EvtOut (StockRemoved "bread" 3 7)
]
-}

-- Chain reaction: removing stock triggers low stock alert → auto restock
testChainReaction :: [Output]
testChainReaction = runInventory
  [ AddProduct "milk" "Whole Milk" 8    -- starts above threshold (5)
  , RemoveStock "milk" 5                -- drops to 3, triggers low stock!
  ]
{-
>>> testChainReaction
[ EvtOut (ProductAdded "milk" "Whole Milk" 8)
, EvtOut (StockRemoved "milk" 5 3)       -- now at 3, below threshold
, AlertOut (LowStock "milk" 3)           -- alert fired
, AutoRestock "milk" 10                  -- auto-restock triggered
, EvtOut (Restocked "milk" 10 13)        -- stock replenished to 13
]
-- Note: No more alerts after restock - the cycle terminates!
-}

-- Cascade: running out completely triggers bigger restock
testOutOfStock :: [Output]
testOutOfStock = runInventory
  [ AddProduct "eggs" "Farm Eggs" 6
  , RemoveStock "eggs" 6                 -- completely depleted!
  ]
{-
>>> testOutOfStock
[ EvtOut (ProductAdded "eggs" "Farm Eggs" 6)
, EvtOut (StockRemoved "eggs" 6 0)       -- now at 0
, AlertOut (OutOfStock "eggs")           -- out of stock alert
, AutoRestock "eggs" 20                  -- bigger restock for out-of-stock
, EvtOut (Restocked "eggs" 20 20)        -- replenished
]
-}

-- Validation: commands are validated before becoming events
testValidation :: [Output]
testValidation = runInventory
  [ RemoveStock "ghost" 5               -- product doesn't exist
  , AddProduct "water" "Spring Water" 50
  , AddProduct "water" "Duplicate" 10   -- already exists
  , RemoveStock "water" 100             -- insufficient stock
  , Restock "ghost" 10                  -- can't restock nonexistent
  ]
{-
>>> testValidation
[ EvtOut (CommandRejected (RemoveStock "ghost" 5) "Product not found")
, EvtOut (ProductAdded "water" "Spring Water" 50)
, EvtOut (CommandRejected (AddProduct "water" "Duplicate" 10) "Product already exists")
, EvtOut (CommandRejected (RemoveStock "water" 100) "Insufficient stock: have 50, need 100")
, EvtOut (CommandRejected (Restock "ghost" 10) "Product not found")
]
-}

-- Complex scenario: multiple products, cascading alerts
testComplex :: [Output]
testComplex = runInventory
  [ AddProduct "a" "Item A" 10
  , AddProduct "b" "Item B" 3           -- starts at low stock!
  , AddProduct "c" "Item C" 100
  , RemoveStock "a" 8                   -- triggers low stock
  , RemoveStock "c" 50                  -- still plenty
  ]
{-
>>> testComplex
[ EvtOut (ProductAdded "a" "Item A" 10)
, EvtOut (ProductAdded "b" "Item B" 3)
, AlertOut (LowStock "b" 3)              -- "b" starts below threshold!
, AutoRestock "b" 10
, EvtOut (Restocked "b" 10 13)
, EvtOut (ProductAdded "c" "Item C" 100)
, EvtOut (StockRemoved "a" 8 2)
, AlertOut (LowStock "a" 2)              -- "a" now below threshold
, AutoRestock "a" 10
, EvtOut (Restocked "a" 10 12)
, EvtOut (StockRemoved "c" 50 50)        -- "c" still plenty, no alert
]
-}
