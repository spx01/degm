module Examples.BehaviorSwap where

import Control.Monad.Writer.Strict
import Data.Functor.Identity

import DEGM.Core

-- | Demonstrates Node's ability to replace its own behavior.
--
-- The Node type is:
--   newtype Node s m a = Node { runNode :: a -> EmitM s m (Node s m a) }
--
-- Each message handler returns the Node that will handle the NEXT message.
-- This isn't just state - the actual handler function can change completely.
--
-- Example: A protocol handler that goes through distinct phases:
--   1. Handshake: expects "HELLO", responds with "READY"
--   2. Authenticated: accepts commands, responds to them
--   3. Goodbye: expects "BYE", then becomes unresponsive

--------------------------------------------------------------------------------
-- Types
--------------------------------------------------------------------------------

data Input
  = Hello
  | Command String
  | Bye
  deriving (Show, Eq)

data Output
  = Ready
  | Response String
  | Goodbye
  | ProtocolError String
  deriving (Show, Eq)

--------------------------------------------------------------------------------
-- The Protocol Handler - each phase is a different Node
--------------------------------------------------------------------------------

-- | Initial state: waiting for handshake
awaitingHandshake :: Port s Output -> Node s (Writer [Output]) Input
awaitingHandshake out = Node $ \case
  Hello -> do
    send Ready out
    -- Return a DIFFERENT node for the next message
    pure (authenticated out)
  other -> do
    send (ProtocolError $ "Expected HELLO, got: " ++ show other) out
    pure (awaitingHandshake out)  -- Stay in this phase

-- | After handshake: accept commands
authenticated :: Port s Output -> Node s (Writer [Output]) Input
authenticated out = Node $ \case
  Command cmd -> do
    send (Response $ "Executed: " ++ cmd) out
    pure (authenticated out)  -- Stay authenticated
  Bye -> do
    send Goodbye out
    pure terminated  -- Become unresponsive
  Hello -> do
    send (ProtocolError "Already authenticated") out
    pure (authenticated out)

-- | Terminal state: ignore everything
terminated :: Node s (Writer [Output]) Input
terminated = Node $ \_ -> pure terminated

--------------------------------------------------------------------------------
-- A more interesting example: Adaptive behavior
--------------------------------------------------------------------------------

-- | A node that "learns" from inputs and changes behavior accordingly.
-- After seeing 3 negative numbers, it starts doubling all outputs.

data NumInput = Num Int deriving (Show, Eq)
data NumOutput = Result Int | ModeChanged String deriving (Show, Eq)

adaptiveNode :: Port s NumOutput -> Node s (Writer [NumOutput]) NumInput
adaptiveNode out = normalMode out 0

normalMode :: Port s NumOutput -> Int -> Node s (Writer [NumOutput]) NumInput
normalMode out negCount = Node $ \(Num n) ->
  if n < 0
    then do
      send (Result n) out
      let newCount = negCount + 1
      if newCount >= 3
        then do
          send (ModeChanged "Too many negatives! Entering defensive mode.") out
          pure (defensiveMode out)
        else pure (normalMode out newCount)
    else do
      send (Result n) out
      pure (normalMode out negCount)

defensiveMode :: Port s NumOutput -> Node s (Writer [NumOutput]) NumInput
defensiveMode out = Node $ \(Num n) -> do
  -- In defensive mode, double everything to "compensate"
  send (Result (n * 2)) out
  pure (defensiveMode out)

--------------------------------------------------------------------------------
-- System Construction
--------------------------------------------------------------------------------

newtype ProtocolActions s = ProtocolActions { protoPort :: Port s Input }

buildProtocol :: Sealed (Writer [Output]) ProtocolActions
buildProtocol = seal $ do
  out <- addStateless $ \e -> lift (tell [e])
  p <- addN $ awaitingHandshake out
  pure $ ProtocolActions p

newtype AdaptiveActions s = AdaptiveActions { adaptPort :: Port s NumInput }

buildAdaptive :: Sealed (Writer [NumOutput]) AdaptiveActions
buildAdaptive = seal $ do
  out <- addStateless $ \e -> lift (tell [e])
  p <- addN $ adaptiveNode out
  pure $ AdaptiveActions p

--------------------------------------------------------------------------------
-- Tests
--------------------------------------------------------------------------------

testProtocol :: [Output]
testProtocol = runIdentity $ execWriterT $
  withSealed buildProtocol $ \a -> do
    emit (Command "foo") (protoPort a)  -- Error: not authenticated yet
    emit Hello (protoPort a)             -- Handshake
    emit (Command "bar") (protoPort a)  -- Works now
    emit (Command "baz") (protoPort a)  -- Still works
    emit Hello (protoPort a)             -- Error: already authenticated
    emit Bye (protoPort a)               -- Goodbye
    emit (Command "qux") (protoPort a)  -- Ignored (terminated)

{-
>>> testProtocol
[ ProtocolError "Expected HELLO, got: Command \"foo\""
, Ready
, Response "Executed: bar"
, Response "Executed: baz"
, ProtocolError "Already authenticated"
, Goodbye
]
-- Note: last Command is silently ignored because we're in terminated state
-}

testAdaptive :: [NumOutput]
testAdaptive = runIdentity $ execWriterT $
  withSealed buildAdaptive $ \a -> do
    emit (Num 10) (adaptPort a)    -- Normal: 10
    emit (Num (-1)) (adaptPort a)  -- Normal: -1 (neg count: 1)
    emit (Num 5) (adaptPort a)     -- Normal: 5
    emit (Num (-2)) (adaptPort a)  -- Normal: -2 (neg count: 2)
    emit (Num (-3)) (adaptPort a)  -- Normal: -3 (neg count: 3) -> mode change!
    emit (Num 10) (adaptPort a)    -- Defensive: 20 (doubled!)
    emit (Num (-5)) (adaptPort a)  -- Defensive: -10 (still doubled)

{-
>>> testAdaptive
[ Result 10
, Result (-1)
, Result 5
, Result (-2)
, Result (-3)
, ModeChanged "Too many negatives! Entering defensive mode."
, Result 20
, Result (-10)
]
-}
