-- | Prelude combinators.  The admission rule (from the design brief): a
-- combinator earns inclusion only by removing a specific ugliness from the
-- acceptance slice or its tests.  This module is short because most of the
-- v1 prelude *dissolved* rather than migrated:
--
--   * @holdH@ and @cutoff@ became wire kinds ('connectLatched',
--     'connectCutoff') — holding and deduplication are properties of the
--     receiver's edge, not extra nodes;
--   * @split@ / routers became in-pin injections ('inPin' with a constructor)
--     — fan-in over a node's input sum needs no machinery;
--   * @broadcastP@ / fan-out became the edge table — connect the same out-pin
--     twice;
--   * tick fan-out is just an 'input' pin wired to whoever wants time.
--
-- @mapC@ and @filterC@ are deliberately absent: nothing in the slice wanted
-- them yet.  When something does, they earn their two lines.
module DEGM.V2.Prelude (
  scanC,
  sinkC,
) where

import Control.Monad.Writer.Strict (lift)

import DEGM.V2.Kernel

-- | A fold-as-component: state accumulates over inputs, each new state is
-- emitted.  (Earned by the slice's @cue@ node, which counts preview changes.)
scanC :: (Monad m) => String -> (a -> st -> st) -> st -> BuildM s m (InPin s a, OutPin s st)
scanC lbl step st0 = node lbl $ do
  p <- inPin "in" id
  o <- outPin "out"
  begin $ fixed st0 $ \a st -> do
    let st' = step a st
    emit o st'
    pure st'
  pure (p, o)

-- | Consume values into the app monad @m@ and emit nothing.  (Earned by the
-- kernel tests, which observe machines through @Writer@.)
sinkC :: (Monad m) => String -> (a -> m ()) -> BuildM s m (InPin s a)
sinkC lbl act = node lbl $ do
  p <- inPin "in" id
  begin $ stateless (lift . act)
  pure p
