-- | The acceptance test from the design brief, executable:
--
--   * the slice must be replayable: record its injections, re-run, get
--     identical probe states and trace;
--   * the trace of one drag gesture must be readable by a human — labeled
--     nodes, labeled becomes, named pins.
module DragSliceSpec (dragSliceTests) where

import Control.Monad (replicateM)
import Data.Functor.Identity
import Data.List (isInfixOf)
import qualified Data.Set as St
import Test.Hspec

import DEGM.V2
import Examples.DragSlice

runEditor :: (forall s. Editor s -> RunM s Identity r) -> r
runEditor f = runIdentity (withMachine editorMachine f)

dt :: Double
dt = 1 / 60

-- | One drag gesture: pick the piece up at (1,1), wander, drop it at (5,2).
-- Every tick carries time as data; mouse events ride along in the mailbox.
gesture :: Editor s -> [[TickIn s]]
gesture e =
  [ [eTick e :=> dt]
  , [eMouse e :=> MDown (V2 1.5 1.5), eTick e :=> dt]
  , [eMouse e :=> MMove (V2 3.2 2.2), eTick e :=> dt] -- preview: Just (3,2)
  , [eMouse e :=> MMove (V2 3.3 2.3), eTick e :=> dt] -- same cell: cutoff
  , [eMouse e :=> MMove (V2 5.5 2.5), eTick e :=> dt] -- preview: Just (5,2)
  , [eMouse e :=> MUp (V2 5.5 2.5), eTick e :=> dt] -- drop, commit, ease home
  ]
    <> replicate 60 [eTick e :=> dt] -- let the animation settle

playGesture :: Editor s -> RunM s Identity [TickResult]
playGesture e = traverse tick (gesture e)

dragSliceTests :: Spec
dragSliceTests = do
  describe "the drag slice (IQ Puzzler editor, headless)" $ do
    it "every tick settles to quiescence" $ do
      runEditor (fmap (map trQuiescent) . playGesture)
        `shouldSatisfy` and

    it "the piece lands exactly on the snapped cell, seen from the probes" $ do
      let f = runEditor $ \e -> playGesture e >> readFrame e
      fPos f `shouldBe` V2 5 2
      fPreview f `shouldBe` Nothing
      fBoard f `shouldBe` blocked0 <> St.fromList [(5, 2), (6, 2), (5, 3), (6, 3), (5, 4)]

    it "rendering is a pure function of quiescent probe state" $ do
      let f = runEditor $ \e -> playGesture e >> readFrame e
      renderFrame f
        `shouldBe` unlines
          [ "........###"
          , "........##."
          , ".....@@.#.."
          , ".....@@.#.."
          , ".....@....."
          ]

    it "an invalid drop sends the piece home and restores the board" $ do
      let f = runEditor $ \e -> do
            _ <- tick [eMouse e :=> MDown (V2 1.5 1.5)]
            _ <- tick [eMouse e :=> MMove (V2 8.6 1.6)] -- over the blocked wall
            _ <- tick [eMouse e :=> MUp (V2 8.6 1.6)]
            _ <- replicateM 90 (tick [eTick e :=> dt])
            readFrame e
      fPos f `shouldBe` worldPos origin0
      fBoard f `shouldBe` blocked0 <> St.fromList (cellsAt origin0)

    it "the cue node hears preview *changes*, not mouse moves (Eq-cutoff)" $ do
      let (cues, cutoffs) = runEditor $ \e -> do
            rs <- playGesture e
            n <- readProbe (eCues e)
            pure (n, [v | TCutoff ei v <- concatMap trTrace rs, eiTo ei == "cue.in"])
      -- Just (3,2), Just (5,2), Nothing — three changes despite four mouse events
      cues `shouldBe` Just 3
      cutoffs `shouldBe` ["Just (3,2)"]

  describe "the trace of one drag gesture is readable by a human" $ do
    it "shows labeled becomes and named pins" $ do
      let rendered = runEditor $ \e -> renderTrace . concatMap trTrace <$> playGesture e
      rendered `shouldSatisfy` ("pieceDrag became Dragging" `isInfixOf`)
      rendered `shouldSatisfy` ("pieceDrag became Settling" `isInfixOf`)
      rendered `shouldSatisfy` ("pieceDrag became Idle" `isInfixOf`)
      rendered `shouldSatisfy` ("snap.landed ~> pieceDrag.landed : Just (5,2)" `isInfixOf`)
      rendered `shouldSatisfy` ("inject mouse.in <- MUp (V2 5.5 2.5)" `isInfixOf`)
      rendered `shouldSatisfy` ("board.view ~> snap.board" `isInfixOf`)

  describe "the slice is replayable" $ do
    it "record injections, reset, replay: identical traces and identical frame" $ do
      let (run1, run2) = runEditor $ \e -> do
            rs1 <- playGesture e
            f1 <- readFrame e
            log' <- injectionLog
            reset
            rs2 <- replay log'
            f2 <- readFrame e
            pure ((rs1, f1), (rs2, f2))
      run1 `shouldBe` run2
