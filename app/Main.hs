-- | Demo: the DEGM v2 acceptance slice, observed through everything the
-- kernel gives away for free — topology, trace, probes, replay.
module Main (main) where

import Control.Monad (forM_, replicateM, unless)
import Data.Functor.Identity (runIdentity)

import DEGM.V2
import Examples.DragSlice

dt :: Double
dt = 1 / 60

main :: IO ()
main = do
  section "Topology (rendered from the edge table; order = fan-out order)"
  putStr (renderTopology (topology editorMachine))

  let (annotated, dropTrace, finalFrame, replayOk) =
        runIdentity $ withMachine editorMachine $ \e -> do
          let gesture =
                [ ("pick the piece up at (1,1)", [eMouse e :=> MDown (V2 1.5 1.5)])
                , ("drag toward (3,2)", [eMouse e :=> MMove (V2 3.2 2.2), eTick e :=> dt])
                , ("wiggle inside the same cell", [eMouse e :=> MMove (V2 3.3 2.3), eTick e :=> dt])
                , ("drag to (5,2)", [eMouse e :=> MMove (V2 5.5 2.5), eTick e :=> dt])
                , ("drop", [eMouse e :=> MUp (V2 5.5 2.5), eTick e :=> dt])
                ]
          told <- mapM (\(what, ins) -> (,) what <$> tick ins) gesture
          easing <- replicateM 60 (tick [eTick e :=> dt])
          f1 <- readFrame e
          -- replay the whole session from the recorded injections alone
          log' <- injectionLog
          reset
          results2 <- replay log'
          f2 <- readFrame e
          let results1 = map snd told <> easing
          pure
            ( told
            , trTrace (snd (last told))
            , f1
            , (results1, f1) == (results2, f2)
            )

  section "One drag gesture, tick by tick (injections and labeled becomes)"
  forM_ annotated $ \(what, tr) -> do
    putStrLn ("-- " <> what)
    forM_ (trTrace tr) $ \case
      ev@TBecome {} -> putStrLn ("   " <> renderEvent ev)
      ev@TInject {} -> putStrLn ("   " <> renderEvent ev)
      _ -> pure ()

  section "Full trace of the drop tick (readable by a human, or it's a bug)"
  putStr (renderTrace dropTrace)

  section "Final frame (a pure function of quiescent probe state)"
  putStr (renderFrame finalFrame)

  section "Replay"
  putStrLn $
    if replayOk
      then "recorded injections re-ran to identical traces and probes; determinism held"
      else "REPLAY DIVERGED - determinism is broken"
  unless replayOk (fail "replay diverged")

section :: String -> IO ()
section t = putStrLn ("\n=== " <> t <> " ===")
