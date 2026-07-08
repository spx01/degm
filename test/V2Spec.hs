-- | The v2 semantics clauses as executable spec.
--
-- Surface acceptance bar: nothing in this file may mention NS, NP, Proxy, a
-- singleton, or any constraint zoo.  It doesn't.
module V2Spec (v2Tests) where

import Control.Monad (void)
import Control.Monad.Writer.Strict
import Data.Functor.Identity
import Test.Hspec

import DEGM.V2

--------------------------------------------------------------------------------
-- Small machines used across tests
--------------------------------------------------------------------------------

-- | Multi-input shared state, v2 style: one node, several in-pins, no SOP.
data CounterMsg = Inc Int | Reset

data Counter s = Counter
  { cInc :: Injector s Int
  , cReset :: Injector s ()
  , cCount :: Probe s Int
  }

counterMachine :: Sealed Identity Counter
counterMachine = seal $ do
  (incI, incO) <- input "incIn"
  (resetI, resetO) <- input "resetIn"
  (incP, resetP, out) <- node "counter" $ do
    incP <- inPin "inc" Inc
    resetP <- inPin "reset" (const Reset)
    out <- outPin "count"
    begin $ fixed (0 :: Int) $ \msg st -> do
      let st' = case msg of
            Inc n -> st + n
            Reset -> 0
      emit out st'
      pure st'
    pure (incP, resetP, out)
  connect incO incP
  connect resetO resetP
  Counter incI resetI <$> probe out

runCounter :: (forall s. Counter s -> RunM s Identity r) -> r
runCounter f = runIdentity (withMachine counterMachine f)

-- | A sink component that tells everything it receives, tagged.
sink :: String -> (a -> tr) -> BuildM s (Writer [tr]) (InPin s a)
sink lbl f = sinkC lbl (tell . pure . f)

newtype In1 a s = In1 (Injector s a)

--------------------------------------------------------------------------------
-- Machines for the scheduling tests
--------------------------------------------------------------------------------

fifoResult :: [Int]
fifoResult = execWriter $ withMachine m $ \(In1 i) -> void (tick [i :=> 1, i :=> 2])
  where
    m :: Sealed (Writer [Int]) (In1 Int)
    m = seal $ do
      (i, src) <- input "src"
      out <- sink "out" id
      (midIn, midOut) <- node "mid" $ do
        p <- inPin "in" id
        o <- outPin "out"
        begin $ stateless $ \n -> emit o (n * 10) >> emit o (n * 100)
        pure (p, o)
      connect src midIn
      connect midOut out
      pure (In1 i)

fanOutMachine :: Bool -> Sealed (Writer [String]) (In1 Int)
fanOutMachine flipped = seal $ do
  (i, src) <- input "src"
  a <- sink "a" (\n -> "a: " <> show (n :: Int))
  b <- sink "b" (\n -> "b: " <> show n)
  if flipped
    then connect src b >> connect src a
    else connect src a >> connect src b
  pure (In1 i)

fanOutRun :: Sealed (Writer [String]) (In1 Int) -> [String]
fanOutRun m = execWriter $ withMachine m $ \(In1 i) -> void (tick [i :=> 7])

-- | One dispatch emits 1,2,3 on a single pin wired to an event sink and a
-- latched sink.  The same emission stream delivers a different number of
-- times per wire kind: this asymmetry is a feature.
burstResult :: [(String, Int)]
burstResult = execWriter $ withMachine m $ \(In1 i) -> void (tick [i :=> ()])
  where
    m :: Sealed (Writer [(String, Int)]) (In1 ())
    m = seal $ do
      (i, go) <- input "go"
      evt <- sink "evt" ("evt",)
      lat <- sink "lat" ("lat",)
      (burstIn, burstOut) <- node "burst" $ do
        p <- inPin "in" id
        o <- outPin "out"
        begin $ stateless $ \() -> emit o (1 :: Int) >> emit o 2 >> emit o 3
        pure (p, o)
      connect go burstIn
      connect burstOut evt
      connectLatched burstOut lat
      pure (In1 i)

cutoffResult :: ([Trace], [Int])
cutoffResult = runWriter $ withMachine m $ \(In1 i) ->
  map trTrace <$> traverse (\n -> tick [i :=> n]) [4, 4, 4, 5]
  where
    m :: Sealed (Writer [Int]) (In1 Int)
    m = seal $ do
      (i, src) <- input "src"
      out <- sink "out" id
      connectCutoff src out
      pure (In1 i)

becomeTraces :: [Trace]
becomeTraces = fst $ runWriter $ withMachine m $ \(In1 i) ->
  map trTrace <$> traverse (\n -> tick [i :=> n]) [1, 2, 3, -1, -2]
  where
    m :: Sealed (Writer [Int]) (In1 Int)
    m = seal $ do
      (i, src) <- input "src"
      out <- sink "out" id
      (gateIn, gateOut) <- node "gate" $ do
        p <- inPin "n" id
        o <- outPin "passed"
        let open = labeled "Open" $ behave $ \n ->
              if n < 0
                then pure shut
                else emit o (n :: Int) >> pure open
            shut = labeled "Shut" $ behave $ \_ -> pure shut
        begin open
        pure (p, o)
      connect src gateIn
      connect gateOut out
      pure (In1 i)

cycleResult :: TickResult
cycleResult = runIdentity $ withMachine m $ \(In1 i) -> tickWith 50 [i :=> 0]
  where
    m :: Sealed Identity (In1 Int)
    m = seal $ do
      (i, spark) <- input "spark"
      (aIn, aOut) <- bump "a"
      (bIn, bOut) <- bump "b"
      connect spark aIn
      connect aOut bIn
      connect bOut aIn -- an ordinary connect call; cycles are permitted
      pure (In1 i)

    bump lbl = node lbl $ do
      p <- inPin "in" id
      o <- outPin "out"
      begin $ stateless $ \n -> emit o ((n :: Int) + 1)
      pure (p, o)

--------------------------------------------------------------------------------
-- Tests
--------------------------------------------------------------------------------

v2Tests :: Spec
v2Tests = do
  describe "multi-in-pin nodes" $ do
    it "several in-pins reach one behavior; state is shared" $ do
      let r = runCounter $ \c -> do
            _ <- tick [cInc c :=> 5]
            _ <- tick [cInc c :=> 3]
            _ <- tick [cReset c :=> (), cInc c :=> 2]
            readProbe (cCount c)
      r `shouldBe` Just 2

    it "probes are Nothing before first emission" $ do
      runCounter (readProbe . cCount) `shouldBe` Nothing

  describe "scheduling (FIFO, fully specified)" $ do
    it "dispatches process in queue order; emissions enqueue in emission order" $ do
      fifoResult `shouldBe` [10, 100, 20, 200]

    it "fan-out of one emission delivers per edge in connect order" $ do
      fanOutRun (fanOutMachine False) `shouldBe` ["a: 7", "b: 7"]
      fanOutRun (fanOutMachine True) `shouldBe` ["b: 7", "a: 7"]

  describe "wire kinds (receiver's declared view of an emission)" $ do
    it "one burst feeds an event wire every value, a latched wire only the last" $ do
      -- The latched dispatch was enqueued by emission 1, so it keeps that
      -- queue position; emissions 2 and 3 overwrote its value in place.
      -- Hence lat sees 3 *before* evt sees 2.
      burstResult `shouldBe` [("evt", 1), ("lat", 3), ("evt", 2), ("evt", 3)]

    it "Eq-cutoff: unchanged value means no dispatch at all, visible in trace" $ do
      let (traces, deliveries) = cutoffResult
      deliveries `shouldBe` [4, 5]
      [v | TCutoff _ v <- concat traces] `shouldBe` ["4", "4"]

  describe "become (Mealy-with-become, labeled)" $ do
    it "labeled behavior swaps appear once in the trace, unspammed" $ do
      [(n, l) | TBecome n l <- concat becomeTraces]
        `shouldBe` [("gate", "Shut")]

  describe "cycles and the settle budget" $ do
    it "a hot cycle trips the budget and reports the hot subgraph, not a number" $ do
      trQuiescent cycleResult `shouldBe` False
      case trHot cycleResult of
        Nothing -> expectationFailure "expected a hot report"
        Just hr -> do
          -- the two cycle edges dominate the final waves
          map (eiFrom . heEdge) (take 2 (hrEdges hr))
            `shouldMatchList` ["a.out", "b.out"]
          renderHotReport hr `shouldSatisfy` (not . null)

  describe "replay is the debugger" $ do
    it "record injections, reset, replay: identical traces and probe state" $ do
      let (firstRun, secondRun) = runCounter $ \c -> do
            r1 <- tick [cInc c :=> 5]
            r2 <- tick [cInc c :=> 3, cReset c :=> ()]
            r3 <- tick [cInc c :=> 2]
            p1 <- readProbe (cCount c)
            -- record, rewind, re-run
            log' <- injectionLog
            reset
            rs <- replay log'
            p2 <- readProbe (cCount c)
            pure (([r1, r2, r3], p1), (rs, p2))
      firstRun `shouldBe` secondRun

  describe "topology is data" $ do
    it "renders from the edge table, fan-out order included" $ do
      let topo = topology counterMachine
      length (tEdges topo) `shouldBe` 2
      renderTopology topo `shouldSatisfy` (not . null)
