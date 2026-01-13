{-# LANGUAGE RecursiveDo #-}
module Examples.Boolean where

import DEGM.Core
import DEGM.SOP
import Examples.Helpers

import Control.Monad.Writer
import Data.Functor.Contravariant

type Bit = Bool
type CircuitM = Writer String
type Build s = BuildM s CircuitM
type Run s = RunM s CircuitM

type OnePort s   = Port s Bit
type TwoPort s   = (Port s Bit, Port s Bit)
type ThreePort s = (Port s Bit, Port s Bit, Port s Bit)

gate2 :: forall s. (Bit -> Bit -> Bit) -> OnePort s -> Build s (TwoPort s)
gate2 op outPort = do
  hs <- fifoBarrier (fromNP >$< stateless run)
  let (h1 :* h2 :* Nil) = hs
  liftA2 (,) (addH h1) (addH h2)
  where
    run (a, b) = send (op a b) outPort

fanout :: [OnePort s] -> Build s (OnePort s)
fanout = addH . broadcastP

andGate, orGate, xorGate :: OnePort s -> Build s (TwoPort s)
andGate = gate2 (&&)
orGate  = gate2 (||)
xorGate = gate2 (/=)

notGate :: OnePort s -> Build s (OnePort s)
notGate outPort = addStateless $ (`send` outPort) . not

halfAdder :: TwoPort s -> Build s (TwoPort s)
halfAdder (sumOut, carryOut) = do
  (xorA, xorB) <- xorGate sumOut
  (andA, andB) <- andGate carryOut
  inA <- fanout [xorA, andA]
  inB <- fanout [xorB, andB]
  pure (inA, inB)

fullAdder :: TwoPort s -> Build s (ThreePort s)
fullAdder (sumOut, carryOut) = mdo
  (inA, inB) <- halfAdder (ha1Sum, ha1Carry)
  (ha2A, ha2B) <- halfAdder (ha2Sum, ha2Carry)
  (orA, orB) <- orGate carryOut
  let
    ha1Sum   = ha2A
    ha1Carry = orA
    ha2Sum   = sumOut
    ha2Carry = orB
  pure (inA, inB, ha2B)

newtype FAInterface s = FAInterface (ThreePort s)

emitLog :: String -> EmitM s CircuitM ()
emitLog = lift . tell . (++ "\n")

testCircuit :: Sealed CircuitM FAInterface
testCircuit = seal $ FAInterface <$> (do
  logSum <- addStateless $ \s -> emitLog $ "computed sum " ++ show s
  logCarry <- addStateless $ \c -> emitLog $ "computed carry " ++ show c
  fullAdder (logSum, logCarry))

runTestCircuit :: String
runTestCircuit = execWriter $ withSealed testCircuit $ run
  where
    run (FAInterface (a, b, c)) = do
      emit True a
      emit False a
      emit True b
      emit False b
      emit True c
      emit False c

{-
>>> runTestCircuit
"computed sum True\ncomputed carry True\ncomputed sum False\ncomputed carry False\n"
-}
