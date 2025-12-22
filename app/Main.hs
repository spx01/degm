module Main (main) where

import Examples.Inventory

main :: IO ()
main = do
  putStrLn "=== Basic Operations ==="
  mapM_ print testBasic

  putStrLn "\n=== Chain Reaction (low stock → auto restock) ==="
  mapM_ print testChainReaction

  putStrLn "\n=== Out of Stock (bigger restock) ==="
  mapM_ print testOutOfStock

  putStrLn "\n=== Validation ==="
  mapM_ print testValidation

  putStrLn "\n=== Complex Scenario ==="
  mapM_ print testComplex
