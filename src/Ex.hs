{-# LANGUAGE PatternSynonyms #-}
module Ex where

import Control.Monad.Identity
import Control.Monad.Writer

import qualified Proto as M
import Data.Functor.Const
import Control.Monad
import Control.Monad.State.Strict (evalStateT)

type ActionM = Writer String

data Actions s = Actions
  { aPort :: M.Port s (Either String Int)
  }

data Built = Built (M.Built ActionM Actions)

node :: M.Node s ActionM (Either String Int)
node = M.sumNode l r
  where
    l = (`M.mkNode` (0 :: Int)) $ \s st -> do
      lift . tell $ "hi, " ++ s ++ "\n"
      pure (st + 1)
    r = (`M.mkNode` False) $ \i st -> do
      when st (lift . tell $ "hmm " ++ show i ++ "\n")
      pure (not st)

built :: Built
built = Built (M.buildMachine $ do
  inPort <- M.addNode node
  pure $ Actions
    { aPort = inPort
    })

t :: String
t = runIdentity $ go built
  where
    go (Built (M.Built m a)) = execWriterT . (`evalStateT` m) $ do
      M.machSend (Left "abc") p
      M.machSend (Right 12) p
      M.machSend (Right 12) p
      M.machSend (Right 12) p
      M.machSend (Right 12) p
      where
        p = aPort a
