module Examples.CardGame where

import Control.Monad.Writer.Strict
import Data.Functor.Identity

import DEGM.Core
import DEGM.SOP

-- | Simple card game: draw cards, play them for points, track score

data Card = Card { cardName :: String, cardValue :: Int }
  deriving (Show, Eq)

data GameState = GameState
  { deck    :: [Card]
  , hand    :: [Card]
  , discard :: [Card]
  , score   :: Int
  } deriving (Show, Eq)

-- Events
newtype Draw = Draw Int           -- draw n cards
newtype Play = Play String        -- play card by name
data EndTurn = EndTurn         -- discard hand, shuffle discard into deck

-- Output
data GameEvent
  = Drew [Card]
  | Played Card Int            -- card, new score
  | TurnEnded Int              -- final score
  | Error String
  deriving (Show, Eq)

type M = Writer [GameEvent]

data Actions s = Actions
  { drawPort    :: Port s Draw
  , playPort    :: Port s Play
  , endTurnPort :: Port s EndTurn
  }

-- | Build a game with an initial deck
buildGame :: [Card] -> Sealed M Actions
buildGame initialDeck = seal $ do
  outPort <- addStateless $ \e -> lift (tell [e])

  ports <- addShared (GameState initialDeck [] [] 0)
    (onDraw outPort -: onPlay outPort -: onEndTurn outPort -: Nil)

  let (drawP :* playP :* endP :* Nil) = ports
  pure $ Actions drawP playP endP

onDraw :: Port s GameEvent -> Handler' s M GameState Draw
onDraw out (Draw n) st
  | null (deck st) = send (Error "Deck empty") out >> pure st
  | otherwise = do
      let (drawn, remaining) = splitAt n (deck st)
      send (Drew drawn) out
      pure st { deck = remaining, hand = hand st ++ drawn }

onPlay :: Port s GameEvent -> Handler' s M GameState Play
onPlay out (Play name) st =
  case break ((== name) . cardName) (hand st) of
    (_, []) -> send (Error $ "No card: " ++ name) out >> pure st
    (before, c:after) -> do
      let newScore = score st + cardValue c
      send (Played c newScore) out
      pure st
        { hand = before ++ after
        , discard = c : discard st
        , score = newScore
        }

onEndTurn :: Port s GameEvent -> Handler' s M GameState EndTurn
onEndTurn out EndTurn st = do
  send (TurnEnded (score st)) out
  pure st { deck = discard st ++ hand st ++ deck st, hand = [], discard = [] }

--------------------------------------------------------------------------------
-- Tests
--------------------------------------------------------------------------------

testDeck :: [Card]
testDeck = [Card "Fire" 3, Card "Ice" 2, Card "Lightning" 5, Card "Earth" 1]

testBasicGame :: [GameEvent]
testBasicGame = runIdentity $ execWriterT $
  withSealed (buildGame testDeck) $ \a -> do
    emit (Draw 2) (drawPort a)
    emit (Play "Fire") (playPort a)
    emit (Play "Ice") (playPort a)
    emit EndTurn (endTurnPort a)

{-
>>> testBasicGame
[Drew [Card {cardName = "Fire", cardValue = 3},Card {cardName = "Ice", cardValue = 2}],Played (Card {cardName = "Fire", cardValue = 3}) 3,Played (Card {cardName = "Ice", cardValue = 2}) 5,TurnEnded 5]
-}

testErrors :: [GameEvent]
testErrors = runIdentity $ execWriterT $
  withSealed (buildGame [Card "Solo" 1]) $ \a -> do
    emit (Play "Ghost") (playPort a)  -- card not in hand
    emit (Draw 1) (drawPort a)
    emit (Draw 1) (drawPort a)        -- deck now empty

{-
>>> testErrors
[Error "No card: Ghost",Drew [Card {cardName = "Solo", cardValue = 1}],Error "Deck empty"]
-}
