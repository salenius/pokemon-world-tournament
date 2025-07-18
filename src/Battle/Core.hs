{-# LANGUAGE DeriveFunctor, DeriveFoldable #-}

module Battle.Core where

import Game.Markov
import Data.Fix (Fix())
import Data.Functor.Foldable
import Data.Map (Map(), fromList)

type Battle pkmn a e = GameTree (BState pkmn a e) Choice

data BattleTreeF e a =
  SortMoves (Prob a)
  | Execute e !Execution (Prob a)
  | Rechoose e !PokemonId (Choice -> String) [Execution] [(Choice, a)] 
  | EndTurn e (Prob a)
  | Over
  deriving (Functor)

type BattleTree e = Fix (BattleTreeF e)

data Rules pkmn a e = Rules {
  choiceSorting :: BState pkmn a e -> [Execution] -> Prob [Execution]
  , choiceExecution :: Choice -> BState pkmn a e -> Prob e
  , foldrExec :: e -> BState pkmn a e -> BState pkmn a e
  , turnEnding :: BState pkmn a e -> Prob (BState pkmn a e)
  , choicesAvailable :: PokemonId -> BState pkmn a e -> [Choice]
  , drawChoices :: Choice -> String
}

battleTree :: Rules pkmn a e -> BState pkmn a e -> BattleTree e
battleTree rl = ana construct 
  where
    construct (BState _ _ [] _ True _) = Over
    construct s@(BState _ _ [] _ False e) = EndTurn e (turnEnding rl s)
    construct s@(BState _ _ (Rechoosing p : es) _ _ e) = Rechoose e p (drawChoices rl) es $ do
      c <- choicesAvailable rl p s
      return $ (c, s { executions = Choice c : es })
    construct s@(BState _ _ (Choice c : _) True _ e) = Execute e (Choice c) $ do
      ev <- choiceExecution rl c s
      return . (\t -> t { latestEvent = ev }) $ foldrExec rl ev s
    construct s@(BState _ _ (e:es) False _ _) = SortMoves $ do
      ex <- choiceSorting rl s (e:es)
      return $ s { executions = ex }

type Coord = (Integer, Integer)

data BState pkmn a e = BState {
  field :: Field pkmn a
  , reserves :: Reserves pkmn
  , executions :: [Execution]
  , execSorted :: Bool
  , turnEndingCompleted :: Bool
  , latestEvent :: e
}

type Reserves pkmn = Map Trainer (Reserve pkmn)

type Trainer = String

data Reserve pkmn = Reserve {
  party :: [pkmn]
  , itemBag :: [ItemId]
}

type Field pkmn a = Map Coord (Pos pkmn a) 

data Pos pkmn a = Pos {
  occupier :: !(Maybe pkmn)
  , controlledBy :: !Trainer
  , posState :: a
}

class PokemonSym pkmn where
  pokemonId :: pkmn -> PokemonId
  availableMoves :: pkmn -> MoveId

class CanDo a where
  canSwitch :: a -> Bool
  canUseItem :: a -> Bool

newtype PokemonId = PokemonId { unPokemonId :: Int } deriving (Eq,Ord,Show)
newtype MoveId = MoveId { unMoveId :: Int } deriving (Eq,Ord,Show)
newtype ItemId = ItemId { unItemId :: Int } deriving (Eq,Ord,Show)

data Execution =
  Choice Choice
  | Rechoosing !PokemonId

data MoveUse =
  MoveUse !MoveId [Coord]
  deriving (Eq,Ord,Show)

data Choice =
  UsingMove !PokemonId !MoveUse
  | Switching !PokemonId !PokemonId
  | UsingItem !PokemonId !ItemId
  deriving (Eq,Ord,Show)
