{-# LANGUAGE DeriveFunctor #-}

module Game.Markov where

import Data.Functor.Foldable 
import Data.Fix (Fix())

{-
 A Markov game is a tuple Gamma = (S, N, A, {r_i}, P, gamma, mu)

 where

 S = finite number of states
 N = finite number of players
 A = action set for each player
 r_i = reward function S x A -> [-1,1]
 P = probability transition function S x A -> Delta (S)
 gamma = discount factor [0,1)
 mu = initial state distribution

 each player has policy function pi : S -> Delta (A)

 Pokemon battle has following characteristics which are added on top of
 the basic Markov game model
 - action set is state dependent, eg. S -> A
 - each player has incomplete information about the game state, meaning
   each player has a lens that they observe the state, eg. S -> S'
 - the game tree is not infinite but it has end nodes
 - players have 2d reward functions, (a,b) where a refers to payoff
   at nodes and b at branches, players strictly prefer positive a over 
   positive b, and strictly prefer negative b over negative a
-}

data Game s a s' = Game {
  players :: [Player]
  , actionSet :: Player -> s -> [a]
  , reward :: Player -> s -> a -> Int
  , finalReward :: Player -> s -> Int
  , transition :: s -> (Player -> a) -> Prob s
  , gamma :: Double
  , init :: Prob s
  , state :: StateOf s
  , playerLens :: Player -> s -> s'
}

data GameTreeF s a b =
  IsOver (Player -> Int)
  | Choices (Player -> s) (Player -> [a]) (Player -> a -> Double) Double ((Player -> a) -> Prob b)
  deriving (Functor)

data StateOf s = 
  BattleOver s
  | ChoiceMaking s

type GameTree s a = Fix (GameTreeF s a)

type Prob s = (Seed -> s)

type Player = String

type Seed = Int

-- | Constructs a game tree based on a user specified Markov game. Players have imcomplete
-- information about the state of the game, which is why the state variable in the output
-- is different than the state in Game itself. Game tree can be used for both playing the 
-- game itself or used in calculating AI's next move by simulating game with Monte Carlo
-- methods or a simple minmax algorithm.
gameTree :: Game s a s' -> GameTree s' a
gameTree game = ana gameTreeF game
  where
    gameTreeF g = case state g of
      BattleOver s -> IsOver (\p -> finalReward g p s)
      ChoiceMaking s -> Choices (\p -> playerLens g p s) (\p -> actionSet g p s) (\p -> fromIntegral . reward g p s ) (gamma g) (\pf -> do 
        x <- transition g s pf
        let ov = isOver g x
        return $ if ov then g {state = BattleOver x} else g {state = ChoiceMaking x})

    isOver :: Game s a s' -> s -> Bool
    isOver game s = null 
      . filter ((<) 0 . length) 
      . map (\p -> actionSet game p s) 
      $ players game
