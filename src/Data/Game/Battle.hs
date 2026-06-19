module Data.Game.Battle where

import Data.Functor.Foldable
import Data.Game.Tree
import Numeric.Probability.Distribution 
import qualified Numeric.Probability.Distribution as NPD 
import Data.Maybe


type NashEq s a = s -> Player -> [a] -> Input -> Dist a

type Value s = s -> Player -> Reward

type Game s a = Value s -> NashEq s a

type Battle a s = NashEq s a -> Endgame

type Endgame = Input -> Dist Output

type Rules s a = (s -> (Player -> a) -> Dist s, s -> Player -> [a], s -> Bool)

type Input = Output
type Output = [String]

battle :: (Ord a, Show s) => Rules s a -> ([Player] -> s) -> [Player] -> Battle a s
battle (transit, actions, isOver) st plrs = \ne -> hylo (play ne) buildTree . st $ plrs 
    where
        play eq tr inpt = do
            let (i, inpt') = (head inpt, tail inpt)
            -- moves chosen randomly according to the policy function / Nash Equilibrium
            ac <- mapM (\p -> eq (currentState tr) p (actionsAvailable tr p) (pure i) 
                                >>= (\a -> return (p, a))) 
                    . players $ tr
            -- derive the next state randomly via the strategy profile
            out <- fromJust . path tr $ ac 
            -- play the rest of the game, where randomness plays again part
            o <- out inpt'
            -- append the result of the continuation of the game to the current game
            return $ [show (currentState tr)] <> o
        buildTree = treeF actions transit isOver (const plrs)

infoSet :: (s -> s') -> Battle a s -> Battle a s'
infoSet f btl ne = btl (ne . f)

interactive :: (Read a) => Player -> Battle a s -> Battle a s
interactive plr btl ne =
  btl (\s p as inpt -> if p == plr then pure (read . head $ inpt) else ne s p as inpt)

certain :: (Eq a) => Player -> (s -> Bool) -> a -> Battle a s -> Battle a s
certain plr conds mv btl ne =
  btl (\s p as inpt -> if p == plr && conds s && mv `elem` as then pure mv else ne s p as inpt) 

ruledOut :: (Eq a) => Player -> (s -> Bool) -> a -> Battle a s -> Battle a s
ruledOut plr conds mv btl ne =
  btl (\s p as inpt -> if p == plr && conds s then f mv $ ne s p as inpt else ne s p as inpt) 
  where
    f m = NPD.filter (== m)

-- TODO: Model this through solving the fixed point of the best response function
endgame :: Battle a s -> Endgame
endgame btl = btl nashEq
  where
    nashEq _ _ acs _ = uniform acs
