{-# LANGUAGE DeriveFunctor #-}

module Battle.Sorting where

import Data.List (sortBy)
import Data.Functor.Identity (Identity(..))

-- Dist here is temporary for now
-- Original idea was to have User being stochastic (Quick Claw)
-- and after getting random value, it will transformed into
-- deterministic type fort the `sorts` function

--newtype Dist a = Dist [(Double, a)] deriving (Functor) 
type Dist a = Double -> a

data Choice a b = 
  UsingMove (User a) (Move b) [Target a]
  | Switching (User a)
  | UsingItem (User a)
  deriving (Eq,Ord,Show)

data User a = User {
  heldItem :: (Bool, Double)
  , speed :: Double
  , userId :: a
} deriving (Eq,Ord,Show)

newtype Target a = Target {
  targetId :: a
} deriving (Eq,Ord,Show)

data Move b = Move {
  isPursuit :: Bool
  , priority :: Int
  , moveId :: b
} deriving (Eq,Ord,Show)

data Cache a b = Cache {
  pursuits :: [Choice a b]
  , switches :: [Choice a b]
  , items :: [Choice a b]
  , moves :: [Choice a b]
}

sorts :: (Eq a, Eq b) => [Choice a b] -> [Choice a b]
sorts [] = []
sorts (ch:chs) = go (Cache [] [] [] []) (ch:chs)
  where
    go :: (Eq a, Eq b) => Cache a b -> [Choice a b] -> [Choice a b]
    go g [] = folds g
    go g (x:xs) = case x of
      UsingMove _ (Move True _ _) [t] -> if targetId t `elem` foldr (\y l -> case y of
        Switching (User _ _ j) -> j : l
        _ -> l) [] (switches g <> xs)
        then go (g { pursuits = x : pursuits g }) xs
        else go (g { moves = x : moves g }) xs
      UsingMove _ _ _ -> go (g { moves = x : moves g }) xs
      Switching _ -> go (g { switches = x : switches g }) xs
      UsingItem _ -> go (g { items = x : items g }) xs
    folds (Cache a b c d) = interleavePursuit (sortBy sortChoices a) $ sortBy sortChoices (b <> c <> d)
    interleavePursuit [] r = r
    interleavePursuit (a:as) r = temp [] a as r
    temp r _ [] [] = r
    temp r _ (a:as) [] = temp [] a as (reverse r)
    temp r m@(UsingMove _ _ [t]) a (Switching u:ss) = if targetId t == userId u 
      then case a of 
        [] -> reverse r <> (m : Switching u : ss) 
        (b:bs) -> temp [] b bs $ reverse r <> (m : Switching u : ss)  
      else temp (Switching u : r) m a ss
    temp r a b (u:us) = temp (u : r) a b us
    sortChoices (Switching _) (UsingMove _ _ _) = LT
    sortChoices (UsingMove _ _ _) (Switching _) = GT
    sortChoices (UsingItem _) (UsingMove _ _ _) = LT
    sortChoices (UsingMove _ _ _) (UsingItem _) = GT
    sortChoices (Switching i) (UsingItem j) = let
      (u,x) = heldItem $ i
      (v,y) = heldItem $ j
      in if u > v then LT
        else if v > u then GT
        else if x * speed i > y * speed j then LT
        else if y * speed j > x * speed i then GT
        else EQ
    sortChoices (UsingItem i) (Switching j) = sortChoices (Switching i) (UsingItem j)
    sortChoices (Switching i) (Switching j) = sortChoices (Switching i) (UsingItem j)
    sortChoices (UsingItem i) (UsingItem j) = sortChoices (Switching i) (UsingItem j)
    sortChoices (UsingMove u m _) (UsingMove v n _) =
      if priority m > priority n then LT
      else if priority n > priority m then GT
      else sortChoices (Switching u) (UsingItem v)




