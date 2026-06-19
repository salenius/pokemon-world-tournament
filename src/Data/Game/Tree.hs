{-# LANGUAGE DeriveFunctor, ViewPatterns, GeneralizedNewtypeDeriving #-}

module Data.Game.Tree where

import Numeric.Probability.Distribution 
import Data.Bifunctor
import Data.Function
import Data.Map hiding (foldr)
import qualified Data.Set as Set
import Data.Functor.Compose
import Control.Monad
import Data.List (permutations)
import Prelude hiding (null, lookup)

type Probability = Rational
type Dist a = T Probability a
type Player = String
type Reward = Double


expectedValue :: Dist Double -> Double
expectedValue = fromRational . expected . fmap toRational

newtype TreeF a s b = TreeF (Compose ((,) s) 
    (Compose (Map (Map Player a)) (T Probability)) b) deriving (Functor,Show,Eq)

instance Bifunctor (TreeF a) where
  bimap f g (tuple -> (s,a)) = g <$> TreeF (Compose (f s, Compose a))

currentState :: TreeF a s b -> s
currentState (tuple -> (s,_)) = s

actionsAvailable :: (Ord a) => TreeF a s b -> Player -> [a]
actionsAvailable (tuple -> (_,a)) plr = Set.elems . Set.fromList $ do
  prof <- keys a
  (p, mv) <- toList prof
  guard $ p == plr
  return mv

players :: TreeF a s b -> [Player]
players (tuple -> (_,a)) = Set.elems . Set.fromList $ do
  prof <- keys a
  (p, _) <- toList prof
  return p

path :: (Ord a) => TreeF a s b -> [(Player, a)] -> Maybe (Dist b)
path (tuple -> (_,a)) prof = lookup (fromList prof) a


treeF :: (Ord a) =>
  (s -> Player -> [a]) 
  -> (s -> (Player -> a) -> Dist b)
  -> (s -> Bool) 
  -> (s -> [Player])
  -> s
  -> TreeF a s b
treeF actions transit isOver plrs st = TreeF (Compose (st, Compose b))
  where
    mapAsFunc (k,v) f kv = if k == kv then v else f kv
    a = if isOver st then [] else fmap fromList . permutations $ do
      plr <- plrs st
      acts <- actions st plr
      return (plr, acts)
    b = fromList $ do
      mp <- a
      let m1 = foldr mapAsFunc (const undefined) . toList $ mp
      let d = transit st m1
      return (mp, d)

tuple :: TreeF a s b -> (s, Map (Map Player a) (Dist b))
tuple (TreeF (Compose (s, Compose a))) = (s,a)
