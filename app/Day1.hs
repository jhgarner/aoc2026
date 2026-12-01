module Day1 where

import Data.Foldable
import Data.Functor.Classes
import Data.Functor.Identity
import Data.List (sortOn)
import Data.Monoid
import Data.Ord
import Data.Semigroup
import Map
import Parser

-- Parts 1 and 2 are the same except that we flip the ordering of numbers for
-- part 2. Part 1 uses `Identity` to keep the numbers in their normal order
-- while part 2 uses `Down` so that they sort themselves in reverse.

parser :: Parser [Int]
parser = linesOf int

part1 :: [Int] -> Int
part1 = part Identity

part2 :: [Int] -> Int
part2 = part Down

part :: (Ord1 f) => (forall a. a -> f a) -> [Int] -> Int
part wrap =
  product
    . fmap (\(Arg _ v) -> v)
    . foldMapWithKey (\k v -> topThreeOf $ Arg (wrap v) k)
    . foldMap (\i -> mapOf i $ Sum @Int 1)

data TopThree a = TopThree (Maybe a) (Maybe a) (Maybe a)
  deriving (Functor, Foldable)

topThreeOf :: a -> TopThree a
topThreeOf a = TopThree (Just a) Nothing Nothing

instance (Ord a) => Semigroup (TopThree a) where
  lhs <> rhs = case take 3 $ sortOn Down $ toList lhs <> toList rhs of
    a : b : c : _ -> TopThree (Just a) (Just b) (Just c)
    [a, b] -> TopThree (Just a) (Just b) Nothing
    [a] -> TopThree (Just a) Nothing Nothing
    [] -> TopThree Nothing Nothing Nothing

instance (Ord a) => Monoid (TopThree a) where
  mempty = TopThree Nothing Nothing Nothing
