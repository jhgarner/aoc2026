{-# LANGUAGE DuplicateRecordFields #-}

module Day3 where

import Control.Applicative
import Data.Foldable
import Data.Functor
import Data.Maybe
import Data.Monoid
import Grid
import Parser

data Cell = Empty | Tree
  deriving (Enum, Bounded, Show, Eq)

cell :: Parser Cell
cell = asum ["." $> Empty, "#" $> Tree]

parser :: Parser [[Cell]]
parser = linesOf $ many cell

part1 :: [[Cell]] -> Int
part1 = getSum . squares . gridOf

data Search a = Search {at :: a, points :: [[a]]}

instance Window Search Grid where
  sliceOf (x, y) def grid =
    Search (fromMaybe def $ at (0, 0))
      $ takeWhileJust
      $ fmap sequence
      $ [[at (i, 0), at (i, i), at (0, i)] | i <- [1 ..]]
   where
    at (dx, dy) = grid `getAt` (x + dx, y + dy)
    takeWhileJust :: [Maybe a] -> [a]
    takeWhileJust = foldr (maybe (const []) (:)) []

squaresFromPoint :: Search Cell -> Sum Int
squaresFromPoint Search{at = Tree, ..} = foldMap (\p -> Sum if all (== Tree) p then 1 else 0) points
squaresFromPoint _ = mempty

squares :: Grid Cell -> Sum Int
squares = fold . stencil squaresFromPoint Empty

part2 :: [[Cell]] -> Int
part2 = getSum . squares2 . gridOf

data SearchR a = SearchR {at :: a, points :: [[a]]}

instance Window SearchR Grid where
  sliceOf (x, y) def grid =
    SearchR (fromMaybe def $ at (0, 0))
      $ mapMaybe sequence
      $ [[at (i - r, r), at (i - 2 * r, i), at (-r, i - r)] | i <- [1 .. width grid], r <- [0 .. (i - 1)]]
   where
    at (dx, dy) = grid `getAt` (x + dx, y + dy)

squares2 :: Grid Cell -> Sum Int
squares2 = fold . stencil squaresFromPoint2 Empty

squaresFromPoint2 :: SearchR Cell -> Sum Int
squaresFromPoint2 SearchR{at = Tree, ..} = foldMap (\p -> Sum if all (== Tree) p then 1 else 0) points
squaresFromPoint2 _ = mempty
