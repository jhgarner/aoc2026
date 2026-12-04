module Day4 where

import Control.Applicative
import Control.Monad
import Data.Align (salign)
import Data.Foldable
import Data.Functor
import Data.List.Split (chunksOf)
import Data.Maybe
import Parser

data Bar = R | O | Y | G | B | V
  deriving (Enum, Bounded, Eq, Show, Ord)

barParser :: Parser Instruction
barParser = asum ["?" $> Any, Print <$> asum ["r" $> R, "o" $> O, "y" $> Y, "g" $> G, "b" $> B, "v" $> V]]

parser :: Parser [[Instruction]]
parser = linesOf $ many barParser

part1 :: [[Instruction]] -> Int
part1 = sum . fmap findCombo

instruct :: [Maybe Bar] -> [Instruction]
instruct = fmap $ maybe Any Print

findCombo :: [Instruction] -> Int
findCombo is =
  length
    $ fromJust
    $ find (not . any (== Invalid))
    $ [foldr1 salign $ chunksOf s is | s <- [1 .. length is]]

data Instruction = Print Bar | Any | Invalid
  deriving (Show, Eq)

instance Semigroup Instruction where
  Any <> rhs = rhs
  lhs <> Any = lhs
  lhs <> rhs
    | lhs == rhs = lhs
    | otherwise = Invalid

instance Monoid Instruction where
  mempty = Any

part2 :: [[Instruction]] -> Int
part2 = findCombo . join
