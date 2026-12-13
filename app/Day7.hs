module Day7 where

import Data.Array
import Data.Maybe
import Data.Semigroup
import Data.Set hiding (foldl')
import Data.Text (Text)
import Map
import Numeric.LinearAlgebra hiding (fromList, toList, (!))
import Parser
import Prelude hiding ((*>), (<*))

data Instr = At Text Int Int | Between Text Text Text | Offset Text Int Int Text
  deriving (Show)

getName :: Instr -> Text
getName (At name _ _) = name
getName (Between name _ _) = name
getName (Offset name _ _ _) = name

parser :: Parser [Instr]
parser =
  linesOf $
    asum
      [ At <$> upTo " " <*> "is at " *> int <*> "," *> int
      , Between <$> upTo " " <*> "is between " *> upTo " " <*> "and " *> takeRest
      , Offset <$> upTo " " <*> "is " *> int <*> "," *> int <*> " from " *> takeRest
      ]

nameMapping :: [Instr] -> Map Text (First Int)
nameMapping = foldMap (\(i, instr) -> mapOf (getName instr) $ First i) . zip [0 ..]

part1 :: [Instr] -> (Int, Int)
part1 instrs = get "SHOVEL"
 where
  mapping = getFirst <$> nameMapping instrs

  get name = arr ! fromJust (mapping `valOf` name)

  arr :: Array Int (Int, Int)
  arr = listArray (0, length instrs) $ fmap build instrs

  build :: Instr -> (Int, Int)
  build (At _ x y) = (x, y)
  build (Between _ from to) = do
    let (xFrom, yFrom) = get from
    let (xTo, yTo) = get to
    ((xFrom + xTo) `div` 2, (yFrom + yTo) `div` 2)
  build (Offset _ dx dy from) = do
    let (xFrom, yFrom) = get from
    ((xFrom + dx), (yFrom + dy))

part2 :: [Instr] -> (Int, Int)
part2 instrs = (solve \x _ -> x, solve \_ y -> y)
 where
  solve :: (Int -> Int -> Int) -> Int
  solve dim = round $ answer `atIndex` at "X"
   where
    answer = eqs <\> bs
    bs = vector $ fmap toB instrs
    toB :: Instr -> Double
    toB (At _ x y) = fromIntegral $ dim x y
    toB (Offset _ x y _) = fromIntegral $ dim x y
    toB (Between _ _ _) = 0

  eqs = fromRows $ fmap toRow instrs

  toRow :: Instr -> Vector Double
  toRow (At name _ _) = rowOf [(1, name)]
  toRow (Offset name _ _ from) = rowOf [(1, name), (-1, from)]
  toRow (Between name from to) = rowOf [(-2, name), (1, from), (1, to)]

  rowOf :: [(Double, Text)] -> Vector Double
  rowOf vars = assoc numCols 0 [(at var, f) | (f, var) <- vars]

  at name = fromJust $ mapping `valOf` name

  mapping :: Map Text Int
  mapping = fmap getOnly namesMap
   where
    namesMap = foldMap (\(i, name) -> mapOf name $ Only i) $ zip [0 ..] $ toList namesSet
    namesSet = fromList $ instrs >>= namesIn
    namesIn (At name _ _) = [name]
    namesIn (Offset name _ _ from) = [name, from]
    namesIn (Between name from to) = [name, from, to]

  numCols = length mapping
