{-# LANGUAGE Strict #-}

module Day6 where

import Algorithm.Search (dijkstra)
import Control.Monad.Trans.State.Strict
import Data.Foldable
import Data.Functor.Identity
import Data.Maybe
import Data.Sequence (Seq)
import Data.Sequence qualified as Se
import Data.Set (Set)
import Data.Set qualified as S
import Map
import Parser
import Prelude hiding ((*>), (<*))

data Light = Light Int [Int]

parser :: Parser [Light]
parser = linesOf $ Light <$> int <*> "-" *> (int `sepBy` ",")

-- This is really bad and the code is really gross.

part1 :: [Light] -> Int
part1 = bfs . foldMap lightToMap

data Corner = NW | NE | SW | SE
  deriving (Show, Eq, Ord, Enum, Bounded)

type Visited = Map Int (Set Corner)

shouldVisit :: Visited -> Corner -> Int -> Bool
shouldVisit visited corner i = maybe True (not . S.member corner) $ visited `valOf` i

corners :: Map Int (Set Int) -> [Int]
corners = foldMapWithKey (\k s -> if length s == 2 then [k] else [])

bfs :: Map Int (Set Int) -> Int
bfs g = runIdentity $ evalStateT visit $ (Se.fromList starts, mempty)
 where
  starts = zip [NW ..] $ corners g
  visit :: StateT (Seq (Corner, Int), Map Int (Set Corner)) Identity Int
  visit = do
    (corner, i) <-
      gets fst >>= \case
        a Se.:<| _ -> pure a
    let others = fromMaybe mempty $ g `valOf` i
    modify'
      ( \(_ Se.:<| q, v) ->
          ( q <> if shouldVisit v corner i then Se.fromList (zip (repeat corner) $ S.toList (others)) else mempty
          , v <> mapOf i (S.singleton corner)
          )
      )
    (_, v) <- get
    if v `valOf` i == Just (S.fromList [NW, NE, SW, SE])
      then pure i
      else visit

lightToMap :: Light -> Map Int (Set Int)
lightToMap (Light this others) = mapOf this (S.fromList others) <> foldMap (\other -> mapOf other $ S.singleton this) others

-- I partially did part 2 by hand. I found the corners, used dijkstra's to
-- figure out which were diagonal. Then I used dijkstra's again to draw lines
-- between the edges and put those into a table. Then I rearranged the corners
-- until the coordinates in the table were pointing in the same directions as
-- the puzzle.

part2 :: [Light] -> [(Int, Int, Int)]
part2 lights = do
  let table = edges (foldMap lightToMap lights) mempty 1502 999
  let grid = do
        (y :: Int, row) <- zip [0 ..] table
        (x :: Int, i) <- zip [0 ..] row
        pure (x, y, i)
  let Just got = find (\(_, _, i) -> i == 1) grid
  let Just got2 = find (\(_, _, i) -> i == 2) grid
  let Just got3 = find (\(_, _, i) -> i == 3) grid
  let Just got2026 = find (\(_, _, i) -> i == 2026) grid
  [got, got2, got3, got2026]

realCorners :: [Int]
realCorners = [400, 999, 1321, 1502]

dists :: Map Int (Set Int) -> [Int]
dists g = fmap fst $ fmap fromJust pathing
 where
  pathing =
    dijkstra @Set @Int
      (\i -> fromMaybe mempty $ g `valOf` i)
      (\_ _ -> 1)
      (== 999)
      <$> realCorners

edges :: Map Int (Set Int) -> Set Int -> Int -> Int -> [[Int]]
edges g _ 400 1321 = [shortestPath 400 1321 g]
edges g _ 1321 400 = [shortestPath 1321 400 g]
edges g covered from to = do
  let (notFrom : path) = shortestPath from to g
  let notTo = last $ init path
  let nextFroms = S.toList $ fromJust $ g `valOf` from
  let nextTos = S.toList $ fromJust $ g `valOf` to
  let [nextFrom] = filter (\i -> not (i `S.member` covered) && i /= notFrom && i /= notTo) nextFroms
  let [nextTo] = filter (\i -> not (i `S.member` covered) && i /= notFrom && i /= notTo) nextTos
  (from : shortestPath from to g) : edges g (covered <> S.singleton from <> S.singleton to) nextFrom nextTo

shortestPath :: Int -> Int -> Map Int (Set Int) -> [Int]
shortestPath from to g = snd $ fromJust pathing
 where
  pathing =
    dijkstra @Set @Int
      (\i -> fromMaybe mempty $ g `valOf` i)
      (\_ _ -> 1)
      (== to)
      from
