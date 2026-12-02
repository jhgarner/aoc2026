module Day2 where

import Control.Applicative
import Control.Monad
import Control.Monad.Loops
import Data.Functor
import Data.Maybe
import Data.Monoid
import Effectful
import Effectful.State.Static.Local
import Map
import Parser

data Waypoint = R | O | Y | G | B | V
  deriving (Enum, Bounded, Eq, Show, Ord)

waypointParser :: Parser Waypoint
waypointParser = asum ["r" $> R, "o" $> O, "y" $> Y, "g" $> G, "b" $> B, "v" $> V]

parser :: Parser [Waypoint]
parser = lineOf $ waypointParser `untilM` eof

-- There's probably a better solution that doesn't need the lists or to
-- actually run the robot program, but I'm tired so we're doing it the obvious
-- way by just running the robot program.

part1 :: [Waypoint] -> Int
part1 stops = fst $ head $ runPureEff $ execState trail do
  forM_ stops step

type Step = (Int, Waypoint)

step :: (State [Step] :> es) => Waypoint -> Eff es ()
step to = modify @[Step] $ dropWhile (\(_, at) -> at /= to) . tail

trail :: [Step]
trail = [0 ..] `zip` cycle [R .. V]

type Stops = Map Waypoint Int

part2 :: [Waypoint] -> Int
part2 points = fst $ head $ runPureEff $ evalState (countWaypoints points) $ execState trail do
  longestStep `untilM_` (gets @Stops sum <&> (== 0))

countWaypoints :: [Waypoint] -> Stops
countWaypoints = fmap getSum . foldMap (\w -> mapOf w (Sum 1))

longestStep :: (State [Step] :> es, State Stops :> es) => Eff es ()
longestStep = do
  (_, at) <- gets @[Step] head
  available <- get @Stops
  let toTry = dropWhile (/= at) $ cycle $ reverse [R .. V]
  let nextAvailable = head $ take 6 $ dropWhile (\point -> fromMaybe 0 (valOf available point) <= 0) toTry
  step nextAvailable
  modify @Stops $ update (pred) nextAvailable
