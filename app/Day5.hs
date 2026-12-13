module Day5 where

import Control.Monad
import Control.Monad.Trans.State.Strict
import Data.Containers.ListUtils (nubOrd)
import Data.Functor
import Data.Functor.Identity
import Data.Set (Set, insert, member)
import Numeric (showOct)
import Parser
import Prelude hiding ((*>), (<*))

data Op = Num Int | Mul Int | Div Int | Swap Int Int | Oct | Bksp
  deriving (Eq, Ord, Show)

parseOp :: Parser Op
parseOp = asum ["oct" $> Oct, "bksp" $> Bksp, Swap <$> int <*> ("->" *> int), fmap Mul ("*" *> int), fmap Div ("/" *> int), fmap Num int]

parser :: Parser [Op]
parser = lineOf $ ("[" *> parseOp <* "]") `sepBy` " "

part1 :: [Op] -> Int
part1 = sum . nubOrd . fmap run . combos

combos :: [Op] -> [[Op]]
combos ops = [[a, b, c] | a <- ops, b <- ops, c <- ops]

run :: [Op] -> Int
run ops = read $ foldl' exec "0" ops

exec :: String -> Op -> String
exec s (Num i) = s <> show i
exec s (Mul i) = show $ read s * i
exec s (Div i) = show $ read s `div` i
exec s (Swap from to) = fmap (\c -> if [c] == show from then head $ show to else c) s
exec s Oct = flip showOct "" $ read @Int s
exec s Bksp = if null $ init s then "0" else init s

part2 :: [Op] -> Int
part2 = run2

run2 :: [Op] -> Int
run2 ops = sum $ nubOrd $ fmap read $ join $ evalState (traverse (execSafely ops "0") ops) mempty

execSafely :: [Op] -> String -> Op -> StateT (Set String) Identity [String]
execSafely ops s op = do
  covered <- get
  let result = exec s op
  if result `member` covered || length result > 4
    then pure []
    else do
      modify $ insert result
      -- Sadly I'm using recursion directly :(
      results <- traverse (execSafely ops result) ops
      pure $ result : join results
