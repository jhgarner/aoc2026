{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Day7 where

import Control.Applicative
import Control.Arrow (first, (***))
import Control.Monad
import Control.Monad.Logic
import Control.Monad.Trans.Class
import Control.Monad.Trans.State.Strict
import Data.Array
import Data.Functor.Identity
import Data.Maybe
import Data.Semigroup
import Data.Set hiding (foldl', toList)
import Data.Text (Text)
import Map
import Parser

traceShowM :: (Applicative m) => a -> m ()
traceShowM _ = pure ()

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
      [ At <$> parseTo " " takeRest <*> ("is at " *> int) <*> ("," *> int)
      , Between <$> parseTo " " takeRest <*> ("is between " *> parseTo " " takeRest) <*> ("and " *> takeRest)
      , Offset <$> parseTo " " takeRest <*> ("is " *> int) <*> ("," *> int) <*> (" from " *> takeRest)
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

data Term = Term Rational Rational
  deriving (Show, Eq, Ord)

instance Semigroup Term where
  Term lx ly <> Term rx ry = Term (lx + rx) (ly + ry)

newtype Factor = Factor Rational
  deriving (Show, Num, Fractional, Eq, Ord)
  deriving (Semigroup) via Sum Rational

mul :: Term -> Factor -> Term
mul (Term x y) (Factor f) = Term (x * f) (y * f)

data Equation = Equation {terms :: Map Text (Factor, Set Text), const :: Term}
  deriving (Show, Ord, Eq)

instance Semigroup Equation where
  lhs <> rhs = Equation (filterVals clean $ lhs.terms <> rhs.terms) (lhs.const <> rhs.const)
   where
    clean :: (Factor, Set Text) -> Bool
    clean (0, _) = False
    clean _ = True

-- addingTerm :: Equation -> Text -> Term -> Equation
-- addingTerm eq name term = eq{terms = eq.terms <> mapOf name (term, mempty)}

addOrigin :: Equation -> Text -> Equation
addOrigin eq name = eq{terms = fmap (<> (0, singleton name)) eq.terms}

withFactor :: Equation -> Factor -> Equation
withFactor eq fact = eq{terms = fmap (\(f, s) -> (f * fact, s)) eq.terms, const = mul eq.const fact}

hasNoLoop :: Equation -> Text -> Equation -> Bool
hasNoLoop eq name to = fromMaybe False do
  (_, alreadyTried) <- eq.terms `valOf` name
  pure $ any (`member` alreadyTried) $ keysOf to.terms

rewrite :: Equation -> Text -> Equation -> Equation
rewrite eq name newEq = do
  eq{terms = (eq.terms `without` name)} <> newEq

fromInstr :: Instr -> Map Text [Equation]
fromInstr (At name x y) = mapOf name [Equation mempty $ Term (fromIntegral x) (fromIntegral y)]
fromInstr (Offset name x y from) =
  mapOf name [Equation (mapOf from (1, mempty)) $ Term (fromIntegral x) (fromIntegral y)]
    <> mapOf from [Equation (mapOf name (1, mempty)) $ Term (-fromIntegral x) (-fromIntegral y)]
fromInstr (Between name from to) =
  mapOf name [Equation (mapOf from (1 / 2, mempty) <> mapOf to (1 / 2, mempty)) $ Term 0 0]
    <> mapOf from [Equation (mapOf name (1 / 2, mempty) <> mapOf to (-1 / 2, mempty)) $ Term 0 0]
    <> mapOf to [Equation (mapOf name (1 / 2, mempty) <> mapOf from (-1 / 2, mempty)) $ Term 0 0]

newtype OrdEquation = OrdEquation Equation
  deriving (Eq, Show)

instance Ord OrdEquation where
  OrdEquation lhs `compare` OrdEquation rhs = length lhs.terms `compare` length rhs.terms

part2 :: [Instr] -> IO (Rational, Rational)
part2 instrs = flip evalStateT (mempty, singleton start) do
  Term x y <- go 1
  pure (x, y)
 where
  start = OrdEquation $ Equation (mapOf "X" (1, mempty)) $ Term 0 0
  perfectRewrites = fromList $ mapMaybe (\case At name _ _ -> Just name; _ -> Nothing) instrs
  rewrites =
    foldMap fromInstr $
      Prelude.filter
        (\case Offset name _ _ _ -> not $ name `member` perfectRewrites; Between name _ _ -> not $ name `member` perfectRewrites; _ -> True)
        instrs

  go :: Integer -> StateT (Set Equation, Set OrdEquation) IO Term
  -- go 0 = fail "Out of fuel"
  go fuel = do
    (visited, q) <- get
    let Just (OrdEquation eq) = lookupMin q
    let nextEqs = fromList $ fmap OrdEquation $ observeAll do
          when (eq `member` visited) do fail "Already checked"
          (name, (factor, alreadyTried)) <- foldMapWithKey (\k v -> pure (k, v)) eq.terms
          Just equivalents <- pure $ rewrites `valOf` name
          to <- asum $ fmap pure equivalents
          -- guard $ not $ any (`member` alreadyTried) $ keysOf to.terms
          pure $ eq{terms = (eq.terms `without` name)} <> addOrigin (withFactor to factor) name
    modify' $ insert eq *** (<> nextEqs)
    if Prelude.null eq.terms
      then pure eq.const
      else go fuel
