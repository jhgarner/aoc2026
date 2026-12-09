{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE OverloadedRecordDot #-}

module Day7 where

import Control.Applicative
import Control.Monad
import Control.Monad.Logic
import Data.Array
import Data.Maybe
import Data.Semigroup
import Data.Set
import Data.Text (Text, pack, unpack)

-- import Debug.Trace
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

newtype Term = Term {factor :: Rational}
  deriving (Show, Num)
  deriving (Semigroup, Monoid) via Sum Term

data Equation = Equation {terms :: Map Text (Term, Set Text), const :: Rational}
  deriving (Show)

addingTerm :: Equation -> Text -> Term -> Equation
addingTerm eq name term = eq{terms = eq.terms <> mapOf name (term, mempty)}

rewrite :: Equation -> Text -> Term -> Equation
rewrite eq name term = eq{terms = eq.terms <> mapOf name (term, mempty)}

part2 :: [Instr] -> (Int, Int)
part2 instrs = observe do
  (name, x, y) <- locations mempty "X"
  traceShowM ("Trying", name)
  pure (x, y)
 where
  locations :: Set Text -> Text -> Logic (Text, Int, Int)
  locations visited name = do
    if name `member` visited then traceShowM ("Looped on", name, visited) else pure ()
    guard $ not $ name `member` visited
    let visited' = name `insert` visited
    exactLocations name <|> offsets visited' name <|> betweens visited' name
  exactLocations :: Text -> Logic (Text, Int, Int)
  exactLocations target = asum $ flip mapMaybe instrs \case
    At name x y | name == target -> Just do
      traceShowM ("Exact", target)
      pure (name, x, y)
    _ -> Nothing

  offsets :: Set Text -> Text -> Logic (Text, Int, Int)
  offsets visited target = do
    asum $ flip mapMaybe instrs \case
      Offset name dx dy from
        | target == name -> Just do
            traceShowM ("Trying Offset name", name, from)
            (_, x, y) <- locations visited from
            traceShowM ("Complete Offset name", name, from)
            pure (name, x + dx, y + dy)
        | target == from -> Just do
            traceShowM ("Trying Offset from", name, from)
            (_, x, y) <- locations visited name
            traceShowM ("Complete Offset from", name, from)
            pure (from, x - dx, y - dy)
      _ -> Nothing

  betweens :: Set Text -> Text -> Logic (Text, Int, Int)
  betweens visited target = do
    asum $ flip mapMaybe instrs \case
      Between name from to
        | to == target && from == to -> Just do
            traceShowM ("Trying Between weird to", name, from, to)
            (_, ax, ay) <- locations visited name
            traceShowM ("Completed Between weird to", name, from, to)
            pure (name, ax, ay)
        | from == target && from == to -> Just do
            traceShowM ("Trying Between weird from", name, from, to)
            (_, ax, ay) <- locations visited name
            traceShowM ("Completing Between weird from", name, from, to)
            pure (name, ax, ay)
        | name == target && name == to -> Just do
            traceShowM ("Trying Between weird name", name, from, to)
            (_, ax, ay) <- locations visited from
            traceShowM ("Completing Between weird name", name, from, to)
            pure (name, ax, ay)
        | name == target && name == from -> Just do
            traceShowM ("Trying Between weird name", name, from, to)
            (_, ax, ay) <- locations visited to
            traceShowM ("Completing Between weird name", name, from, to)
            pure (name, ax, ay)
        | from == target && from == to -> Just do
            traceShowM ("Trying Between weird from", name, from, to)
            (_, ax, ay) <- locations visited name
            traceShowM ("Completing Between weird from", name, from, to)
            pure (name, ax, ay)
        | from == target && from == name -> Just do
            traceShowM ("Trying Between weird from", name, from, to)
            (_, ax, ay) <- locations visited to
            traceShowM ("Completing Between weird from", name, from, to)
            pure (name, ax, ay)
        | to == target && to == from -> Just do
            traceShowM ("Trying Between weird to", name, from, to)
            (_, ax, ay) <- locations visited name
            traceShowM ("Completing Between weird to", name, from, to)
            pure (name, ax, ay)
        | to == target && to == name -> Just do
            traceShowM ("Trying Between weird to", name, from, to)
            (_, ax, ay) <- locations visited from
            traceShowM ("Completing Between weird to", name, from, to)
            pure (name, ax, ay)
        | name == target ->
            Just $
              asum
                [ do
                    traceShowM ("Trying Between name", name, from, to)
                    (_, ax, ay) <- locations visited from
                    (_, bx, by) <- locations visited to
                    traceShowM ("Complete Between name", name, from, to)
                    pure (name, (ax + bx) `div` 2, (ay + by) `div` 2)
                , do
                    let same = flip mapMaybe instrs \case
                          Between name' from' to'
                            | to' == to && from == from' && name /= name' -> Just name'
                          _ -> Nothing
                    traceShowM ("Trying Between name skip", name, from, to)
                    (_, ax, ay) <- asum $ locations visited <$> same
                    traceShowM ("Complete Between name skip", name, from, to)
                    pure (name, ax, ay)
                ]
        | from == target ->
            Just $
              asum
                [ do
                    traceShowM ("Trying Between from", name, from, to)
                    (_, ax, ay) <- locations visited name
                    (_, bx, by) <- locations visited to
                    traceShowM ("Complete Between from", name, from, to)
                    pure (name, ax * 2 - bx, ay * 2 - by)
                , do
                    let same = flip mapMaybe instrs \case
                          Between name' from' to'
                            | name' == name && to == to' && from /= from' -> Just from'
                          _ -> Nothing
                    traceShowM ("Trying Between from skip", name, from, to)
                    (_, ax, ay) <- asum $ locations visited <$> same
                    traceShowM ("Complete Between from skip", name, from, to)
                    pure (name, ax, ay)
                ]
        | to == target ->
            Just $
              asum
                [ do
                    traceShowM ("Trying Between to", name, from, to)
                    (_, ax, ay) <- locations visited name
                    (_, bx, by) <- locations visited from
                    traceShowM ("Complete Between to", name, from, to)
                    pure (name, ax * 2 - bx, ay * 2 - by)
                , do
                    let same = flip mapMaybe instrs \case
                          Between name' from' to'
                            | name' == name && from == from' && to /= to' -> Just to'
                          _ -> Nothing
                    traceShowM ("Trying Between to skip", name, from, to)
                    (_, ax, ay) <- asum $ locations visited <$> same
                    traceShowM ("Complete Between to skip", name, from, to)
                    pure (name, ax, ay)
                ]
      _ -> Nothing
