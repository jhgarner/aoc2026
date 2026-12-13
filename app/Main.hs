module Main where

import Data.Text.IO qualified as TIO
import Day7 (parser, part1, part2)
import Parser (parseText)

main :: IO ()
main = do
  input <- TIO.getContents
  let parsed = parseText parser input
  print $ part1 parsed
  print =<< part2 parsed
