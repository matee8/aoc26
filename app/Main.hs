module Main (main) where

import Day01 (part1, part2)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["1", "2"] -> do
      inputs <- getContents
      case part2 inputs of
        Just number -> putStrLn $ "Day 1 Part 2 output: " ++ show number
        Nothing -> die "Invalid input."
    ["1", "1"] -> do
      inputs <- getContents
      case part1 inputs of
        Just number -> putStrLn $ "Day 1 Part 1 output: " ++ show number
        Nothing -> die "Invalid input."
    _ -> die "Usage: aoc26 <day> <part>"
