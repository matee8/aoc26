module Main (main) where

import qualified Day01 (part1, part2)
import qualified Day02 (part1)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["2", "1"] -> run "Day 2 Part 1" Day2.part1
    ["1", "2"] -> run "Day 1 Part 2" Day1.part2
    ["1", "1"] -> run "Day 1 Part 1" Day1.part1
    _ -> die "Usage: aoc26 <day> <part>"
  where
    run :: String -> (String -> Maybe Integer) -> IO ()
    run label solver = do
        input <- getContents
        case solver input of
          Just number -> putStrLn $ label ++ " output: " ++ show number
          Nothing -> die "Invalid input."
