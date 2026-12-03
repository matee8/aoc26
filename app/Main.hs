module Main (main) where

import qualified Data.ByteString
import qualified Day01
import qualified Day02
import qualified Day03
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["3", "2"] -> run "Day 3 Part 2" Data.ByteString.getContents Day03.part2
    ["3", "1"] -> run "Day 3 Part 1" Data.ByteString.getContents Day03.part1
    ["2", "2"] -> run "Day 2 Part 2" Data.ByteString.getContents Day02.part2
    ["2", "1"] -> run "Day 2 Part 1" Data.ByteString.getContents Day02.part1
    ["1", "2"] -> run "Day 1 Part 2" getContents Day01.part2
    ["1", "1"] -> run "Day 1 Part 1" getContents Day01.part1
    _ -> die "Usage: aoc26 <day> <part>"
  where
    run :: String -> IO a -> (a -> Maybe Integer) -> IO ()
    run label reader solver = do
      input <- reader
      case solver input of
        Just number -> putStrLn $ label ++ " output: " ++ show number
        Nothing -> die "Invalid input."
