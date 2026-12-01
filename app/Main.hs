module Main (main) where

import Day01 (part1, part2)
import System.Environment (getArgs)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["1", "2"] -> do
      inputs <- getContents
      putStrLn $ "Day 1 Part 1 output: " ++ show (part2 inputs)
    ["1", "1"] -> do
      inputs <- getContents
      putStrLn $ "Day 1 Part 1 output: " ++ show (part1 inputs)
    [day, part] -> putStrLn $ "Day: " ++ day ++ " Part: " ++ part
    _ -> putStrLn "Usage: aoc26 <day> <part>"
