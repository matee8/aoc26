module Main (main) where

import Control.Exception (evaluate)
import Data.ByteString (ByteString)
import qualified Data.ByteString
import qualified Day01
import qualified Day02
import qualified Day03
import qualified Day04
import qualified Day05
import qualified Day08
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (die)

main :: IO ()
main = do
  args <- getArgs
  case args of
    ["8", "--benchmark"] -> benchmark id Day08.part1 Day08.part2
    ["8", "2"] -> run "Day 8 Part 2" Data.ByteString.getContents Day08.part2 id
    ["8", "1"] -> run "Day 8 Part 1" Data.ByteString.getContents Day08.part1 id
    ["5", "2"] -> run "Day 5 Part 2" Data.ByteString.getContents Day05.part2 show
    ["5", "1"] -> run "Day 5 Part 1" Data.ByteString.getContents Day05.part1 show
    ["4", "--benchmark"] -> benchmark show Day04.part1 Day04.part2
    ["4", "2"] -> run "Day 4 Part 2" Data.ByteString.getContents Day04.part2 show
    ["4", "1"] -> run "Day 4 Part 1" Data.ByteString.getContents Day04.part1 show
    ["3", "--benchmark"] -> benchmark show Day03.part1 Day03.part2
    ["3", "2"] -> run "Day 3 Part 2" Data.ByteString.getContents Day03.part2 show
    ["3", "1"] -> run "Day 3 Part 1" Data.ByteString.getContents Day03.part1 show
    ["2", "2"] -> run "Day 2 Part 2" Data.ByteString.getContents Day02.part2 show
    ["2", "1"] -> run "Day 2 Part 1" Data.ByteString.getContents Day02.part1 show
    ["1", "2"] -> run "Day 1 Part 2" getContents Day01.part2 show
    ["1", "1"] -> run "Day 1 Part 1" getContents Day01.part1 show
    _ -> die "Usage: aoc26 <day> <part>"

run :: String -> IO a -> (a -> Maybe b) -> (b -> String) -> IO ()
run label reader solver formatter = do
  input <- reader
  case solver input of
    Just answer -> putStrLn $ label ++ " output: " ++ formatter answer
    Nothing -> die "Invalid input."

benchmark :: (a -> String) -> (ByteString -> Maybe a) -> (ByteString -> Maybe a) -> IO ()
benchmark formatter part1 part2 = do
  input <- Data.ByteString.getContents
  start <- getMonotonicTimeNSec
  p1 <- maybe (die "Invalid input.") evaluate (part1 input)
  let text1 = formatter p1
  _ <- evaluate (foldr seq () text1)
  middle <- getMonotonicTimeNSec
  p2 <- maybe (die "Invalid input.") evaluate (part2 input)
  let text2 = formatter p2
  _ <- evaluate (foldr seq () text2)
  end <- getMonotonicTimeNSec

  putStrLn $ "p1: " ++ text1
  putStrLn $ "p2: " ++ text2
  putStrLn $ "p1_ns: " ++ show (middle - start)
  putStrLn $ "p2_ns: " ++ show (end - middle)
  putStrLn $ "solve_ns: " ++ show (end - start)
