module Day01 (part1) where

import Data.Int (Int16)
import Text.Read (readMaybe)

part1 :: String -> Integer
part1 _ = 1

parse :: String -> Maybe [Int16]
parse inputs = traverse parseLine (lines inputs)

parseLine :: String -> Maybe Int16
parseLine line = case (readMaybe line :: Maybe Integer) of
  Just number
    | number >= 100 && number <= 999 -> Just $ fromIntegral number
  _ -> Nothing
