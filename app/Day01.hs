module Day01 (part1) where

import Data.Int (Int16)
import Data.List (group, sort, sortOn)
import Data.Ord (Down (..))
import Text.Read (readMaybe)

part1 :: String -> Integer
part1 input = case topThreeByFrequency $ parse input of
  Just [a, b, c] -> product (map fromIntegral [a, b, c])
  _ -> 0

parse :: String -> Maybe [Int16]
parse inputs = traverse parseLine $ lines inputs

parseLine :: String -> Maybe Int16
parseLine line = case (readMaybe line :: Maybe Integer) of
  Just number
    | number >= 10 && number <= 999 -> Just $ fromIntegral number
  _ -> Nothing

topThreeByFrequency :: Maybe [Int16] -> Maybe [Int16]
topThreeByFrequency (Just numbers) = fmap (take 3 . map fst . sortOn (Down . snd)) $ traverse summarize $ group $ sort numbers
topThreeByFrequency Nothing = Nothing

summarize :: [Int16] -> Maybe (Int16, Int)
summarize values@(number : _) = Just (number, length values)
summarize [] = Nothing
