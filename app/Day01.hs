module Day01 (part1, part2) where

import Data.Int (Int16)
import Data.List (group, sort, sortOn)
import Data.Ord (Down (..))
import Text.Read (readMaybe)

part1 :: String -> Maybe Integer
part1 = solveBy Down

part2 :: String -> Maybe Integer
part2 = solveBy id

solveBy :: (Ord key) => (Int -> key) -> String -> Maybe Integer
solveBy key input = case topThreeByFrequency key $ parse input of
  Just [a, b, c] -> Just $ product (map fromIntegral [a, b, c])
  _ -> Nothing

parse :: String -> Maybe [Int16]
parse inputs = traverse parseLine $ lines inputs

parseLine :: String -> Maybe Int16
parseLine line = case (readMaybe line :: Maybe Integer) of
  Just number
    | number >= 10 && number <= 999 -> Just $ fromIntegral number
  _ -> Nothing

topThreeByFrequency :: (Ord key) => (Int -> key) -> Maybe [Int16] -> Maybe [Int16]
topThreeByFrequency key (Just numbers) = fmap (take 3 . map fst . sortOn (key . snd)) $ traverse summarize $ group $ sort numbers
topThreeByFrequency _ Nothing = Nothing

summarize :: [Int16] -> Maybe (Int16, Int)
summarize values@(number : _) = Just (number, length values)
summarize [] = Nothing
