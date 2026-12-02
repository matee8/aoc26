module Day02 (part1, part2) where

import Data.Int (Int8)
import Data.List (elemIndex, group, sort)

part1 :: String -> Maybe Integer
part1 inputs = case totalDistance (parse inputs) of
  Just distance
    | distance > 0 -> Just distance
  _ -> Nothing

part2 :: String -> Maybe Integer
part2 inputs = case largestDistance (parse inputs) of
  Just distance
    | distance > 0 -> Just distance
  _ -> Nothing

parse :: String -> Maybe [Int8]
parse inputs = case lines inputs of
  [line] -> traverse (fmap fromIntegral . flip elemIndex "roygbv") line
  _ -> Nothing

totalDistance :: Maybe [Int8] -> Maybe Integer
totalDistance = fmap $ fst . foldl step (0, 0)
  where
    step :: (Integer, Int8) -> Int8 -> (Integer, Int8)
    step (total, current) instruction =
      (total + traveled instruction current, instruction)

largestDistance :: Maybe [Int8] -> Maybe Integer
largestDistance instructions = case instructions >>= (traverse summarize . group . sort) of
  Just [] -> Nothing
  Just ((0, count) : rest) -> finishDistance (6 * fromIntegral count, 0) rest
  Just rest -> finishDistance (0, 0) rest
  _ -> Nothing
  where
    step :: (Integer, Int8) -> (Int8, Int) -> (Integer, Int8)
    step (total, current) (nextColor, count) =
      let repeats = (count - 1) * 6
       in (total + traveled nextColor current + fromIntegral repeats, nextColor)
    finishDistance :: (Integer, Int8) -> [(Int8, Int)] -> Maybe Integer
    finishDistance starter groups = Just $ fst $ foldl step starter $ reverse groups

summarize :: [Int8] -> Maybe (Int8, Int)
summarize values@(number : _) = Just (number, length values)
summarize [] = Nothing

traveled :: Int8 -> Int8 -> Integer
traveled = (finish .) . (-)
  where
    finish difference = case difference `mod` 6 of
      0 -> 6
      remainder -> fromIntegral remainder
