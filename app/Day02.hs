module Day02 (part1) where

import Data.Int (Int8)
import Data.List (elemIndex)

part1 :: String -> Maybe Integer
part1 inputs = case totalDistance (parse inputs) of
  Just distance
    | distance > 0 -> Just distance
  _ -> Nothing

parse :: String -> Maybe [Int8]
parse inputs = case lines inputs of
  [line] -> traverse (fmap fromIntegral . flip elemIndex "roygbv") line
  _ -> Nothing

totalDistance :: Maybe [Int8] -> Maybe Integer
totalDistance = fmap (fst . foldl step (0, 0))
  where
    step :: (Integer, Int8) -> Int8 -> (Integer, Int8)
    step (total, current) instruction =
      let traveled = fromIntegral (mod (instruction - current) 6)
       in (total + if traveled == 0 then 6 else traveled, instruction)
