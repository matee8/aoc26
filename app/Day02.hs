module Day02 (part1, part2) where

import Data.Array.Unboxed (UArray, array, (!))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.Int (Int8)
import Data.List (elemIndex, group, sort)

part1 :: ByteString -> Maybe Integer
part1 input = case Char8.unsnoc input of
  Just (prefix, '\n') -> if Char8.null prefix then Nothing else totalDistance prefix
  Just _ -> totalDistance input
  Nothing -> Nothing

totalDistance :: ByteString -> Maybe Integer
totalDistance input = fmap toInteger (fst <$> Char8.foldl' step (Just (0, 0)) input)
  where
    step :: Maybe (Int, Int8) -> Char -> Maybe (Int, Int8)
    step Nothing _ = Nothing
    step (Just (total, currentColor)) nextColor =
      case decodeColor nextColor of
        Nothing -> Nothing
        Just target ->
          let updatedTotal = total + fromIntegral (distanceTable ! (currentColor, target))
           in seq updatedTotal (Just (updatedTotal, target))

distanceTable :: UArray (Int8, Int8) Int8
distanceTable = array ((0, 0), (5, 5)) [((x, y), fromIntegral (forwardDistance y x)) | x <- [0 .. 5], y <- [0 .. 5]]

forwardDistance :: Int8 -> Int8 -> Integer
forwardDistance = (finish .) . (-)
  where
    finish difference = case difference `mod` 6 of
      0 -> 6
      remainder -> fromIntegral remainder

decodeColor :: Char -> Maybe Int8
decodeColor color = case color of
  'r' -> Just 0
  'o' -> Just 1
  'y' -> Just 2
  'g' -> Just 3
  'b' -> Just 4
  'v' -> Just 5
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
       in (total + forwardDistance nextColor current + fromIntegral repeats, nextColor)
    finishDistance :: (Integer, Int8) -> [(Int8, Int)] -> Maybe Integer
    finishDistance starter groups = Just $ fst $ foldl step starter $ reverse groups

summarize :: [Int8] -> Maybe (Int8, Int)
summarize values@(number : _) = Just (number, length values)
summarize [] = Nothing
