module Day02 (part1, part2) where

import Data.Array.Unboxed (UArray, array, (!))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.Int (Int8)

part1 :: ByteString -> Maybe Integer
part1 input = withProgramInput input totalDistance

totalDistance :: ByteString -> Maybe Integer
totalDistance input = fmap toInteger $ fst <$> Char8.foldl' step (Just (0, 0)) input
  where
    step :: Maybe (Int, Int8) -> Char -> Maybe (Int, Int8)
    step Nothing _ = Nothing
    step (Just (total, currentColor)) nextColor =
      case decodeColor nextColor of
        Nothing -> Nothing
        Just target ->
          let updatedTotal = total + fromIntegral (distanceTable ! (currentColor, target))
           in seq updatedTotal $ Just (updatedTotal, target)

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

part2 :: ByteString -> Maybe Integer
part2 input = withProgramInput input largestDistance

largestDistance :: ByteString -> Maybe Integer
largestDistance input =
  let distanceFromIndex k = 6 * (toInteger (Char8.length input) - 1) + toInteger k
   in (distanceFromIndex <$> Char8.foldl' step (Just 6) input)
  where
    step :: Maybe Int8 -> Char -> Maybe Int8
    step Nothing _ = Nothing
    step (Just lowest) color = case decodeColor color of
      Nothing -> Nothing
      Just 0 -> Just lowest
      Just index ->
        let nextLowest = min index lowest
         in seq nextLowest $ Just nextLowest

withProgramInput :: ByteString -> (ByteString -> Maybe Integer) -> Maybe Integer
withProgramInput input solver = case Char8.unsnoc input of
  Just (prefix, '\n') -> if Char8.null prefix then Nothing else solver prefix
  Just _ -> solver input
  Nothing -> Nothing
