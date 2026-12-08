module Day08 (part1, part2) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8

data Puzzle = Puzzle
  { seed :: ByteString,
    passwordStart :: Int,
    passwordLength :: Int
  }

part1 :: ByteString -> Maybe String
part1 input = password 0 <$> parsePuzzle input

part2 :: ByteString -> Maybe String
part2 input = password 100000000000000 <$> parsePuzzle input

parsePuzzle :: ByteString -> Maybe Puzzle
parsePuzzle input = case Char8.lines input of
  [seedLine, startLine, lengthLine] -> do
    seedText <- Char8.stripPrefix (Char8.pack "Seed: ") seedLine
    startText <- Char8.stripPrefix (Char8.pack "Password start: ") startLine
    start <- parseNumber startText
    lengthText <- Char8.stripPrefix (Char8.pack "Password length: ") lengthLine
    lengthValue <- parseNumber lengthText
    Just (Puzzle seedText start lengthValue)
    where
      parseNumber :: ByteString -> Maybe Int
      parseNumber contents = case Char8.readInt contents of
        Just (number, leftovers)
          | Char8.null leftovers -> Just number
        _ -> Nothing
  _ -> Nothing

lettersIn :: ByteString -> Int -> Int -> ByteString
lettersIn letters low high
  | high <= size = Char8.take (high - low) $ Char8.drop low letters
  | low < size = Char8.drop low letters <> lettersIn letters size high
  | end < high = lettersIn letters low end <> lettersIn letters end high
  | otherwise = Char8.reverse $ lettersIn letters (mirror - high) (mirror - low)
  where
    size :: Int
    size = Char8.length letters
    m :: Int
    m = low + 1 - size
    k :: Int
    k = ceiling ((-1 + sqrt (fromIntegral (1 + 8 * m) :: Double)) / 2)
    end :: Int
    end = size + k * (k + 1) `div` 2
    mirror :: Int
    mirror = end + k - 1

password :: Int -> Puzzle -> String
password offset puzzle = Char8.unpack $ lettersIn (seed puzzle) low $ low + passwordLength puzzle
  where
    low :: Int
    low = passwordStart puzzle + offset - 1
