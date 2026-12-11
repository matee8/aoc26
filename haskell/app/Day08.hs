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
parsePuzzle input = do
  afterSeedLabel <- Char8.stripPrefix (Char8.pack "Seed: ") input
  let (seedText, afterSeed) = Char8.break (== '\n') afterSeedLabel
  afterStartLabel <- Char8.stripPrefix (Char8.pack "\nPassword start: ") afterSeed
  (start, afterStart) <- Char8.readInt afterStartLabel
  afterLengthLabel <- Char8.stripPrefix (Char8.pack "\nPassword length: ") afterStart
  (lengthValue, rest) <- Char8.readInt afterLengthLabel
  if Char8.null rest || rest == Char8.pack "\n"
    then Just (Puzzle seedText start lengthValue)
    else Nothing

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
