module Day08 (part1, part2) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq

data Puzzle = Puzzle
  { seed :: Seq Char,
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
    Just (Puzzle (Seq.fromList $ Char8.unpack seedText) start lengthValue)
    where
      parseNumber :: ByteString -> Maybe Int
      parseNumber contents = case Char8.readInt contents of
        Just (number, leftovers)
          | Char8.null leftovers -> Just number
        _ -> Nothing
  _ -> Nothing

letterAt :: Seq Char -> Int -> Char
letterAt letters position
  | position <= Seq.length letters = Seq.index letters (position - 1)
  | otherwise = letterAt letters source
  where
    m :: Int
    m = position - Seq.length letters
    k :: Int
    k = ceiling ((-1 + sqrt (fromIntegral (1 + 8 * m) :: Double)) / 2)
    i :: Int
    i = position - (Seq.length letters + k * (k - 1) `div` 2)
    source :: Int
    source = 2 * k - i

password :: Int -> Puzzle -> String
password offset puzzle = map (letterAt (seed puzzle)) [start .. start + passwordLength puzzle - 1]
  where
    start = passwordStart puzzle + offset
