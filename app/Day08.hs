module Day08 (part1) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.Foldable (toList)
import Data.Sequence (Seq, (><))
import qualified Data.Sequence as Seq

data Puzzle = Puzzle
  { seed :: Seq Char,
    passwordStart :: Int,
    passwordLength :: Int
  }

part1 :: ByteString -> Maybe String
part1 input = solve <$> parsePuzzle input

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

step :: Int -> Seq Char -> Seq Char
step n letters = letters >< Seq.reverse (Seq.take n $ Seq.drop (n - 1) letters)

growUntil :: Int -> Int -> Seq Char -> Seq Char
growUntil targetLength n letters
  | Seq.length letters >= targetLength = letters
  | otherwise = growUntil targetLength (n + 1) (step n letters)

extractPassword :: Puzzle -> Seq Char -> String
extractPassword puzzle letters =
  toList $ Seq.take (passwordLength puzzle) $ Seq.drop (passwordStart puzzle - 1) letters

solve :: Puzzle -> String
solve puzzle = extractPassword puzzle $ growUntil (passwordStart puzzle + passwordLength puzzle - 1) 1 (seed puzzle)
