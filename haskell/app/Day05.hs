module Day05 (part1, part2) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.Char (intToDigit)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Numeric (showOct)

data Button = Append Int | Multiply Int | Divide Int | Replace Int Int | Octal | Backspace

part1 :: ByteString -> Maybe Integer
part1 input =
  let tokens = Char8.words input
   in fmap
        ((toInteger . IntSet.foldl' (+) 0) . reachableDisplays)
        (traverse parseButton tokens)

part2 :: ByteString -> Maybe Integer
part2 input =
  let tokens = Char8.words input
   in fmap
        ((toInteger . IntSet.foldl' (+) 0) . reachableDisplaysCapped)
        (traverse parseButton tokens)

applyButton :: Button -> Int -> Int
applyButton (Append value) display = (display * 10 ^ length (show value)) + value
applyButton (Multiply value) display = display * value
applyButton (Divide value) display = div display value
applyButton (Replace lhs rhs) display = read $ map replace $ show display
  where
    lhsDigit :: Char
    lhsDigit = intToDigit lhs
    rhsDigit :: Char
    rhsDigit = intToDigit rhs
    replace :: Char -> Char
    replace digit
      | digit == lhsDigit = rhsDigit
    replace digit = digit
applyButton Octal display = read $ showOct display ""
applyButton Backspace display = div display 10

maxDisplay :: Int
maxDisplay = 9999

applyButtonCapped :: Button -> Int -> Int
applyButtonCapped button display
  | newDisplay > maxDisplay = display
  | otherwise = newDisplay
  where
    newDisplay = applyButton button display

pressOnce :: (Button -> Int -> Int) -> [Button] -> IntSet -> IntSet
pressOnce step buttons displays =
  IntSet.fromList
    [ step button display | display <- IntSet.toList displays, button <- buttons
    ]

reachableDisplays :: [Button] -> IntSet
reachableDisplays buttons =
  IntSet.unions $ drop 1 $ take 4 $ iterate (pressOnce applyButton buttons) (IntSet.singleton 0)

reachableDisplaysCapped :: [Button] -> IntSet
reachableDisplaysCapped buttons =
  fst $ until (IntSet.null . snd) step (IntSet.empty, IntSet.singleton 0)
  where
    step :: (IntSet, IntSet) -> (IntSet, IntSet)
    step (seen, new) =
      let produced = pressOnce applyButtonCapped buttons new
       in (IntSet.union produced seen, IntSet.difference produced seen)

parseButton :: ByteString -> Maybe Button
parseButton token =
  Char8.stripPrefix (Char8.pack "[") token
    >>= Char8.stripSuffix (Char8.pack "]")
    >>= parseContents
  where
    parseContents :: ByteString -> Maybe Button
    parseContents contents
      | contents == Char8.pack "oct" = Just Octal
    parseContents contents
      | contents == Char8.pack "bksp" = Just Backspace
    parseContents contents
      | Just payload <- Char8.stripPrefix (Char8.pack "*") contents =
          Multiply <$> parseNumber payload
    parseContents contents
      | Just payload <- Char8.stripPrefix (Char8.pack "/") contents =
          Divide <$> parseNumber payload
    parseContents contents
      | Just (lhs, leftovers) <- Char8.readInt contents,
        Just payload <- Char8.stripPrefix (Char8.pack "->") leftovers,
        Just rhs <- parseNumber payload =
          Just $ Replace lhs rhs
    parseContents contents = Append <$> parseNumber contents
    parseNumber :: ByteString -> Maybe Int
    parseNumber contents = case Char8.readInt contents of
      Just (number, leftovers)
        | Char8.null leftovers -> Just number
      _ -> Nothing
