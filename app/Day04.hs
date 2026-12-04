module Day04 (part1, part2) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.List (find)

part1 :: ByteString -> Maybe Integer
part1 input =
  let barcodes = Char8.words input
   in (toInteger . sum <$> traverse minimumPeriod barcodes)

minimumPeriod :: ByteString -> Maybe Int
minimumPeriod barcode = find (fitsPeriod barcode) [1 .. Char8.length barcode]

fitsPeriod :: ByteString -> Int -> Bool
fitsPeriod barcode instructionLength = all checkSlot [0 .. instructionLength - 1]
  where
    checkSlot :: Int -> Bool
    checkSlot slotNumber =
      let positions = [slotNumber, slotNumber + instructionLength .. Char8.length barcode - 1]
       in case filter (/= '?') (map (Char8.index barcode) positions) of
            [] -> True
            (firstChar : rest) -> all (checkCharacter firstChar) rest
    checkCharacter :: Char -> Char -> Bool
    checkCharacter firstColor secondColor = firstColor == secondColor

part2 :: ByteString -> Maybe Integer
part2 input =
  let barcode = Char8.filter (/= '\n') input
   in (toInteger <$> minimumPeriod barcode)
