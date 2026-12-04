module Day04 (part1, part2) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.List (find)

part1 :: ByteString -> Maybe Integer
part1 input =
  let barcodes = Char8.words input
   in (toInteger <$> foldl' addPeriod (Just 0) barcodes)
  where
    addPeriod :: Maybe Int -> ByteString -> Maybe Int
    addPeriod Nothing _ = Nothing
    addPeriod (Just total) barcode = case minimumPeriod barcode of
      Nothing -> Nothing
      Just period -> let newSum = total + period in seq newSum $ Just newSum

minimumPeriod :: ByteString -> Maybe Int
minimumPeriod barcode = find (fitsPeriod barcode) [1 .. Char8.length barcode]

fitsPeriod :: ByteString -> Int -> Bool
fitsPeriod barcode instructionLength = all checkSlot [0 .. instructionLength - 1]
  where
    checkSlot :: Int -> Bool
    checkSlot slotNumber = scanSlot slotNumber '?'
    scanSlot :: Int -> Char -> Bool
    scanSlot position _
      | position >= Char8.length barcode = True
    scanSlot position reference = case Char8.index barcode position of
      '?' -> scanSlot (position + instructionLength) reference
      color
        | reference == '?' -> scanSlot (position + instructionLength) color
      color -> color == reference && scanSlot (position + instructionLength) color

part2 :: ByteString -> Maybe Integer
part2 input =
  let barcode = Char8.filter (/= '\n') input
   in (toInteger <$> minimumPeriod barcode)
