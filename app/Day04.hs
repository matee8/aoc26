module Day04 (part1, part2) where

import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.Char (isSpace)
import Data.List (find)
import Data.Maybe (fromMaybe)

part1 :: ByteString -> Maybe Integer
part1 input = Just $ toInteger $ addPeriod 0 0
  where
    addPeriod :: Int -> Int -> Int
    addPeriod total position
      | position >= Char8.length input = total
    addPeriod total position
      | isSpace $ Char8.index input position = addPeriod total $ position + 1
    addPeriod total position =
      let end = barcodeEnd position
          updatedTotal = total + minimumRangePeriod input position (end - position)
       in seq updatedTotal $ addPeriod updatedTotal end
    barcodeEnd :: Int -> Int
    barcodeEnd position
      | position >= Char8.length input = position
    barcodeEnd position
      | isSpace $ Char8.index input position = position
    barcodeEnd position = barcodeEnd $ position + 1

minimumPeriod :: ByteString -> Int
minimumPeriod barcode = minimumRangePeriod barcode 0 $ Char8.length barcode

minimumRangePeriod :: ByteString -> Int -> Int -> Int
minimumRangePeriod bytes start rangeLength =
  seq start $
    fromMaybe
      rangeLength
      (find (fitsPeriod bytes start rangeLength) [1 .. rangeLength - 1])

fitsPeriod :: ByteString -> Int -> Int -> Int -> Bool
fitsPeriod bytes start rangeLength instructionLength = all checkSlot [0 .. min instructionLength (rangeLength - instructionLength) - 1]
  where
    checkSlot :: Int -> Bool
    checkSlot slotNumber = scanSlot slotNumber '?'
    scanSlot :: Int -> Char -> Bool
    scanSlot position _
      | position >= rangeLength = True
    scanSlot position reference = case Char8.index bytes (start + position) of
      '?' -> scanSlot (position + instructionLength) reference
      color
        | reference == '?' -> scanSlot (position + instructionLength) color
      color -> color == reference && scanSlot (position + instructionLength) color

part2 :: ByteString -> Maybe Integer
part2 input =
  let barcode = Char8.filter (/= '\n') input
   in Just $ toInteger $ minimumPeriod barcode
