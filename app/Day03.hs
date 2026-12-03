module Day03 (part1) where

import Data.Array.Unboxed (UArray, array, bounds, (!))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8

part1 :: ByteString -> Maybe Integer
part1 input = countSquares <$> parseGrid input

parseGrid :: ByteString -> Maybe (UArray (Int, Int) Bool)
parseGrid input = case Char8.lines input of
  [] -> Nothing
  rows@(firstRow : rest) ->
    Just $
      array
        ((0, 0), (length rest, Char8.length firstRow - 1))
        [ ((rowIndex, columnIndex), isTree cell)
        | (rowIndex, row) <- zip [0 ..] rows,
          columnIndex <- [0 .. Char8.length row - 1],
          let cell = Char8.index row columnIndex
        ]
    where
      isTree :: Char -> Bool
      isTree cell = case cell of
        '#' -> True
        _ -> False

hasSquareBelow :: UArray (Int, Int) Bool -> Int -> Int -> Int -> Bool
hasSquareBelow treeMap rowIndex firstTree secondTree =
  let bottomRow = rowIndex + (secondTree - firstTree)
   in treeMap ! (bottomRow, firstTree) && treeMap ! (bottomRow, secondTree)

treeColumns :: UArray (Int, Int) Bool -> Int -> [Int]
treeColumns treeMap rowIndex =
  let ((_, firstColumn), (_, lastColumn)) = bounds treeMap
   in [columnIndex | columnIndex <- [firstColumn .. lastColumn], treeMap ! (rowIndex, columnIndex)]

countSquares :: UArray (Int, Int) Bool -> Integer
countSquares treeMap =
  sum [countRow rowIndex | rowIndex <- [firstRow .. lastRow]]
  where
    ((firstRow, _), (lastRow, _)) = bounds treeMap
    countRow :: Int -> Integer
    countRow rowIndex = countPairs rowIndex $ treeColumns treeMap rowIndex
    countPairs :: Int -> [Int] -> Integer
    countPairs _ [] = 0
    countPairs rowIndex (firstColumn : rest) =
      sum
        [ 1
        | secondColumn <- takeWhile fitsBelow rest,
          hasSquareBelow treeMap rowIndex firstColumn secondColumn
        ]
        + countPairs rowIndex rest
      where
        fitsBelow :: Int -> Bool
        fitsBelow rightColumn = rightColumn - firstColumn <= lastRow - rowIndex
