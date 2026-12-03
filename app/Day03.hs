module Day03 (part1, part2) where

import Data.Array.Unboxed (UArray, array, assocs, bounds, (!))
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as Char8
import Data.Ix (inRange)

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

part2 :: ByteString -> Maybe Integer
part2 input = countAllSquares <$> parseGrid input

countAllSquares :: UArray (Int, Int) Bool -> Integer
countAllSquares treeMap = countPairs (treePositions treeMap) `div` 4
  where
    countPairs :: [(Int, Int)] -> Integer
    countPairs [] = 0
    countPairs (firstTree : rest) = sum [1 | secondTree <- rest, completesSquare treeMap firstTree secondTree] + countPairs rest + sum [1 | secondTree <- rest, completesSquare treeMap secondTree firstTree]

treePositions :: UArray (Int, Int) Bool -> [(Int, Int)]
treePositions treeMap = [position | (position, isTree) <- assocs treeMap, isTree]

completesSquare :: UArray (Int, Int) Bool -> (Int, Int) -> (Int, Int) -> Bool
completesSquare treeMap firstTree secondTree =
  let (thirdCorner, fourthCorner) = otherCorners firstTree secondTree
   in inRange (bounds treeMap) thirdCorner
        && inRange (bounds treeMap) fourthCorner
        && treeMap ! thirdCorner
        && treeMap ! fourthCorner

otherCorners :: (Int, Int) -> (Int, Int) -> ((Int, Int), (Int, Int))
otherCorners (firstRow, firstColumn) (secondRow, secondColumn) =
  let (dr, dc) = (secondRow - firstRow, secondColumn - firstColumn)
   in ((firstRow + dc, firstColumn - dr), (secondRow + dc, secondColumn - dr))
