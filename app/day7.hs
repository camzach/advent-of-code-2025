import Data.Array

type Row a = Array Int a

isSplitSource :: Row Char -> Row Char -> Int -> Bool
isSplitSource currRow prevRow i =
  inRange (bounds currRow) i && currRow ! i == '^' && prevRow ! i == '|'

isCarrySource :: Row Char -> Int -> Bool
isCarrySource prevRow i = prevRow ! i `elem` "|S"

evaluateSpace :: Row Char -> Row Char -> Int -> Char
evaluateSpace prevRow row pos
  | row ! pos == '^' = '^'
  | isSplitSource row prevRow (pos - 1) || isSplitSource row prevRow (pos + 1) || isCarrySource prevRow pos = '|'
  | otherwise = '.'

traceFutures :: Row Int -> (Row Char, Row Char) -> Int -> Int
traceFutures prevFutures (prevRow, row) pos
  | row ! pos == '^' = 0
  | row ! pos == 'S' = 1
  | otherwise = futuresFromLeft + futuresFromRight + futuresFromAbove
  where
    futuresFromLeft
      | isSplitSource row prevRow (pos - 1) = prevFutures ! (pos - 1)
      | otherwise = 0
    futuresFromRight
      | isSplitSource row prevRow (pos + 1) = prevFutures ! (pos + 1)
      | otherwise = 0
    futuresFromAbove
      | isCarrySource prevRow pos = prevFutures ! pos
      | otherwise = 0

main :: IO ()
main = do
  contents <- getContents
  let inputRows = map (\line -> listArray (0, length line - 1) line) (lines contents)

  let (startRow, otherRows) = case inputRows of
        (x : xs) -> (x, xs)
        _ -> (listArray (0, 0) [], [])
      bnds = bounds startRow
      rangeBnds = range bnds

  let solveStep prevRow nextRow =
        listArray bnds $ map (evaluateSpace prevRow nextRow) rangeBnds
  let solved = scanl solveStep startRow otherRows

  let solvedPairs = zip solved (drop 1 solved)

  let countSplits (prevRow, currRow) =
        length $
          filter
            (`elem` [('|', '^'), ('S', '^')])
            (zip (elems prevRow) (elems currRow))
  let splits = sum $ map countSplits solvedPairs

  print splits

  let initialTrace = listArray bnds $ map (\c -> if c == 'S' then 1 else 0) (elems startRow)
  let traceStep prevFutures rows = listArray bnds $ map (traceFutures prevFutures rows) rangeBnds
  let futures = foldl traceStep initialTrace solvedPairs

  print $ sum $ elems futures
