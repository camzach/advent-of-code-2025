import Data.Array

type Row a = Array Int a

evaluateSpace :: Row Char -> Row Char -> Int -> Char
evaluateSpace prevRow row pos
  | row ! pos == '^' = '^'
  | splitFromLeft || splitFromRight || carryFromAbove = '|'
  | otherwise = '.'
  where
    (a, b) = bounds row
    inBounds n = n >= a && n <= b
    splitFromLeft =
      inBounds (pos - 1)
        && row ! (pos - 1) == '^'
        && prevRow ! (pos - 1) == '|'
    splitFromRight =
      inBounds (pos + 1)
        && row ! (pos + 1) == '^'
        && prevRow ! (pos + 1) == '|'
    carryFromAbove = prevRow ! pos == '|' || prevRow ! pos == 'S'

traceFutures :: Row Char -> Row Char -> Row Int -> Int -> Int
traceFutures prevRow row prevFutures pos
  | row ! pos == '^' = 0
  | row ! pos == 'S' = 1
  | otherwise = futuresFromLeft + futuresFromRight + futursefromAbove
  where
    (a, b) = bounds row
    inBounds n = n >= a && n <= b
    futuresFromLeft =
      if inBounds (pos - 1)
        && row ! (pos - 1) == '^'
        && prevRow ! (pos - 1) == '|'
        then prevFutures ! (pos - 1)
        else 0
    futuresFromRight =
      if inBounds (pos + 1)
        && row ! (pos + 1) == '^'
        && prevRow ! (pos + 1) == '|'
        then prevFutures ! (pos + 1)
        else 0
    futursefromAbove = if prevRow ! pos == '|' || prevRow ! pos == 'S' then prevFutures ! pos else 0

main :: IO ()
main = do
  contents <- getContents
  let rows = map (\line -> listArray (0, length line - 1) line) (lines contents)

  let solved =
        foldl
          ( \prevRows currRow ->
              let prevRow = last prevRows
                  bnds = bounds prevRow
               in prevRows ++ [listArray (bounds prevRow) (map (evaluateSpace prevRow currRow) (uncurry enumFromTo bnds))]
          )
          [head rows]
          (tail rows)

  let splits =
        foldl
          ( \acc idx ->
              let prevRow = solved !! (idx - 1)
                  row = solved !! idx
               in acc
                    + foldl
                      ( \acc' pos ->
                          let above = prevRow ! pos
                              here = row ! pos
                           in acc' + case (above, here) of
                                ('|', '^') -> 1
                                _ -> 0
                      )
                      0
                      [0 .. length row - 1]
          )
          (0 :: Int)
          [1 .. length solved - 1]

  print splits

  let firstRow = head solved
  let initialRow = listArray (bounds firstRow) (map ((\c -> if c == 'S' then 1 else 0) . (firstRow !)) (indices firstRow))

  let futures =
        foldl
          ( \prevTrace idx ->
              let row = solved !! idx
                  prevRow = solved !! (idx - 1)
                  traceRow prevTrace' = map (traceFutures prevRow row prevTrace') [0 .. length row - 1]
                  newTrace = traceRow prevTrace
               in listArray (bounds prevTrace) newTrace
          )
          initialRow
          [1 .. length solved - 1]

  print $ sum futures
