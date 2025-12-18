parseLine :: String -> Int
parseLine ('L' : num) = -(read num :: Int)
parseLine ('R' : num) = read num :: Int
parseLine _ = error "Bad direction"

incrementZeroes :: (Int, Int) -> (Int, Int)
incrementZeroes (0, num) = (0, num + 1)
incrementZeroes (a, b) = (a, b)

spinDial :: Int -> Int -> Int
spinDial dist num = mod (num + dist) 100

applyLinePart1 :: (Int, Int) -> String -> (Int, Int)
applyLinePart1 (num, cnt) line = incrementZeroes (spinDial (parseLine line) num, cnt)

moveCountingCrossings :: Int -> Int -> (Int, Int)
moveCountingCrossings move start = (end, crossings)
  where
    fullSpins = div (abs move) 100
    end = spinDial move start
    partialCrossesZero
      | start == 0 = False
      | end == 0 = True
      | signum move > 0 = end < start
      | signum move < 0 = end > start
      | otherwise = False
    crossings = fullSpins + if partialCrossesZero then 1 else 0

applyLinePart2 :: (Int, Int) -> String -> (Int, Int)
applyLinePart2 (pos, cnt) line = (end, cnt + crossings)
  where
    spin = parseLine line
    (end, crossings) = moveCountingCrossings spin pos

main :: IO ()
main = do
  contents <- getContents

  let (_, zeroes1) = foldl applyLinePart1 (50, 0) (lines contents)

  print zeroes1

  let (_, zeroes2) = foldl applyLinePart2 (50, 0) (lines contents)

  print zeroes2
