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
moveCountingCrossings move start = do
  let fullSpins = div (abs move) 100

  let end = spinDial move start

  let partialCrossesZero
        | start == 0 = False
        | end == 0 = True
        | signum move > 0 = end < start
        | signum move < 0 = end > start
        | otherwise = False

  let crossings = fullSpins + if partialCrossesZero then 1 else 0

  (end, crossings)

applyLinePart2 :: (Int, Int) -> String -> (Int, Int)
applyLinePart2 (pos, cnt) line = do
  let spin = parseLine line
  let (end, crossings) = moveCountingCrossings spin pos

  (end, cnt + crossings)

main :: IO ()
main = do
  contents <- getContents

  let (_, zeroes1) = foldl applyLinePart1 (50, 0) (lines contents)

  print zeroes1

  let (_, zeroes2) = foldl applyLinePart2 (50, 0) (lines contents)

  print zeroes2
