import Data.List

type Range = (Int, Int)

collapseRanges :: [Range] -> [Range]
collapseRanges [] = []
collapseRanges [x] = [x]
collapseRanges ((a1, b1) : (a2, b2) : rest)
  | a2 <= b1 = collapseRanges ((a1, max b1 b2) : rest)
  | otherwise = (a1, b1) : collapseRanges ((a2, b2) : rest)

idInRanges :: [Range] -> Int -> Bool
idInRanges [] _ = False
idInRanges [(start, end)] n
  | n < start || n > end = False
  | n >= start && n <= end = True
idInRanges ranges n
  | n < start = idInRanges (take middleIndex ranges) n
  | n > end = idInRanges (drop middleIndex ranges) n
  | otherwise = True
  where
    middleIndex = div (length ranges) 2
    (start, end) = ranges !! middleIndex

splitOnce :: (Eq a) => a -> [a] -> ([a], [a])
splitOnce delimeter list =
  let (before, after) = break (== delimeter) list
   in case after of
        [] -> (before, [])
        (_ : rest) -> (before, rest)

main :: IO ()
main = do
  contents <- getContents
  let (ranges'', ids') = splitOnce "" (lines contents)

  let ranges' =
        sortOn
          fst
          ( map
              ( \str ->
                  let (a', b') = splitOnce '-' str
                   in (read a' :: Int, read b' :: Int)
              )
              ranges''
          )
  let ranges = collapseRanges ranges'
  let ids = map (\x -> read x :: Int) ids'

  let freshIds = filter (idInRanges ranges) ids

  print $ length freshIds
  print $ sum [end - start + 1 | (start, end) <- ranges]
