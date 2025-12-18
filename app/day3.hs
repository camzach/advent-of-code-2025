import Data.Char
import Data.Maybe

maxJoltage :: Int -> [Int] -> Int
maxJoltage n row = foldl (\acc curr -> acc * 10 + curr) 0 folded
  where
    initial = replicate n 0
    folded = foldl updateJoltage initial row

shiftJoltages :: [Maybe Int] -> [Maybe Int]
shiftJoltages [] = []
shiftJoltages [x] = [x]
shiftJoltages (Nothing : Just x : xs) = Just x : shiftJoltages (Nothing : xs)
shiftJoltages (Just x : Just y : xs)
  | y > x = Just y : shiftJoltages (Nothing : xs)
  | otherwise = Just x : shiftJoltages (Just y : xs)
shiftJoltages (_ : Nothing : _) = error "Bad joltages found"

updateJoltage :: [Int] -> Int -> [Int]
updateJoltage jolts new =
  let maybeJolts = map Just jolts
      shifted = shiftJoltages maybeJolts
      withoutLast = map fromJust (init shifted)
      lastElem = last shifted
   in case lastElem of
        Nothing -> withoutLast ++ [new]
        Just x -> withoutLast ++ [max x new]

main :: IO ()
main = do
  content <- getContents

  let banks = map (map digitToInt) (lines content)

  let maxJoltages = map (maxJoltage 2) banks
  print $ sum maxJoltages

  let maxJoltages2 = map (maxJoltage 12) banks
  print $ sum maxJoltages2
