import Data.Char (isSpace)
import Data.List

stringsToInts :: [String] -> [Int]
stringsToInts = map (read :: String -> Int)

trim :: String -> String
trim = f . f
  where
    f = reverse . dropWhile isSpace

buildLists :: [[String]] -> [String] -> [String] -> [[String]]
buildLists acc curr (next : xs)
  | next == "" = buildLists (acc ++ [curr]) [] xs
  | otherwise = buildLists acc (curr ++ [next]) xs
buildLists acc curr []
  | null curr = acc
  | otherwise = acc ++ [curr]

main :: IO ()
main = do
  contents <- getContents
  let nums' = init $ lines contents
  let nums = transpose $ map (map read . words :: String -> [Int]) nums'
  let ops = map getOpFn (words $ last $ lines contents)
        where
          getOpFn "+" = sum
          getOpFn "*" = product
          getOpFn _ = const 0

  let results1 = zipWith ($) ops nums
  print $ sum results1

  let colNums = map stringsToInts $ buildLists [] [] (map trim (transpose nums'))
  let results2 = zipWith ($) ops colNums

  print $ sum results2
