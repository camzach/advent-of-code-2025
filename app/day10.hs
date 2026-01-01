import Data.Bits (shift, xor)
import Data.List (elemIndex, elemIndices, sortOn, subsequences)
import Data.Maybe (fromJust)
import Simplex
import Text.Regex.PCRE (AllTextMatches (getAllTextMatches), (=~))
import Prelude hiding (EQ)

accumBits :: [Int] -> Int
accumBits = foldl (\acc i -> acc + shift 1 i) (0 :: Int)

parseLine :: String -> (Int, [[Int]], [Int])
parseLine line =
  (targetState, buttons, targetJoltages)
  where
    targetStateMatch = line =~ "\\[([.#]+)\\]" :: [[String]]
    targetStateStr = case targetStateMatch of
      [[_, str]] -> str
      _ -> error "Failed to match light targets"
    targetState = accumBits (elemIndices '#' targetStateStr)

    buttonsMatch = getAllTextMatches (line =~ "\\(([0-9,]+)\\)" :: AllTextMatches [] String)
    buttons = map parseNumbers buttonsMatch

    targetJoltageMatch = line =~ "\\{[0-9,]+\\}"
    targetJoltages = parseNumbers targetJoltageMatch

    parseNumbers :: String -> [Int]
    parseNumbers s =
      let inner = s =~ "[0-9,]+" :: String
       in map read $ words $ map (\c -> if c == ',' then ' ' else c) inner

shortestSequence :: (Int, [Int]) -> Int
shortestSequence (target, buttons) =
  length $ seqs !! fromJust first
  where
    seqs = sortOn length $ subsequences buttons
    first = elemIndex target $ map (foldl xor 0) seqs

solveRow :: [[Int]] -> [Int] -> (Tableau, Int)
solveRow buttons targets = (finalTableau, finalRational)
  where
    constraints = zipWith EQ [[if n `elem` button then 1 else 0 | button <- buttons] | n <- [0 .. length targets - 1]] targets
    (finalRational, finalTableau) = branchBound constraints

main :: IO ()
main = do
  contents <- getContents
  let parsedRows = map parseLine (lines contents)

  let bitwiseRows = map (\(target, buttons, _) -> (target, map accumBits buttons)) parsedRows

  print $ sum $ map shortestSequence bitwiseRows

  let solutions = map (snd . \(_, btns, trgts) -> solveRow btns trgts) parsedRows
  print $ sum solutions
