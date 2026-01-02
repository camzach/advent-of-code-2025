import Data.Array (listArray, (!))
import Text.Regex.PCRE ((=~))

main :: IO ()
main = do
  contents <- getContents
  let shapeMatches = contents =~ "\\d+:\\n((?:[.#]{3}\\n){3})" :: [[String]]
      parseShapeMatch :: [String] -> Int
      parseShapeMatch m = (length . filter (== '#')) (m !! 1)
      shapeSizes = listArray (0, length shapeMatches - 1) $ map parseShapeMatch shapeMatches

  let treeMatches = contents =~ ("(\\d+)x(\\d+):((?: \\d+){" ++ show (length shapeMatches) ++ "})") :: [[String]]
      parseTreeMatch :: [String] -> ((Int, Int), [Int])
      parseTreeMatch m = ((read (m !! 1), read (m !! 2)), map read (words (m !! 3)))
      parsedTrees = map parseTreeMatch treeMatches
      calculateTreeArea :: ((Int, Int), [Int]) -> (Int, Int)
      calculateTreeArea ((w, h), presents) = (w * h, sum $ zipWith (\i n -> n * shapeSizes ! i) [0 ..] presents)
      treeSizes = map calculateTreeArea parsedTrees
      validTrees = filter (uncurry (>=)) treeSizes

  print $ length validTrees
