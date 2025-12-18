getNeighborsForSize :: Int -> Int -> (Int, Int) -> [(Int, Int)]
getNeighborsForSize height width (x, y) =
  [ (x + dx, y + dy)
  | dx <- [-1, 0, 1],
    dy <- [-1, 0, 1],
    (dx /= 0 || dy /= 0)
      && x + dx >= 0
      && x + dx < width
      && y + dy >= 0
      && y + dy < height
  ]

incrementCell :: [[Int]] -> (Int, Int) -> [[Int]]
incrementCell curr (x, y) =
  do
    take y curr
      ++ [ take x (curr !! y)
             ++ [(curr !! y !! x) + 1]
             ++ drop (x + 1) (curr !! y)
         ]
    ++ drop (y + 1) curr

addToNeighbors :: [[Int]] -> (Int, Int, Char) -> [[Int]]
addToNeighbors prev (x, y, '@') = do
  let height = length prev
  let width = length $ last prev
  let neighbors = getNeighborsForSize height width (x, y)
  foldl incrementCell prev neighbors
addToNeighbors prev _ = prev

removableIndices :: [[Char]] -> [(Int, Int)]
removableIndices diagram = do
  let height = length diagram
  let width = length $ last diagram

  let coords = [(x, y, diagram !! y !! x) | x <- [0 .. width - 1], y <- [0 .. height - 1]]
  let initial = replicate height (replicate width 0)
  let neighborsMap = zipWith zip (foldl addToNeighbors initial coords) diagram

  map (\(x, y, _) -> (x, y)) $ filter (\(x, y, c) -> c == '@' && fst (neighborsMap !! y !! x) < 4) coords

removeIndex :: [[Char]] -> (Int, Int) -> [[Char]]
removeIndex old (x, y) = take y old ++ [take x (old !! y) ++ ['.'] ++ drop (x + 1) (old !! y)] ++ drop (y + 1) old

recurse :: [[Char]] -> ([[Char]], Int)
recurse diagram = do
  let removable = removableIndices diagram
  if null removable
    then (diagram, 0)
    else do
      let newDiagram = foldl removeIndex diagram removable
      let (next, removed) = recurse newDiagram
      (next, length removable + removed)

main :: IO ()
main = do
  contents <- getContents
  print $ length $ removableIndices (lines contents)

  let (_, removed) = recurse $ lines contents
  print removed
