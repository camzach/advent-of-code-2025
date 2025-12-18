import Data.Array

type Pos = (Int, Int)

type Grid a = Array Pos a

neighbors :: Grid a -> Pos -> [Pos]
neighbors grid (x, y) = filter inBounds candidates
  where
    candidates = [(x + dx, y + dy) | dx <- [-1 .. 1], dy <- [-1 .. 1], (dx, dy) /= (0, 0)]
    ((sx, sy), (ex, ey)) = bounds grid
    inBounds (x', y') = x' >= sx && x' <= ex && y' >= sy && y' <= ey

countNeighbors :: Grid Char -> Grid Int
countNeighbors grid =
  accumArray (+) 0 (bounds grid) increments
  where
    rolls = [pos | pos <- indices grid, grid ! pos == '@']
    increments = [(n, 1) | pos <- rolls, n <- neighbors grid pos]

removablePositions :: Grid Char -> [Pos]
removablePositions grid = do
  let neighborCounts = countNeighbors grid
  [ pos
    | pos <- indices grid,
      grid ! pos == '@',
      neighborCounts ! pos < 4
    ]

recurse :: Grid Char -> (Grid Char, Int)
recurse grid = do
  let removable = removablePositions grid
  if null removable
    then (grid, 0)
    else do
      let newGrid = foldl (\grid' pos -> (//) grid' [(pos, '.')]) grid removable
      let (next, removed) = recurse newGrid
      (next, length removable + removed)

main :: IO ()
main = do
  contents <- getContents
  let rows = lines contents
  let grid = listArray ((0, 0), (length rows - 1, length (last rows) - 1)) (concat rows)

  print $ length $ removablePositions grid

  let (_, removed) = recurse grid
  print removed
