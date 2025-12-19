import Data.Array

type Pos = (Int, Int)

type Grid a = Array Pos a

neighbors :: Grid a -> Pos -> [Pos]
neighbors grid (y, x) = filter inBounds candidates
  where
    candidates = [(y + dy, x + dx) | dy <- [-1 .. 1], dx <- [-1 .. 1], (dy, dx) /= (0, 0)]
    ((sy, sx), (ey, ex)) = bounds grid
    inBounds (x', y') = x' >= sy && x' <= ey && y' >= sx && y' <= ex

countNeighbors :: Grid Char -> Grid Int
countNeighbors grid =
  accumArray (+) 0 (bounds grid) increments
  where
    rolls = [pos | pos <- indices grid, grid ! pos == '@']
    increments = [(n, 1) | pos <- rolls, n <- neighbors grid pos]

removablePositions :: Grid Char -> [Pos]
removablePositions grid =
  [ pos
  | pos <- indices grid,
    grid ! pos == '@',
    neighborCounts ! pos < 4
  ]
  where
    neighborCounts = countNeighbors grid

recurse :: Grid Char -> (Grid Char, Int)
recurse grid =
  if null removable
    then (grid, 0)
    else
      let newGrid = foldl (\grid' pos -> (//) grid' [(pos, '.')]) grid removable
          (next, removed) = recurse newGrid
       in (next, length removable + removed)
  where
    removable = removablePositions grid

main :: IO ()
main = do
  contents <- getContents
  let rows = lines contents
  let grid = listArray ((0, 0), (length rows - 1, length (last rows) - 1)) (concat rows)

  print $ length $ removablePositions grid

  let (_, removed) = recurse grid
  print removed
