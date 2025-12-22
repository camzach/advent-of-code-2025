import Data.List (find, sortOn)
import Data.List.Split (splitOn)
import Data.Maybe (fromJust, listToMaybe)
import qualified Data.Ord

type Coord = (Int, Int)

type Edge = (Coord, Coord)

rectSize :: (Coord, Coord) -> Int
rectSize ((x1, y1), (x2, y2)) = (abs (x1 - x2) + 1) * (abs (y1 - y2) + 1)

parseCoord :: String -> (Int, Int)
parseCoord line = case splitOn "," line of
  [a, b] -> (read a, read b)
  _ -> error "Invalid coordinate"

edgeIntersectsRect :: (Coord, Coord) -> Edge -> Bool
edgeIntersectsRect ((x1, y1), (x2, y2)) ((x3, y3), (x4, y4))
  | isVertical && x3 > minX && x3 < maxX = crossesTop || crossesBottom
  | isHorizontal && y3 > minY && y3 < maxY = crossesLeft || crossesRight
  | otherwise = False
  where
    minX = min x1 x2
    maxX = max x1 x2
    minY = min y1 y2
    maxY = max y1 y2
    crossesTop = min y3 y4 <= minY && max y3 y4 > minY
    crossesBottom = min y3 y4 < maxY && max y3 y4 >= maxY
    crossesLeft = min x3 x4 <= minX && max x3 x4 > minX
    crossesRight = min x3 x4 < maxX && max x3 x4 >= maxX
    isVertical = x3 == x4
    isHorizontal = y3 == y4

main :: IO ()
main = do
  contents <- getContents

  let parsedCoords = map parseCoord $ lines contents

  let sortedRects = sortOn (Data.Ord.Down . rectSize) ([(a, b) | a <- parsedCoords, b <- parsedCoords, a < b])

  print $ rectSize $ fromJust $ listToMaybe sortedRects

  let edges = zip parsedCoords (drop 1 $ cycle parsedCoords)
      goodRect = fromJust $ find (\rect -> not $ any (edgeIntersectsRect rect) edges) sortedRects

  print $ rectSize goodRect
