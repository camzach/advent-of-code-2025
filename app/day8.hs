import Data.HashMap.Strict (HashMap, empty, fromList, insertWith, lookup, toList)
import Data.HashSet (HashSet, difference, empty, fromList, member, singleton, toList, union, unions)
import Data.List (inits, sortBy, sortOn)
import Data.List.Split (splitOn)
import Data.Maybe (mapMaybe)
import Data.Ord (comparing)
import qualified Data.Ord

type Pos = (Int, Int, Int)

type AdjacencyList = HashMap Pos (HashSet Pos)

addConnection :: AdjacencyList -> Pos -> Pos -> AdjacencyList
addConnection conns a b = (addToList a b . addToList b a) conns
  where
    addToList a' b' = insertWith union a' (Data.HashSet.fromList [b'])

expandComponent :: AdjacencyList -> HashSet Pos -> HashSet Pos
expandComponent adj component
  | null next = component
  | otherwise = expandComponent adj (next `union` component)
  where
    boxesAdjacent = mapMaybe (`Data.HashMap.Strict.lookup` adj) (Data.HashSet.toList component)
    next = difference (unions boxesAdjacent) component

findComponents :: [Pos] -> AdjacencyList -> [HashSet Pos]
findComponents allCoords adj = fst $ foldl' iterComponent ([], Data.HashSet.empty) allCoords
  where
    iterComponent (components, searched) next =
      if next `member` searched
        then (components, searched)
        else (newComponent : components, newComponent `union` searched)
      where
        newComponent = expandComponent adj (singleton next)

squareDist :: Pos -> Pos -> Int
squareDist (a, b, c) (x, y, z) = (a - x) ^ (2 :: Integer) + (b - y) ^ (2 :: Integer) + (c - z) ^ (2 :: Integer)

parseCoords :: String -> Pos
parseCoords str = case splitOn "," str of
  [a, b, c] -> (read a, read b, read c) :: Pos
  _ -> (0, 0, 0)

main :: IO ()
main = do
  contents <- getContents

  let parsedCoords = map parseCoords (lines contents)

  let distMap = sortOn snd $ Data.HashMap.Strict.toList $ Data.HashMap.Strict.fromList [((a, b), squareDist a b) | a <- parsedCoords, b <- parsedCoords, a /= b, a < b]

  let thousandNearest = take 1000 distMap
  let buildAdjacency = foldl (\adj ((a, b), _) -> addConnection adj a b) Data.HashMap.Strict.empty

  let adjacency = buildAdjacency thousandNearest

  let components = findComponents parsedCoords adjacency
  let componentSizes = sortBy (comparing Data.Ord.Down) (map (length . Data.HashSet.toList) components)

  print $ product (take 3 componentSizes)

  let lst = subtract 1 . length $ takeWhile (\comps -> length comps > 1) $ map (findComponents parsedCoords . buildAdjacency) (inits distMap)

  let (((xa, _, _), (xb, _, _)), _) = distMap !! lst
  print $ xa * xb
