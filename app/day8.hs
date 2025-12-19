import Data.HashSet (fromList, member, singleton, toList, unions)
import Data.List (sortBy, sortOn)
import Data.List.Split (splitOn)
import Data.Ord (comparing)
import qualified Data.Ord

type Pos = (Int, Int, Int)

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

  let sortedEdges = map fst $ sortOn snd $ [((a, b), squareDist a b) | a <- parsedCoords, b <- parsedCoords, a < b]

  let processEdge prevComponents (edgeA, edgeB) =
        if not eitherEndInSomeComponent
          then justTheseEdges : prevComponents
          else conjoinedComponents : filter (not . eitherEndInComponent) prevComponents
        where
          eitherEndInComponent component = edgeA `member` component || edgeB `member` component
          eitherEndInSomeComponent = any eitherEndInComponent prevComponents
          justTheseEdges = fromList [edgeA, edgeB]
          componentsWithAnEnd = filter eitherEndInComponent prevComponents
          conjoinedComponents = unions $ justTheseEdges : componentsWithAnEnd

  let firstThousandEdges = foldl processEdge (map singleton parsedCoords) (take 1000 sortedEdges)
  let componentSizes = sortBy (comparing Data.Ord.Down) (map (length . toList) firstThousandEdges)

  print $ product (take 3 componentSizes)

  let progressiveComponents = scanl processEdge (map singleton parsedCoords) sortedEdges
  let ((x1, _, _), (x2, _, _)) = sortedEdges !! (length (takeWhile ((> 1) . length) progressiveComponents) - 1)

  print $ x1 * x2
