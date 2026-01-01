import Control.Monad.Memo
import Data.HashMap.Strict as HashMap (HashMap, empty, insert, lookup, lookupDefault)
import Data.HashSet as HashSet (HashSet, empty, insert, toList)

type AdjacencyList = HashMap String (HashSet String, HashSet String)

splitOnce :: (Eq a) => a -> [a] -> ([a], [a])
splitOnce delimeter list =
  let (before, after) = break (== delimeter) list
   in case after of
        [] -> (before, [])
        (_ : rest) -> (before, rest)

parseLine :: AdjacencyList -> String -> AdjacencyList
parseLine list line = finalList
  where
    (source, sinks') = splitOnce ':' line
    sinks = words sinks'
    entryOrDefault k = lookupDefault (HashSet.empty, HashSet.empty) k list
    (parents, children) = entryOrDefault source
    updatedChildren = foldl (flip HashSet.insert) children sinks
    listWithUpdatedChildren = HashMap.insert source (parents, updatedChildren) list
    updateParents (parents', children') parent =
      let newParents = HashSet.insert parent parents'
       in (newParents, children')
    finalList = foldl (\a c -> HashMap.insert c (updateParents (entryOrDefault c) source) a) listWithUpdatedChildren sinks

nPaths :: AdjacencyList -> String -> String -> Int
nPaths list start end = startEvalMemo $ nPaths' end
  where
    nPaths' :: String -> Memo String Int Int
    nPaths' end' = do
      if start == end'
        then return 1
        else do
          let parents' = maybe HashSet.empty fst (HashMap.lookup end' list)
              parents = toList parents'
          parentPaths <- mapM (memo nPaths') parents
          return $! sum parentPaths

main :: IO ()
main = do
  contents <- getContents
  let graph = foldl parseLine HashMap.empty (lines contents)

  print $ nPaths graph "you" "out"

  let svrToDac = nPaths graph "svr" "dac"
      dacToFft = nPaths graph "dac" "fft"
      fftToOut = nPaths graph "fft" "out"
      svrDacFftOut = svrToDac * dacToFft * fftToOut
      svrToFft = nPaths graph "svr" "fft"
      fftToDac = nPaths graph "fft" "dac"
      dacToOut = nPaths graph "dac" "out"
      svrFftDacOut = svrToFft * fftToDac * dacToOut

  print $ svrDacFftOut + svrFftDacOut
