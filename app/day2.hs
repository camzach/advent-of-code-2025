import Data.List.Split (splitOn)
import Math.NumberTheory.Logarithms (integerLog10)

digits :: Int -> Int
digits x = integerLog10 (toInteger x) + 1

isNpled :: Int -> Int -> Bool
isNpled n x = do
  let len = digits x
  let size = div len n

  case (len, mod len size) of
    (1, _) -> False
    (_, 0) -> do
      let parts = [10 ^ e | e <- [0, size .. len - 1]]
      let factor = sum parts

      mod x factor == 0
    _ -> False

isDoubled :: Int -> Bool
isDoubled = isNpled 2

parseRange :: String -> (Int, Int)
parseRange str
  | [a, b] <- splitOn "-" str = (read a, read b)
  | otherwise = error $ "Invalid range: " ++ str

main :: IO ()
main = do
  contents <- getContents

  let ranges = map parseRange $ concatMap (splitOn ",") (lines contents)

  let allids = concatMap (\(a, b) -> [a .. b]) ranges

  let badIds = filter isDoubled allids
  print $ sum badIds

  let badIds2 = filter (\x -> or [isNpled n x | n <- [2 .. digits x]]) allids
  print $ sum badIds2
