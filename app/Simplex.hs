module Simplex (Tableau (..), branchBound, initializeTableau, rowReduce, solve, step, solveWithSteps, Constraint (..)) where

import Control.Monad (when, zipWithM)
import Control.Monad.State (State, evalState, get, put)
import Data.Array
import Data.List
import Data.Ord (comparing)
import Data.Ratio (denominator)
import Text.Printf
import Prelude hiding (EQ)

data Constraint = GE [Int] Int | LE [Int] Int | EQ [Int] Int deriving (Show)

constraintCoefficients :: Constraint -> [Int]
constraintCoefficients c = case c of
  GE coeffs _ -> coeffs
  LE coeffs _ -> coeffs
  EQ coeffs _ -> coeffs

constraintTarget :: Constraint -> Int
constraintTarget c = case c of
  GE _ target -> target
  LE _ target -> target
  EQ _ target -> target

initializeTableau :: [Constraint] -> Tableau
initializeTableau constraints = foldl (\t n -> rowReduce n (firstArtificialIndex + n) t) initialTableau [0 .. length constraints - 1]
  where
    nVars =
      maximum $
        map
          (length . constraintCoefficients)
          constraints
    rows' = buildTableauRows constraints
    (_, (nRows, nCols)) = bounds rows'
    firstArtificialIndex = nCols - length constraints + 1
    initialTableau =
      Tableau
        { basis = listArray (0, nRows) [nCols - length constraints + 1 .. nCols],
          rows = rows',
          pRow = listArray (0, nCols) $ replicate nVars 1 ++ replicate (nCols - nVars - length constraints + 1) 0 ++ replicate (length constraints) 100,
          targetCol = listArray (0, nRows) $ map (fromIntegral . constraintTarget) constraints
        }

buildTableauRows :: [Constraint] -> Array (Int, Int) Rational
buildTableauRows constraints = rows'
  where
    nVars =
      maximum $
        map
          (length . constraintCoefficients)
          constraints
    needsSlack c = case c of EQ {} -> False; _ -> True
    nSlackVars = length $ filter needsSlack constraints
    nConstraints = length constraints
    padCoeffs constraint =
      let coeffs = map fromIntegral $ constraintCoefficients constraint
       in coeffs ++ replicate (nVars - length coeffs) 0
    zipIter :: Int -> Constraint -> State Int [Rational]
    zipIter i c =
      do
        slackOffset <- get
        let slackVal = case c of
              GE {} -> -1
              LE {} -> 1
              EQ {} -> 0
            slackList =
              if slackVal == 0
                then
                  replicate nSlackVars 0
                else
                  replicate slackOffset 0 ++ [slackVal] ++ replicate (nSlackVars - slackOffset - 1) 0
            artificialList = replicate i 0 ++ [1] ++ replicate (nConstraints - i - 1) 0
        when (slackVal /= 0) $ put (slackOffset + 1)
        return $ padCoeffs c ++ slackList ++ artificialList
    rows' = listArray ((0, 0), (nConstraints - 1, nVars + nSlackVars + nConstraints - 1)) $ concat $ evalState (zipWithM zipIter [0 ..] constraints) 0

data Tableau = Tableau
  { basis :: Array Int Int,
    rows :: Array (Int, Int) Rational,
    targetCol :: Array Int Rational,
    pRow :: Array Int Rational
  }

rowReduceInternal :: Int -> Int -> Tableau -> Tableau
rowReduceInternal
  pivotRow
  pivotCol
  Tableau
    { basis = basis',
      rows = rows',
      targetCol = targetCol',
      pRow = pRow'
    } =
    Tableau {basis = newBasis, rows = newRows, targetCol = newTargetCol, pRow = newPRow}
    where
      (_, (height, width)) = bounds rows'
      newBasis = basis' // [(pivotRow, pivotCol)]
      rowOperation source target coefficient = [((target, x), rows' ! (target, x) + coefficient * rows' ! (source, x)) | x <- [0 .. width]]
      targetYs = [y | y <- [0 .. height], y /= pivotRow, rows' ! (y, pivotCol) /= 0]
      pivotVal = rows' ! (pivotRow, pivotCol)
      rowOps =
        concat
          [ rowOperation pivotRow y coeff
          | y <- targetYs,
            let currVal = rows' ! (y, pivotCol)
                coeff = (-(currVal / pivotVal))
          ]
      pivotRowDivision = [((pivotRow, x), currVal / pivotVal) | x <- [0 .. width], let currVal = rows' ! (pivotRow, x)]
      newRows = rows' // (rowOps ++ pivotRowDivision)
      newPRow =
        pRow'
          // [ (x, currVal + coeff * sourceVal)
             | x <- [0 .. width],
               let currVal = pRow' ! x
                   sourceVal = rows' ! (pivotRow, x)
                   pivotColVal = pRow' ! pivotCol
                   coeff = -(pivotColVal / pivotVal)
             ]
      targetColOps =
        [ (y, currVal + coeff * sourceVal)
        | y <- targetYs,
          let currVal = targetCol' ! y
              sourceVal = targetCol' ! pivotRow
              pivotColVal = rows' ! (y, pivotCol)
              coeff = -(pivotColVal / pivotVal)
        ]
      targetColDivision = [(pivotRow, targetCol' ! pivotRow / pivotVal)]
      newTargetCol = targetCol' // (targetColOps ++ targetColDivision)

rowReduce :: Int -> Int -> Tableau -> Tableau
-- rowReduce row col tableau = trace (show tableau ++ "\nRow " ++ show row ++ " Col " ++ show col) $ rowReduceInternal row col tableau
rowReduce = rowReduceInternal

step :: Tableau -> Tableau
step
  tab@Tableau
    { rows = rows',
      targetCol = targetCol',
      pRow = pRow'
    } = rowReduce minRatioIndex minColIndex tab
    where
      (_, (height, _)) = bounds rows'
      minColIndex = minimumBy (\a b -> (pRow' ! a) `compare` (pRow' ! b)) (indices pRow')
      colValues = [rows' ! (y, minColIndex) | y <- [0 .. height]]
      ratios = zipWith (\a b -> if b > 0 then Just $ a / b else Nothing) (elems targetCol') colValues
      validRatios = [(i, r) | (i, Just r) <- zip [0 ..] ratios, r >= 0]
      isUnbounded = null validRatios
      minRatioIndex
        | isUnbounded = error "unbounded"
        | otherwise = fst $ minimumBy (comparing snd) validRatios

solveWithSteps :: Tableau -> [Tableau]
solveWithSteps tableau = takeWhileIncl (not . isOptimal) (iterate step tableau)
  where
    isOptimal tab = all (>= 0) (pRow tab)
    takeWhileIncl p xs = let (prefix, suffix) = span p xs in prefix ++ take 1 suffix

solve :: Tableau -> Tableau
solve tableau
  | all (>= 0) $ pRow tableau = tableau
  | otherwise = solve $ step tableau

branchBound :: [Constraint] -> (Int, Tableau)
branchBound constraints
  | isInfeasible = (maxBound :: Int, finalTableau)
  | otherwise = case fractionalVars of
      [] ->
        let finalValue = sum $ map snd $ filter (\(i, _) -> i < nVars) $ zip (elems $ basis finalTableau) (elems $ targetCol finalTableau)
         in (floor finalValue, finalTableau)
      (idx, val) : _ ->
        let coeffs = replicate idx 0 ++ [1] ++ replicate (nVars - idx - 1) 0
            lessthanProblem = LE coeffs (floor val) : constraints
            greaterthanProblem = GE coeffs (ceiling val) : constraints
         in minimumBy (comparing fst) [branchBound lessthanProblem, branchBound greaterthanProblem]
  where
    nVars = maximum $ map (length . constraintCoefficients) constraints
    tableauAfterInit = initializeTableau constraints
    finalTableau = solve tableauAfterInit
    (_, (_, nCols)) = bounds (rows tableauAfterInit)
    nConstraints = length constraints
    firstArtificialIndex = nCols - nConstraints + 1
    isInfeasible =
      any (\(b_idx, val) -> b_idx >= firstArtificialIndex && val > 0) (zip (elems $ basis finalTableau) (elems $ targetCol finalTableau))
    fractionalVars =
      filter
        (\(i, v) -> i < nVars && denominator v /= 1)
        (zip (elems $ basis finalTableau) (elems $ targetCol finalTableau))

instance Show Tableau where
  show tab = intercalate "\n" $ finalRows ++ [joinRow (" ", pRow', " ")]
    where
      (_, (height, width)) = bounds $ rows tab
      showFrac = printf "%.2f" . (fromRational :: Rational -> Double)
      rows' = [intercalate "\t" [showFrac $ rows tab ! (y, x) | x <- [0 .. width]] | y <- [0 .. height]]
      pRow' = intercalate "\t" [showFrac $ pRow tab ! x | x <- [0 .. width]]
      targetCol' = map showFrac $ elems $ targetCol tab
      basis' = map show $ elems $ basis tab
      tuples = zip3 basis' rows' targetCol'
      joinRow (b, r, t) = b ++ "\t|\t" ++ r ++ "\t|\t" ++ t
      finalRows = map joinRow tuples
