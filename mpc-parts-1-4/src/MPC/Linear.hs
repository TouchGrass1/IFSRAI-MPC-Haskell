-- Part I: linear algebra (8 marks)
module MPC.Linear where

import Data.List
import Data.Maybe

import MPC.Types

------------------------------------------------------------------------------
-- Question 1 (1 mark)

dot :: Vector -> Vector -> Double
dot v v' = sum $ zipWith (*) v v'

vadd :: Vector -> Vector -> Vector
vadd = zipWith (+)

vsub :: Vector -> Vector -> Vector
vsub = zipWith (-)

scale :: Double -> Vector -> Vector
scale c = map ((*) c)

------------------------------------------------------------------------------
-- Question 2 (2 marks)

madd :: Matrix -> Matrix -> Matrix
madd m m' = zipWith vadd m m'

mscale :: Double -> Matrix -> Matrix
mscale c = map (scale c)

mvmul :: Matrix -> Vector -> Vector
mvmul m v = map (\v' -> dot v' v) m

mmul :: Matrix -> Matrix -> Matrix
mmul m m' = transpose $ map (mvmul m) (transpose m')


identity :: Int -> Matrix
identity n = [replicate i 0 ++ [1] ++ replicate (n - i -1) 0 | i <- [0..n-1]]

zeros :: Int -> Int -> Matrix
zeros r c = replicate r (replicate c 0)

------------------------------------------------------------------------------
-- Question 3 (2 marks)

hcat :: [Matrix] -> Matrix
hcat [] = []
hcat (m:ms) = foldl' (zipWith (++)) m ms


vcat :: [Matrix] -> Matrix
vcat = concat

blockDiag :: [Matrix] -> Matrix
blockDiag ms
    = [replicate off 0 ++ r ++ replicate end 0 |
            (m, off, end) <- zipped3
            , r <- m]
    where
        widths = map (length . head) ms
        wSum = sum widths
        offSets = scanl (+) 0 widths
        endPad = map (\(w, i) -> wSum - i - w) (zip widths offSets)
        zipped3 = zip3 ms offSets endPad

diag :: Vector -> Matrix
diag v = zipWith scale v (identity $ length v)

------------------------------------------------------------------------------
-- Question 4 (1 mark)



quadForm :: Matrix -> Vector -> Double
quadForm q x = mvmul q x `dot` x

normInf :: Vector -> Double
normInf [] = 0
normInf v = maximum (map abs v)

clamp :: Ord c => c -> c -> c -> c
clamp mn mx = max mn . min mx


------------------------------------------------------------------------------
-- Question 5 (2 marks)

solveLinear :: Matrix -> Vector -> Maybe Vector
solveLinear m b = solveAug (hcat [m, transpose [b]])

solveAug :: Matrix -> Maybe Vector
solveAug [] = Just []
solveAug augM = do
    pivotX <- checkSize (normInf $ map head augM)
    let pivot = fromJust $ find (\r -> abs (head r) == pivotX) augM
    let rest = augM \\ [pivot]
    let elimFstCol = map (\row@(r:rs) -> drop 1 (vsub row (scale (r/(head pivot)) pivot))) rest
    solver pivot (solveAug elimFstCol)
    where
        checkSize :: Double -> Maybe Double
        checkSize x = if x <= 1e-12 then Nothing else Just x

        solver :: Vector -> Maybe Vector -> Maybe Vector
        solver v results = do
            res <- results
            let (front, middle, end) = tripple v
            let dotted = dot middle res
            return (((end - dotted) / front) : res)

        tripple v = ((head v), (init $ tail v), (last v))
