-- Part IV: linearisation (6 marks)
module MPC.Linearise where

import Data.List
import Data.Maybe

import MPC.Types
import MPC.Linear
import MPC.Model

------------------------------------------------------------------------------
-- Question 1 (2 marks)
-- Central differences with epsilon = 1e-6

jacobian :: (Vector -> Vector) -> Vector -> Matrix
jacobian h x = transpose finite_diffs
    where
        n = length x
        epp = 1e-6
        eppE= epp `mscale` identity n
        finite_diffs = (1 / (2 * epp)) `mscale` [(h (x `vadd` (eppE !! j)) `vsub` h (x `vsub` (eppE !! j))) | j <- [0..n-1]]

------------------------------------------------------------------------------
-- Question 2 (2 marks)

linearise :: Step -> Vector -> Vector -> (Matrix, Matrix, Vector)
linearise h xbar ubar = (jacXbar, jacUbar , g)
    where
        jacXbar = jacobian (flip h ubar) xbar
        jacUbar = jacobian (h xbar) ubar
        g = h xbar ubar `vsub` (jacXbar `mvmul` xbar) `vsub` (jacUbar `mvmul`ubar)

------------------------------------------------------------------------------
-- Question 3 (1 mark)

linearisePath :: Step -> [Vector] -> [Vector] -> [(Matrix, Matrix, Vector)]
linearisePath h xs us = zipWith (linearise h) xs us

------------------------------------------------------------------------------
-- Question 4 (1 mark)

shiftGuess :: [a] -> [a]
shiftGuess xs = tail xs ++ [last xs]
