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
jacobian = undefined

------------------------------------------------------------------------------
-- Question 2 (2 marks)

linearise :: Step -> Vector -> Vector -> (Matrix, Matrix, Vector)
linearise = undefined

------------------------------------------------------------------------------
-- Question 3 (1 mark)

linearisePath :: Step -> [Vector] -> [Vector] -> [(Matrix, Matrix, Vector)]
linearisePath = undefined

------------------------------------------------------------------------------
-- Question 4 (1 mark)

shiftGuess :: [a] -> [a]
shiftGuess = undefined
