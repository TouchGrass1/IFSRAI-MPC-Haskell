-- Given code. Do not modify this module.
module MPC.Types where

type Vector = [Double]
type Matrix = [[Double]]          -- row-major: a list of rows, all the same length

type Point  = (Double, Double)

-- Continuous dynamics: state -> input -> time derivative of state
type Dynamics = Vector -> Vector -> Vector

-- Discrete dynamics: state -> input -> next state
type Step = Vector -> Vector -> Vector

inf :: Double
inf = 1e20                        -- stands in for infinity in constraint bounds

tolerance :: Double
tolerance = 1e-6

(~=) :: Double -> Double -> Bool
a ~= b = abs (a - b) <= tolerance * max 1 (max (abs a) (abs b))

(~~=) :: Vector -> Vector -> Bool
xs ~~= ys = length xs == length ys && and (zipWith (~=) xs ys)

-- Wraps an angle into (-pi, pi]
wrapAngle :: Double -> Double
wrapAngle a = a - 2 * pi * fromIntegral (ceiling ((a - pi) / (2 * pi)) :: Int)
