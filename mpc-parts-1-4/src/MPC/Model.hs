-- Part III: vehicle models (8 marks)
module MPC.Model where

import Data.List
import Data.Maybe

import MPC.Types
import MPC.Linear

------------------------------------------------------------------------------
-- Given code

data CarParams = CarParams
  { mass, inertia, lf, lr          :: Double   -- kg, kg m^2, CoG to front / rear axle (m)
  , cm1, cm2, cr0, cr2             :: Double   -- drivetrain, rolling resistance, drag
  , bF, cF, dF, bR, cR, dR         :: Double   -- simplified Pacejka coefficients, front and rear
  } deriving Show

liniger :: CarParams
liniger = CarParams
  { mass = 0.041, inertia = 27.8e-6, lf = 0.029, lr = 0.033
  , cm1 = 0.287, cm2 = 0.0545, cr0 = 0.0518, cr2 = 0.00035
  , bF = 2.579, cF = 1.2, dF = 0.192, bR = 3.3852, cR = 1.2691, dR = 0.1737 }

------------------------------------------------------------------------------
-- Question 1 (1 mark)
-- State [x, y, psi, v], input [a, delta]

kinematic :: Double -> Dynamics
-- Dynamics = Vector -> Vector -> Vector
kinematic wheelBase [x,y,psi,v] [a, delta] = [v * cos psi, v * sin psi, (v * tan delta) / wheelBase, a]

------------------------------------------------------------------------------
-- Question 2 (3 marks)
-- State [X, Y, phi, vx, vy, omega], input [d, delta]

-- (front lateral F_fy, rear lateral F_ry, rear longitudinal F_rx)
forces :: CarParams -> Vector -> Vector -> (Double, Double, Double)
forces p [_, _, _, vx, vy, omega] [d, delta] = (ffy, fry, frx)
  where
    af  = delta - atan2 (omega * lf p + vy) vx -- front slip angle
    ar  = atan2 (omega * lr p - vy) vx         -- rear slip angle
    ffy = dF p * sin (cF p * atan (bF p * af)) -- front lateral force
    fry = dR p * sin (cR p * atan (bR p * ar)) -- rear lateral force
    frx = (cm1 p - cm2 p * vx) * d - cr0 p - cr2 p * vx * vx -- rear drive force

dynamic :: CarParams -> Dynamics
dynamic p x@[_, _, phi, vx, vy, omega] u@[_, delta] =
  [ vx * cos phi - vy * sin phi -- dX/dt
  , vx * sin phi + vy * cos phi
  , omega -- yaw rate
  , (frx - ffy * sin delta + m * vy * omega) / m -- dvx/dt
  , (fry + ffy * cos delta - m * vx * omega) / m -- dvy/dt
  , (ffy * lf p * cos delta - fry * lr p) / inertia p -- domega/dt
  ]
  where
    (ffy, fry, frx) = forces p x u
    m = mass p
------------------------------------------------------------------------------
-- Question 3 (2 marks)

euler :: Double -> Dynamics -> Step
euler h f x u = x `vadd` ( h `scale` (f x u)) -- h = time step, f = derivitve, x = state space, u = input space

rk4 :: Double -> Dynamics -> Step
rk4 h f x u = x `vadd` (h6 `scale` (k1 `vadd` (2 `scale` k2) `vadd` (2 `scale` k3) `vadd` k4))
    where
        h2 = h / 2
        h6 = h / 6
        k1 = f x u
        k2 = f (x `vadd` (h2 `scale` k1)) u
        k3 = f (x `vadd` (h2 `scale` k2)) u
        k4 = f (x `vadd` (h `scale` k3)) u

------------------------------------------------------------------------------
-- Question 4 (1 mark)

-- clamp mn mx= max mn . min mx

clampVec :: Vector -> Vector -> Vector -> Vector
clampVec lo hi v = zipWith3 clamp lo hi v

------------------------------------------------------------------------------
-- Question 5 (1 mark)

simulate :: Step -> Vector -> [Vector] -> [Vector]
simulate step x0 us = scanl step x0 us
