-- Part II: track geometry (10 marks)
module MPC.Track where

import Data.List
import Data.Maybe
import Data.Fixed (mod')

import MPC.Types
import MPC.Linear

------------------------------------------------------------------------------
-- Given code

data Track = Track
  { centre    :: [Point]   -- at least 3 distinct points, in driving order; the last joins back to the first
  , halfWidth :: Double    -- metres from the centre line to each border
  } deriving Show

-- A half-space { p | normal . p <= offset } in the (x, y) plane
data HalfSpace = HalfSpace { normal :: Vector, offset :: Double }
  deriving Show

square :: Track
square = Track [(0,0), (10,0), (10,10), (0,10)] 1

------------------------------------------------------------------------------
-- Question 1 (2 marks)

distance :: Point -> Point -> Double
distance (x1,y1) (x2,y2) = sqrt ((x1 - x2)**2 + (y1 - y2)**2)

segments :: Track -> [(Point, Point)]
segments t = zip ps (tail ps ++ [head ps])
  where ps = centre t

cumulative :: Track -> [Double]
cumulative = scanl (+) 0 . map (uncurry distance) . segments

trackLength :: Track -> Double
trackLength = sum . map (uncurry distance) . segments

------------------------------------------------------------------------------
-- Question 2 (2 marks)

lerp :: Point -> Point -> Double -> Point
lerp (x1, y1) (x2, y2) mu = (x1 + mu * (x2 - x1), y1 + mu * (y2 - y1))


locate :: Track -> Double -> (Double, Double, (Point, Point))
locate t theta = (arcL, arcL0, seg)
    where
        candidates = zip (cumulative t) (segments t)
        arcL = theta `mod'` trackLength t
        (arcL0, seg) = last (takeWhile ((<= arcL) . fst) candidates)

pointAt :: Track -> Double -> Point
pointAt t theta = lerp p1 p2 mu
    where
        (s, s0, (p1, p2)) = locate t theta
        mu = (s - s0) / distance p1 p2

------------------------------------------------------------------------------
-- Question 3 (1 mark)

headingAt :: Track -> Double -> Double
headingAt t theta = atan2 (y2 - y1) (x2 - x1)
  where (_, _, ((x1, y1), (x2, y2))) = locate t theta

------------------------------------------------------------------------------
-- Question 4 (3 marks)

project :: Track -> Point -> Double
project t p = arcL
    where
        candidates = zipWith closest (cumulative t) (segments t)
        sortedCands = sortOn fst candidates
        (_, arcL) = head sortedCands

        -- (distance from p to the closest point on the segment, arc length of that point)
        closest s0 (a, b) = (distance p (vToP vQ), s0 + uClamped * len)
            where
                vP = pToV p
                vA = pToV a
                vB = pToV b
                len = distance a b
                u = (vP `vsub` vA) `dot` (vB `vsub` vA) / len**2
                vQ = vA `vsub` (uClamped `scale` (vA `vsub` vB))
                uClamped = clamp 0 1 u

                clamp mn mx = max mn . min mx

        pToV :: Point -> Vector
        pToV (x,y) = [x,y]
        vToP :: Vector -> Point
        vToP [x,y] = (x,y)
------------------------------------------------------------------------------
-- Question 5 (1 mark)

contouringLag :: Track -> Double -> Point -> (Double, Double)
contouringLag t theta (x,y) = (ec, el)
    where
        (xref, yref) = pointAt t theta
        ang = headingAt t theta
        dx = x - xref
        dy = y - yref
        cos0 = cos ang
        sin0 = sin ang

        ec =   sin0 * dx - cos0 * dy
        el = - cos0 * dx - sin0 * dy

------------------------------------------------------------------------------
-- Question 6 (1 mark)

borders :: Track -> Double -> [HalfSpace]
borders t theta = [HalfSpace nRight (hw + c), HalfSpace nLeft (hw - c)]
  where
    hw           = halfWidth t
    (xref, yref) = pointAt t theta
    ang          = headingAt t theta
    nRight       = [sin ang, - cos ang]
    nLeft        = map negate nRight
    c            = nRight `dot` [xref, yref]
