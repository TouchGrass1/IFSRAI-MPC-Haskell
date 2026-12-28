-- Tests for Parts I to IV. Run with:  cabal test   (or  cabal repl tests,  then  main)
module Main where

import IC.TestSuite

import MPC.Types
import MPC.Linear
import MPC.Track
import MPC.Model
import MPC.Linearise

instance Approx HalfSpace where
  HalfSpace n b ~~ HalfSpace n' b' = n ~~ n' && b ~~ b'

main :: IO ()
main = runTests
  [ -- Part I --------------------------------------------------------------
    ("I.1 vector operations",
      [ "dot [1,2,3] [4,5,6]"   ==> (dot [1,2,3] [4,5,6], 32)
      , "dot [] []"             ==> (dot [] [], 0)
      , "vadd [1,2] [3,4]"      ==> (vadd [1,2] [3,4], [4,6])
      , "vsub [5,5] [1,2]"      ==> (vsub [5,5] [1,2], [4,3])
      , "scale 2 [1,-1.5]"      ==> (scale 2 [1,-1.5], [2,-3])
      ])
  , ("I.2 matrix operations",
      [ "mmul 2x2"              ==> (mmul [[1,2],[3,4]] [[5,6],[7,8]], [[19,22],[43,50]])
      , "mmul 1x3 by 3x1"       ==> (mmul [[1,2,3]] [[1],[1],[1]], [[6]])
      , "mmul 2x1 by 1x2"       ==> (mmul [[1],[2]] [[3,4]], [[3,4],[6,8]])
      , "mvmul"                 ==> (mvmul [[1,2],[3,4]] [1,1], [3,7])
      , "madd"                  ==> (madd [[1,2],[3,4]] [[1,1],[1,1]], [[2,3],[4,5]])
      , "mscale"                ==> (mscale 0.5 [[2,4],[6,8]], [[1,2],[3,4]])
      , "identity 2"            ==> (identity 2, [[1,0],[0,1]])
      , "identity 0"            ==> (identity 0, [])
      , "zeros 2 3"             ==> (zeros 2 3, [[0,0,0],[0,0,0]])
      ])
  , ("I.3 block constructors",
      [ "hcat"                  ==> (hcat [[[1],[2]], [[3,4],[5,6]]], [[1,3,4],[2,5,6]])
      , "vcat"                  ==> (vcat [[[1,2]], [[3,4],[5,6]]], [[1,2],[3,4],[5,6]])
      , "blockDiag"             ==> (blockDiag [[[1]], [[2,3],[4,5]]], [[1,0,0],[0,2,3],[0,4,5]])
      , "blockDiag rectangular" ==> (blockDiag [[[1,2]], [[3]]], [[1,2,0],[0,0,3]])
      , "blockDiag three"       ==> (blockDiag [[[1]], [[2]], [[3]]], [[1,0,0],[0,2,0],[0,0,3]])
      , "diag"                  ==> (diag [2,3], [[2,0],[0,3]])
      ])
  , ("I.4 quadratic form and norm",
      [ "quadForm diagonal"     ==> (quadForm [[2,0],[0,3]] [1,2], 14)
      , "quadForm full"         ==> (quadForm [[1,2],[2,1]] [1,-1], -2)
      , "normInf"               ==> (normInf [1,-4,2], 4)
      , "normInf []"            ==> (normInf [], 0)
      ])
  , ("I.5 solveLinear",
      [ "diagonal"              ==> (solveLinear [[2,0],[0,4]] [2,8], Just [1,2])
      , "needs a row swap"      ==> (solveLinear [[0,1],[1,0]] [3,4], Just [4,3])
      , "singular"              ==> (solveLinear [[1,2],[2,4]] [1,1], Nothing)
      , "3x3"                   ==> (solveLinear [[2,1,-1],[-3,-1,2],[-2,1,2]] [8,-11,-3], Just [2,3,-1])
      , "tridiagonal 3x3"       ==> (solveLinear [[4,1,0],[1,4,1],[0,1,4]] [5,6,5], Just [1,1,1])
      ])

    -- Part II -------------------------------------------------------------
  , ("II.1 lengths",
      [ "distance"              ==> (distance (0,0) (3,4), 5)
      , "segments square"       ==> (segments square,
                                      [((0,0),(10,0)),((10,0),(10,10)),((10,10),(0,10)),((0,10),(0,0))])
      , "cumulative square"     ==> (cumulative square, [0,10,20,30,40])
      , "trackLength square"    ==> (trackLength square, 40)
      , "trackLength triangle"  ==> (trackLength (Track [(0,0),(3,0),(3,4)] 1), 12)
      ])
  , ("II.2 pointAt",
      [ "pointAt 15"            ==> (pointAt square 15, (10,5))
      , "pointAt 45 wraps"      ==> (pointAt square 45, (5,0))
      , "pointAt (-5) wraps"    ==> (pointAt square (-5), (0,5))
      , "pointAt 0"             ==> (pointAt square 0, (0,0))
      , "pointAt 40"            ==> (pointAt square 40, (0,0))
      , "pointAt 22.5"          ==> (pointAt square 22.5, (7.5,10))
      ])
  , ("II.3 headingAt",
      [ "headingAt 5"           ==> (headingAt square 5, 0)
      , "headingAt 10 (vertex)" ==> (headingAt square 10, pi / 2)
      , "headingAt 25"          ==> (headingAt square 25, pi)
      , "headingAt 35"          ==> (headingAt square 35, -pi / 2)
      ])
  , ("II.4 project",
      [ "project (5,0.5)"       ==> (project square (5, 0.5), 5)
      , "project (11,5)"        ==> (project square (11, 5), 15)
      , "project (-3,-3)"       ==> (project square (-3, -3), 0)
      , "project (5,9.2)"       ==> (project square (5, 9.2), 25)
      , "project (-0.5,8)"      ==> (project square (-0.5, 8), 32)
      ])
  , ("II.5 contouringLag",
      [ "right of and ahead"    ==> (contouringLag square 5 (6, -0.5), (0.5, -1))
      , "left of and behind"    ==> (contouringLag square 15 (9, 4), (-1, 1))
      ])
  , ("II.6 borders",
      [ "borders 5"             ==> (borders square 5, [HalfSpace [0,-1] 1, HalfSpace [0,1] 1])
      , "borders 15"            ==> (borders square 15, [HalfSpace [1,0] 11, HalfSpace [-1,0] (-9)])
      ])

    -- Part III ------------------------------------------------------------
  , ("III.1 kinematic",
      [ "straight, accelerating" ==> (kinematic 0.33 [0,0,0,2] [1,0], [2,0,0,1])
      , "turning"               ==> (kinematic 1 [0,0,pi/2,2] [0, atan 0.5], [0,2,1,0])
      ])
  , ("III.2 dynamic",
      [ "forces, straight"      ==> (forces liniger [0,0,0,1,0,0] [0.5,0], (0, 0, 0.0641))
      , "forces, steering"      ==> (forces liniger [0,0,0,1,0,0] [0.5,0.1], (0.0572679, 0, 0.0641))
      , "dynamic, straight"     ==> (dynamic liniger [0,0,0,1,0,0] [0.5,0], [1,0,0,1.563414634146341,0,0])
      , "dynamic, steering"     ==> (dynamic liniger [0,0,0,1,0,0] [0.5,0.1],
                                      [1,0,0,1.4239694796249471,1.3898002716611746,59.441457662055264])
      ])
  , ("III.3 integrators",
      [ "euler"                 ==> (euler 0.1 (kinematic 0.33) [0,0,0,2] [1,0], [0.2,0,0,2.1])
      , "rk4 exact quadratic"   ==> (rk4 0.1 (kinematic 0.33) [0,0,0,2] [1,0], [0.205,0,0,2.1])
      , "rk4 turning"           ==> (rk4 0.5 (kinematic 0.33) [0,0,0,1] [0,0.1],
                                      [0.4980764201106147,0.03793242623853397,0.15202223043250082,1])
      ])
  , ("III.4 clampVec",
      [ "clampVec"              ==> (clampVec [-1,-0.4] [1,0.4] [2,-0.1], [1,-0.1])
      , "clampVec below"        ==> (clampVec [0] [1] [-5], [0])
      ])
  , ("III.5 simulate",
      [ "two Euler steps"       ==> (simulate (euler 0.1 (kinematic 0.33)) [0,0,0,2] [[1,0],[1,0]],
                                      [[0,0,0,2],[0.2,0,0,2.1],[0.41,0,0,2.2]])
      , "no inputs"             ==> (simulate (euler 0.1 (kinematic 0.33)) [1,2,3,4] [], [[1,2,3,4]])
      ])

    -- Part IV -------------------------------------------------------------
  , ("IV.1 jacobian",
      [ "polynomial"            ==> (jacobian (\[a, b] -> [a * b, a + 2 * b]) [3, 4], [[4,3],[1,2]])
      , "scalar to scalar"      ==> (jacobian (\[x] -> [x * x * x]) [2], [[12]])
      , "2 inputs to 1 output"  ==> (jacobian (\[a, b] -> [sin a + b]) [0, 7], [[1,1]])
      ])
  , ("IV.2 linearise",
      [ "kinematic Euler step"  ==> (linearise (euler 0.1 (kinematic 0.33)) [0,0,0,2] [0,0],
                                      ( [[1,0,0,0.1],[0,1,0.2,0],[0,0,1,0],[0,0,0,1]]
                                      , [[0,0],[0,0],[0,0.6060606060606061],[0.1,0]]
                                      , [0,0,0,0] ))
      , "affine term"           ==> (linearise (\[x] [u] -> [x * x + u]) [3] [1],
                                      ([[6]], [[1]], [-9]))
      ])
  , ("IV.3 linearisePath",
      [ "length is N"           ==> (length (linearisePath (\[x] [u] -> [x * x + u]) [[1],[2],[3]] [[0],[0]]), 2)
      , "uses each pair"        ==> (map (\(a, _, _) -> a) (linearisePath (\[x] [u] -> [x * x + u]) [[1],[2],[3]] [[0],[0]]),
                                      [[[2]], [[4]]])
      ])
  , ("IV.4 shiftGuess",
      [ "shiftGuess"            ==> (shiftGuess [[1],[2],[3]], [[2],[3],[3 :: Double]])
      , "single element"        ==> (shiftGuess [[5 :: Double]], [[5]])
      ])
  ]
