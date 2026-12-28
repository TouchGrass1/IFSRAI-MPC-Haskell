{-# LANGUAGE ExistentialQuantification #-}
-- A small exam-style test harness. Each failing or unimplemented test is
-- reported on its own; an `undefined` in one function does not stop the rest.
module IC.TestSuite
  ( Approx (..)
  , TestCase
  , (==>)
  , runTests
  ) where

import Control.Exception
import Control.Monad
import System.Exit

-- Approximate equality: doubles agree to a relative tolerance of 1e-5,
-- loose enough for the 6-significant-figure values printed in the spec.
class Approx a where
  (~~) :: a -> a -> Bool

instance Approx Double where
  a ~~ b = abs (a - b) <= 1e-5 * max 1 (max (abs a) (abs b))

instance Approx Int where
  (~~) = (==)

instance Approx Bool where
  (~~) = (==)

instance Approx a => Approx [a] where
  xs ~~ ys = length xs == length ys && and (zipWith (~~) xs ys)

instance Approx a => Approx (Maybe a) where
  Just a  ~~ Just b  = a ~~ b
  Nothing ~~ Nothing = True
  _       ~~ _       = False

instance (Approx a, Approx b) => Approx (a, b) where
  (a, b) ~~ (c, d) = a ~~ c && b ~~ d

instance (Approx a, Approx b, Approx c) => Approx (a, b, c) where
  (a, b, c) ~~ (d, e, f) = a ~~ d && b ~~ e && c ~~ f

data TestCase = forall a. (Show a, Approx a) => TestCase String a a

infix 0 ==>
-- "description" ==> (actual, expected)
(==>) :: (Show a, Approx a) => String -> (a, a) -> TestCase
name ==> (actual, expected) = TestCase name actual expected

data Outcome = Pass | Fail String

runCase :: TestCase -> IO Outcome
runCase (TestCase name actual expected) = do
  r <- try (evaluate (actual ~~ expected)) :: IO (Either SomeException Bool)
  case r of
    Right True  -> return Pass
    Right False -> do
      shown <- try (evaluate (length s `seq` s)) :: IO (Either SomeException String)
      return (Fail (name ++ "\n      expected: " ++ show expected
                         ++ "\n      got:      " ++ either (const "<exception while showing>") id shown))
      where s = show actual
    Left e -> return (Fail (name ++ "\n      exception: " ++ firstLine (show e)))
  where firstLine = takeWhile (/= '\n')

-- Runs every group, prints a summary per question, and exits with failure if any test fails.
runTests :: [(String, [TestCase])] -> IO ()
runTests groups = do
  results <- forM groups $ \(title, cases) -> do
    outcomes <- mapM runCase cases
    let fails = [m | Fail m <- outcomes]
        passed = length cases - length fails
    putStrLn (title ++ ": " ++ show passed ++ " / " ++ show (length cases) ++ " passed")
    mapM_ (putStrLn . ("    FAIL " ++)) fails
    return (passed, length cases)
  let (p, t) = (sum (map fst results), sum (map snd results))
  putStrLn ("\nTotal: " ++ show p ++ " / " ++ show t ++ " tests passed")
  when (p /= t) exitFailure
