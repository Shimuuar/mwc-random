-- |
module TST.Distr (tests) where

import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import TST.Utils
import System.Random.MWC.Distributions


tests :: TestTree
tests = testGroup "Distributions"
  [ testGroup "exponential"
    [ testCase "endpoints" exponentialEndpoint
    ]
  ]


-- With the uniform word at maxBound the uniform double is exactly 1,
-- and the endpoint of the exponential distribution is +0
exponentialEndpoint :: IO ()
exponentialEndpoint = do
  x1 <- exponential 1 (ConstGen maxBound)
  assertBool "Nonnegative 1" $ strictlyNonnegative x1
  x2 <- exponential 1 (ConstGen 0)
  assertBool "Nonnegative 2" $ strictlyNonnegative x2





----------------------------------------------------------------
-- Helpers
----------------------------------------------------------------


strictlyNonnegative :: Double -> Bool
strictlyNonnegative x
  | isNegativeZero x = False
  | otherwise        = x >= 0
