-- |
module TST.Distr (tests) where

import Control.Monad
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

import TST.Utils
import System.Random.MWC
import System.Random.MWC.Distributions


tests :: GenIO -> TestTree
tests g0 = testGroup "Distributions"
  [ testGroup "exponential"
    [ testCase "endpoints" exponentialEndpoint
    ]
  , testGroup "poisson"
    [ testCase "lambda=0" $ do
        n <- poisson 0 g0
        0 @=? n
    , testCase "poisson mean and variance of 1"   $ prop_poissonMeanAndVar 1
    , testCase "poisson mean and variance of 5"   $ prop_poissonMeanAndVar 5
    , testCase "poisson mean and variance of 40"  $ prop_poissonMeanAndVar 40 
    , testCase "poisson mean and variance of 150" $ prop_poissonMeanAndVar 150
    ]
  ]

----------------------------------------------------------------
-- Exponential
----------------------------------------------------------------

-- Check that we don't produce negative zero at both probability endpoints
exponentialEndpoint :: IO ()
exponentialEndpoint = do
  x1 <- exponential 1 (ConstGen maxBound)
  assertBool "Nonnegative 1" $ strictlyNonnegative x1
  x2 <- exponential 1 (ConstGen 0)
  assertBool "Nonnegative 2" $ strictlyNonnegative x2


----------------------------------------------------------------
-- Poisson
----------------------------------------------------------------

nSamples :: Int
nSamples = 10000

prop_poissonMeanAndVar :: Double -> IO ()
prop_poissonMeanAndVar lambda = do
  gen <- create
  ss <- replicateM nSamples $ poisson lambda gen
  let m = fromIntegral (sum ss) / fromIntegral nSamples :: Double 
  let v = (fromIntegral (sum (map (^ 2) ss)) / fromIntegral nSamples) - (m ** 2)
  assertBool 
    ("True mean and var: " ++ show lambda ++ " but estimated as " ++ show (m, v) ++ " respectively") 
    ((abs (lambda - m) / lambda < 0.025) && (abs (lambda - v) / lambda < 0.025))



----------------------------------------------------------------
-- Helpers
----------------------------------------------------------------

strictlyNonnegative :: Double -> Bool
strictlyNonnegative x
  | isNegativeZero x = False
  | otherwise        = x >= 0
