-- |
module TST.Distr (tests) where

import Control.Monad
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Numeric.SpecFunctions (invErfc)

import TST.Utils
import System.Random.MWC
import System.Random.MWC.Distributions


tests :: NPerBin -> PValue -> GenIO -> TestTree
tests n_per_bin p_value g0 = testGroup "Distributions"
  [ testGroup "exponential"
    [ testCase "endpoints" exponentialEndpoint
    ]
  , testGroup "poisson"
    [ testCase "lambda=0" $ do
        n <- poisson 0 g0
        0 @=? n
    , testProperty "poisson mean and variance" $ prop_poissonMeanAndVar n_per_bin p_value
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

prop_poissonMeanAndVar :: NPerBin -> PValue -> Property
prop_poissonMeanAndVar (NPerBin n_per_bin) (PValue p_val) = property $ do
  seed <- arbitrary
  λ    <- choose (0.25, 1000)
  pure $ ioProperty $ do
    gen <- restore seed
    ks  <- replicateM n_samples $ poisson λ gen
    -- Mean-like statistic.
    --
    -- It's Poisson distributed with λ=lambda * n_samples.
    -- Normal approximation for quantiles works acceptably here
    let sum_k = fromIntegral $ sum ks
        n     = fromIntegral n_samples
        n1    = λ*n - z_num * sqrt (λ*n)
        n2    = λ*n + z_num * sqrt (λ*n)
    -- Variance-like. Again we'll use normal distribution:
    --   μ  = N·λ
    --   σ² = N·(λ + 2λ²)
    let v  = sum [ sqr (fromIntegral k - λ) | k <- ks ]
        v1 = n*λ - z_num * sqrt (n*(λ + 2 * (sqr λ)))
        v2 = n*λ + z_num * sqrt (n*(λ + 2 * (sqr λ)))
    pure
      $ counterexample ("seed   = " ++ show seed)
      $ counterexample ("lambda = " ++ show λ)
      $ counterexample ("sum(k) = " ++ show sum_k)
      $ counterexample ("var    = " ++ show v)
      $ (sum_k >= n1) && (sum_k <= n2) && (v >= v1) && (v <= v2)
  where
    n_samples = 100 * n_per_bin
    sqr x = x * x
    z_num = invErfc p_val * sqrt 2 -- Quantile for standard normal

----------------------------------------------------------------
-- Helpers
----------------------------------------------------------------

strictlyNonnegative :: Double -> Bool
strictlyNonnegative x
  | isNegativeZero x = False
  | otherwise        = x >= 0
