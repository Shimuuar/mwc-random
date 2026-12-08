{-# LANGUAGE LambdaCase   #-}
{-# LANGUAGE ViewPatterns #-}
-- |
module TST.Distr (tests) where

import Control.Monad
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as MVU
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Numeric.SpecFunctions (invErfc,incompleteGamma,logFactorial,logChoose,log1p)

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
    , testProperty "mean and variance" $ prop_poissonMeanAndVar n_per_bin p_value
    , testProperty "PMF" $ prop_Poisson_PMF n_per_bin p_value
    ]
  , testGroup "binomial"
    [ testProperty "PMF" $ prop_binomial_PMF n_per_bin p_value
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

-- Likelihood ratio test for Poisson distribution. We build histogram
-- by moving all values >λ+2σ into overflow bin.
prop_Poisson_PMF :: NPerBin -> PValue -> Property
prop_Poisson_PMF n_per_bin p_val = property $ do
  lam  <- choose (0, 100.0)                     -- Poisson rate
  let max_n = ceiling $ lam + 2 * sqrt lam -- Maximum histogram bin
  pure $ counterexample ("lambda = " ++ show lam)
       $ chi2test n_per_bin p_val
          (max_n + 1)
          (fmap (min max_n) . poisson lam)
          (\case
              k | k == max_n -> logComlCdfPoisson lam k
                | otherwise  -> logProbPoisson    lam k
          )



----------------------------------------------------------------
-- Binomial
----------------------------------------------------------------

-- Apply likelihood ratio test to binomial generator.
prop_binomial_PMF :: NPerBin -> PValue -> Property
prop_binomial_PMF n_per_bin p_val = property $ do
  p       <- choose (0, 1.0) -- Success probability
  n_trial <- choose (2, 100) -- Number of trials in binomial distribution
  pure $ counterexample ("p     = " ++ show p)
       $ counterexample ("N     = " ++ show n_trial)
       $ chi2test n_per_bin p_val
           (n_trial+1)
           (binomial n_trial p)
           (logProbBinomial n_trial p)



----------------------------------------------------------------
-- Helpers
----------------------------------------------------------------

chi2test :: NPerBin
         -> PValue
         -> Int               -- N of bins
         -> (GenIO -> IO Int) -- Generator
         -> (Int -> Double)   -- bin probability
         -> Property
chi2test (NPerBin n_per_bin) (PValue p_val) n_bin gen logPMF = property $ do
  seed <- arbitrary
  pure $ ioProperty $ do
    g    <- restore seed
    hist <- do
      buf <- MVU.new n_bin
      replicateM_ n_samples $
        MVU.modify buf (+(1::Int)) =<< gen g
      U.unsafeFreeze buf
    -- Here we compute twice log of likelihood ratio. Alternative
    -- hypothesis is some distribution which fits data perfectly
    --
    -- Asymtotically it's ditributed as χ² with N[bin]-1 degrees of
    -- freedom
    let likelihood _ 0
          = 0
        likelihood k (fromIntegral -> n_obs)
          = n_obs * (log (n_obs / n_samples') - logPMF k)
    let logL = 2 * U.sum (U.imap likelihood hist)
    let significance = 1 - cumulativeChi2 (n_bin - 1) logL
    pure $ counterexample "----"
         $ counterexample ("N[bin] = " ++ show n_bin)
         $ counterexample ("p-val  = " ++ show significance)
         $ counterexample ("chi2   = " ++ show logL)
         $ significance > p_val
  where
    n_samples  = n_bin * n_per_bin
    n_samples' = fromIntegral n_samples


strictlyNonnegative :: Double -> Bool
strictlyNonnegative x
  | isNegativeZero x = False
  | otherwise        = x >= 0

-- Logarithm of probability for binomial distribution
logProbBinomial :: Int -> Double -> Int -> Double
logProbBinomial n p k
  = logChoose n k + log p * k' + log1p (-p) * nk'
  where
    k'  = fromIntegral k
    nk' = fromIntegral $ n - k

logProbPoisson :: Double -> Int -> Double
logProbPoisson lam i = log lam * fromIntegral i - logFactorial i - lam

logComlCdfPoisson :: Double -> Int -> Double
logComlCdfPoisson lam i = log $ incompleteGamma (fromIntegral (i :: Int)) lam

    
cumulativeChi2 :: Int -> Double -> Double
cumulativeChi2 (fromIntegral -> ndf) x
  | x <= 0    = 0
  | otherwise = incompleteGamma (ndf/2) (x/2)
