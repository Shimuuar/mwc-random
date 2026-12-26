{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ImplicitParams   #-}
{-# LANGUAGE LambdaCase       #-}
{-# LANGUAGE RankNTypes       #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE ViewPatterns     #-}
-- |
module TST.Distr (tests) where

import Control.Monad
import Data.Word
import Data.Bits (finiteBitSize)
import Data.List (sort)
import qualified Data.Vector.Unboxed as U
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Numeric.SpecFunctions (erfc,invErfc,incompleteGamma,incompleteBeta,logFactorial,logChoose,log1p,expm1)

import System.Random.Stateful
import System.Random.MWC               as MWC
import System.Random.MWC.Distributions as MWC
import TST.Utils
import TST.StatTest


tests :: (CtxStatTest) => GenIO -> TestTree
tests g0 = testGroup "Distributions"
  [ testGroup "exponential"
    [ testProperty "PDF" prop_Exponential
    , testCase "endpoints" exponentialEndpoint
    ]
  , testGroup "truncated exponential"
    [ testProperty "PDF"       prop_TruncatedExponential
    , testProperty "endpoints" truncatedExponentialEndpoint
    ]
  , testGroup "poisson"
    [ testCase "lambda=0" $ do
        n <- poisson 0 g0
        0 @=? n
    , testProperty "mean and variance" $ prop_poissonMeanAndVar
    , testProperty "PMF" $ prop_Poisson_PMF
    ]
  , testGroup "geometric"
    [ testProperty "PMF" $ prop_geometric_PMF
    ]
  , testGroup "binomial"
    [ testProperty "PMF"               $ prop_binomial_PMF
    , testProperty "mean and variance" $ prop_binomialMeanAndVar
    , testProperty "beta-binomial"     $ prop_betaBinomialMean
    ]
  , testGroup "categorical"
    [ categoricalTest [1]
    , categoricalTest [1.5,  1.5]
    , categoricalTest [0.25, 0.25, 0.25, 0.25]
    , categoricalTest [0.25, 0.5,  0.25]
    , categoricalTest [1/33, 1/33, 2/33]
    , categoricalTest [0.1,  0.9]
    , categoricalTest (replicate 10 0.1)
    ]
  , testGroup "logCategorical"
    [ logCategoricalTest [1]
    , logCategoricalTest [0.5,  0.5]
    , logCategoricalTest [0.25, 0.25, 0.25, 0.25]
    , logCategoricalTest [0.25, 0.5,  0.25]
    , logCategoricalTest [1/3,  1/3,  1/3]
    , logCategoricalTest [0.1,  0.9]
    , logCategoricalTest (replicate 10 0.1)
    ]
  , testGroup "beta"
    [ testProperty "CDF" $ prop_Beta
    ]
  , testGroup "Weibull"
    [ testProperty "PDF" $ prop_Weibull
    ]
  , testGroup "StudentT"
    [ testProperty "PDF" $ prop_Student
    ]
  , testGroup "gamma"
    [ testProperty "CDF" $ prop_Gamma
    ]
  , testGroup "chiSquare"
    [ testProperty "CDF" $ prop_ChiSquare
    ]
  , testGroup "normal"
    [ testProperty "standard" $ prop_Standard
    , testProperty "normal"   $ prop_Normal
    ]
  , testGroup "uniform"
    -- Here we specifically test uniform generator implemented in this
    -- library
    [ testProperty "Word8" prop_uniformWord8
    ]
  ]

----------------------------------------------------------------
-- Uniform
----------------------------------------------------------------

prop_uniformWord8 :: CtxStatTest => Property
prop_uniformWord8 = property $ do
  a0 <- arbitrary @Word8
  b0 <- arbitrary @Word8
  let a = min a0 b0 :: Word8
      b = max a0 b0 :: Word8
      n = fromIntegral $ b - a + 1 :: Int
  pure $ counterexample ("a = " ++ show a)
       $ counterexample ("b = " ++ show b)
       $ chi2test
          n
          (fmap (\i -> fromIntegral (i - a)) . MWC.uniformR (a, b))
          (\_ -> 1 / fromIntegral n)


----------------------------------------------------------------
-- Exponential
----------------------------------------------------------------

exponentialEndpoint :: IO ()
exponentialEndpoint = propertyAtEndpoints (exponential 1)
  (\x -> strictlyNonnegative x
      && not (isInfinite x))

prop_Exponential :: CtxStatTest => Property
prop_Exponential = property $ do
  k <- choose (0.01, 100)
  pure $ counterexample ("k = " ++ show k)
       $ andersonDarling
           (exponential k)
           (\x -> log $ negate $ expm1 (-k * x))
           (\x -> -k * x)


----------------------------------------------------------------
-- Truncated exponential
----------------------------------------------------------------

truncatedExponentialEndpoint :: Property
truncatedExponentialEndpoint = property $ do
  a <- choose (-100,   100)
  b <- choose (a+1e-4, 101)
  k <- choose (0.01,   100)
  pure $ counterexample ("a = " ++ show a)
       $ counterexample ("b = " ++ show b)
       $ counterexample ("k = " ++ show k)
       $ ioProperty
       $ propertyAtEndpoints
           (truncatedExp k (a,b))
           (\x -> x >= a && x <= b)

prop_TruncatedExponential :: CtxStatTest => Property
prop_TruncatedExponential = property $ do
  a <- choose (-100,   100)
  b <- choose (a+1e-4, 101)
  k <- choose (0.01,   100)
  pure $ counterexample ("a = " ++ show a)
       $ counterexample ("b = " ++ show b)
       $ counterexample ("k = " ++ show k)
       $ andersonDarling
           (truncatedExp k (a,b))
           (\x -> log1p(-exp(k * (a-x)))
                - log1p(-exp(k * (a-b)))
           )
           (\x -> (k * (a - x))
                + log1p(-exp(k * (x - b)))
                - log1p(-exp(k * (a - b)))
           )


----------------------------------------------------------------
-- Poisson
----------------------------------------------------------------

prop_poissonMeanAndVar :: CtxStatTest => Property
prop_poissonMeanAndVar = property $ do
  seed <- arbitrary
  λ    <- choose (0.25, 1e14)
  pure $ ioProperty $ do
    gen <- restore seed
    ks  <- replicateM n_samples $ poisson λ gen
    -- Mean-like statistic.
    --
    -- It's Poisson distributed with λ=lambda * n_samples.
    -- Normal approximation for quantiles works acceptably here
    let sum_k   = fromInteger $ sum $ fromIntegral <$> ks
        (n1,n2) = additiveCI n_samples z_num
          λ λ
    -- Variance-like statistics V=(k-λ)². Again we'll use normal approximation:
    --   μ  = N·λ
    --   σ² = N·(λ + 2λ²)
    let v       = sum [ sqr (fromIntegral k - λ) | k <- ks ]
        (v1,v2) = additiveCI n_samples z_num
          λ (λ + 2 * (sqr λ))
    pure
      $ counterexample ("seed   = " ++ show seed)
      $ counterexample ("lambda = " ++ show λ)
      $ counterexample ("sum(k) = " ++ show sum_k)
      $ counterexample ("range  = " ++ show (n1, n2, sum_k >= n1, sum_k <= n2))
      $ counterexample ("var    = " ++ show v)
      $ counterexample ("range  = " ++ show (v1, v2, v >= v1, v <= v2))
      $ (sum_k >= n1) && (sum_k <= n2) && (v >= v1) && (v <= v2)
  where
    n_samples = 100 * n_per_bin
    sqr x = x * x
    z_num = invErfc p_val * sqrt 2 -- Quantile for standard normal
    --
    NPerBin n_per_bin = ?n_per_bin
    PValue  p_val     = ?p_val

-- Likelihood ratio test for Poisson distribution. We build histogram
-- by moving all values >λ+2σ into overflow bin.
prop_Poisson_PMF :: CtxStatTest => Property
prop_Poisson_PMF = property $ do
  lam  <- choose (0, 100.0)                     -- Poisson rate
  let max_n = ceiling $ lam + 2 * sqrt lam -- Maximum histogram bin
  pure $ counterexample ("lambda = " ++ show lam)
       $ chi2test
          (max_n + 1)
          (fmap (min max_n) . poisson lam)
          (\case
              k | k == max_n -> logComlCdfPoisson lam k
                | otherwise  -> logProbPoisson    lam k
          )


----------------------------------------------------------------
-- Geometric
----------------------------------------------------------------

prop_geometric_PMF :: CtxStatTest => Property
prop_geometric_PMF = property $ do
  p <- choose (1e-2, 0.99)
  let max_n = ceiling $ 1/p + 2 * sqrt(1-p)/p
  pure $ counterexample ("p = " ++ show p)
       $ chi2test
          (max_n + 1)
          (fmap (min max_n) . geometric0 p)
          (\case
              k | k == max_n -> log1p (-p) * (fromIntegral k)
                | otherwise  -> log p + log1p (-p) * (fromIntegral k)
          )



----------------------------------------------------------------
-- Binomial
----------------------------------------------------------------

-- Apply likelihood ratio test to binomial generator.
prop_binomial_PMF :: CtxStatTest => Property
prop_binomial_PMF = property $ do
  p       <- choose (0, 1.0) -- Success probability
  n_trial <- choose (2, 100) -- Number of trials in binomial distribution
  pure $ counterexample ("p     = " ++ show p)
       $ counterexample ("N     = " ++ show n_trial)
       $ chi2test
           (n_trial+1)
           (binomial n_trial p)
           (logProbBinomial n_trial p)

prop_binomialMeanAndVar :: CtxStatTest => Property
prop_binomialMeanAndVar = property $ do
  seed  <- arbitrary
  (p,n) <- oneof $ concat
    [ [ -- Simply large N
        do p <- choose (0.25, 0.75)
           n <- choose (100,  10^(15::Int))
           pure (p,n)
      ],
      [ -- Very small p, np≈1
        do k <- choose (14, 18)
           x <- choose (0.5, 2)
           let p = 10 ** (-k)
           pure (p, floor $ x / p)
      | finiteBitSize (0::Int) == 64
      ]
    ]
  let q  = 1 - p
      n' = fromIntegral n :: Double
  pure $ ioProperty $ do
    gen <- restore seed
    ks  <- replicateM n_samples $ binomial n p gen
    let mu  = n' * p
        var = n' * p * q
        -- Mean. Normal approximation is used
        sum_k   = fromInteger $ sum $ fromIntegral <$> ks
        (n1,n2) = additiveCI n_samples z_num
          mu var
        -- Variance-like statistic V=(k - np)².
        --   μ  = N · npq
        --   σ² = N · npq·(1 + 2pq(n-3))
        v       = sum [ sqr (fromIntegral k - mu) | k <- ks ]
        (v1,v2) = additiveCI n_samples z_num
          var
          (var * (1 + 2*p*q*(n'-3)))
    pure
      $ counterexample ("seed   = " ++ show seed)
      $ counterexample ("p      = " ++ show p)
      $ counterexample ("n      = " ++ show n)
      $ counterexample ("sum(k) = " ++ show sum_k)
      $ counterexample ("range  = " ++ show (n1, n2, sum_k >= n1, sum_k <= n2))
      $ counterexample ("var    = " ++ show v)
      $ counterexample ("range  = " ++ show (v1, v2, v >= v1, v <= v2))
      $ (sum_k >= n1) && (sum_k <= n2) && (v >= v1) && (v <= v2)
  where
    n_samples = 100 * n_per_bin
    sqr x = x * x
    z_num = invErfc p_val * sqrt 2 -- Quantile for standard normal
    --
    NPerBin n_per_bin = ?n_per_bin
    PValue  p_val     = ?p_val

prop_betaBinomialMean :: CtxStatTest => Property
prop_betaBinomialMean = property $ do
  α    <- choose (0.1, 600)
  β     <- choose (0.1, 400)
  n_trials <- choose (4, 100)
  seed  <- arbitrary
  pure $ ioProperty $ do
    g  <- restore seed
    ns <- replicateM n_samples $ betaBinomial α β n_trials g
    let mu_sample = fromIntegral (sum ns) / fromIntegral n_samples
        n         = fromIntegral n_trials
        mu_theory = n * α / (α + β)
        std       = sqrt ( (n*α*β)*(α + β + n) / (α + β + 1)) / (α + β)
    pure $ counterexample ("alpha     = " ++ show α)
         $ counterexample ("beta      = " ++ show β)
         $ counterexample ("N[trials] = " ++ show n_trials)
         $ abs (mu_theory - mu_sample) / std < z_num
  where
    z_num     = invErfc p_val * sqrt 2 -- Quantile for standard normal
    n_samples = n_per_bin * 100
    NPerBin n_per_bin = ?n_per_bin
    PValue  p_val     = ?p_val

-- We can test two for the price of one
betaBinomial :: StatefulGen g m =>
                Double -> Double -> Int -> g -> m Int
betaBinomial a b n g = do
  p <- beta a b g
  binomial n p g


----------------------------------------------------------------
-- Categorical
----------------------------------------------------------------

categoricalTest :: CtxStatTest => [Double] -> TestTree
categoricalTest ws
  = testProperty (show ws)
  $ chi2test
      (length ws)
      (MWC.categorical weights)
      (\i -> log $ probs U.! i)
  where
    weights = U.fromList ws
    probs   = U.map (/ U.sum weights) weights

logCategoricalTest :: CtxStatTest => [Double] -> TestTree
logCategoricalTest ps
  = testProperty (show ps)
  $ chi2test
      (length ps)
      (MWC.logCategorical logWeights)
      (\i -> log $ probs U.! i)
  where
    probs      = U.fromList ps
    logWeights = U.map log probs


----------------------------------------------------------------
-- Beta
----------------------------------------------------------------

prop_Beta :: CtxStatTest => Property
prop_Beta = property $ do
  -- NOTE: We use relatively narrow range of parameter values to avoid
  --       problems with incompleteBeta
  alpha <- choose (0.5, 30)
  beta_ <- choose (0.5, 30)
  pure $ counterexample ("alpha = " ++ show alpha)
       $ counterexample ("beta  = " ++ show beta_)
       $ andersonDarling
           (beta alpha beta_)
           (\x -> log   $ incompleteBeta alpha beta_ x)
           (\x -> log1p $ negate $ incompleteBeta alpha beta_ x)


----------------------------------------------------------------
-- Weibull
----------------------------------------------------------------

prop_Weibull :: CtxStatTest => Property
prop_Weibull = property $ do
  lam <- choose (0.1, 100)
  k   <- choose (0.1, 10)
  pure $ counterexample ("k      = " ++ show k)
       $ counterexample ("lambda = " ++ show lam)
       $ andersonDarling
           (weibull k lam)
           (\x -> log $ -expm1(-(x/lam)**k))
           (\x -> -(x/lam)**k )


----------------------------------------------------------------
-- Student T
----------------------------------------------------------------

prop_Student :: CtxStatTest => Property
prop_Student = property $ do
  df <- choose (0.1, 100)
  pure $ counterexample ("ndf = " ++ show df)
       $ andersonDarling
           (tStudent df)
           (log . cumulativeStudentT      df)
           (log . complCumulativeStudentT df)


----------------------------------------------------------------
-- Gamma
----------------------------------------------------------------

prop_Gamma :: CtxStatTest => Property
prop_Gamma = property $ do
  shape <- choose (0.1, 100)
  theta <- choose (0.1, 100)
  pure $ counterexample ("shape = " ++ show shape)
       $ counterexample ("scale = " ++ show theta)
       $ andersonDarling
           (gamma shape theta)
           (\x -> log   $ incompleteGamma shape (x / theta))
           (\x -> log1p $ negate $ incompleteGamma shape (x / theta))


----------------------------------------------------------------
-- Normal
----------------------------------------------------------------

prop_Standard :: CtxStatTest => Property
prop_Standard =
  andersonDarling
    standard
    logNormalCDF
    (logNormalCDF . negate)

prop_Normal :: CtxStatTest => Property
prop_Normal = property $ do
  mu    <- choose (-100, 100)
  sigma <- choose (0.1, 100)
  pure $ counterexample ("mean   = " ++ show mu)
       $ counterexample ("stddev = " ++ show sigma)
       $ andersonDarling
           (normal mu sigma)
           (logNormalCDF . (\x -> (x - mu) / sigma))
           (logNormalCDF . (\x -> negate (x - mu) / sigma))



----------------------------------------------------------------
-- Chi-square
----------------------------------------------------------------

prop_ChiSquare :: CtxStatTest => Property
prop_ChiSquare = property $ do
  ndf <- choose (1, 100)
  pure $ counterexample ("ndf = " ++ show ndf)
       $ andersonDarling
           (chiSquare ndf)
           (\x -> log   $ incompleteGamma (fromIntegral ndf / 2) (x / 2))
           (\x -> log1p $ negate $ incompleteGamma (fromIntegral ndf / 2) (x / 2))


----------------------------------------------------------------
-- Helpers
----------------------------------------------------------------

additiveCI
  :: Int    -- N of samples
  -> Double -- Z-value (number of standard deviations
  -> Double -- Mean of single sample
  -> Double -- Variance of single sample
  -> (Double,Double)
additiveCI (fromIntegral -> n) z_val μ v
  = ( m - d, m + d )
  where m = n * μ
        d = z_val * sqrt (n * v)

-- Check that generated value satisfy property at maximum and minimum
-- values produced by generator. Suitable for generators using
-- inversion method.
propertyAtEndpoints
  :: Show a
  => (forall g. StatefulGen g IO => g -> IO a) -- Generator
  -> (a -> Bool)                               -- Property
  -> IO ()
propertyAtEndpoints gen prop = do
  do x <- gen (ConstGen 0)
     assertBool ("n=0; x="++show x) (prop x)
  do x <- gen (ConstGen maxBound)
     assertBool ("n=maxBound; x="++show x) (prop x)
  -- Two tailed inversion uses 2**63 as p=0
  do x <- gen (ConstGen (2^(63::Int)))
     assertBool ("n=2^63; x="++show x) (prop x)



strictlyNonnegative :: Double -> Bool
strictlyNonnegative x
  | isNegativeZero x = False
  | otherwise        = x >= 0



----------------------------------------------------------------
-- Distribution parameters
----------------------------------------------------------------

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

cumulativeStudentT :: Double -> Double -> Double
cumulativeStudentT ndf x
  | x > 0     = 1 - 0.5 * ibeta
  | otherwise = 0.5 * ibeta
  where
    ibeta = incompleteBeta (0.5 * ndf) 0.5 (ndf / (ndf + x*x))

complCumulativeStudentT :: Double -> Double -> Double
complCumulativeStudentT ndf x
  | x > 0     = 0.5 * ibeta
  | otherwise = 1 - 0.5 * ibeta
  where
    ibeta = incompleteBeta (0.5 * ndf) 0.5 (ndf / (ndf + x*x))

logNormalCDF :: Double -> Double
logNormalCDF x = log $ 0.5 * erfc (-x / sqrt 2)


----------------------------------------------------------------
-- References
--
-- * Anderson, T. W., & Darling, D. A. (1952). Asymptotic theory of
--   certain" goodness of fit" criteria based on stochastic
--   processes. The annals of mathematical statistics, 193-212.
--
-- * Anderson, T. W., & Darling, D. A. (1954). A test of goodness of
--   fit. Journal of the American statistical association, 49(268),
--   765-769.
--
-- * Sinclair, C. D., & Spurr, B. D. (1988). Approximations to the
--   distribution function of the anderson—darling test
--   statistic. Journal of the American Statistical Association,
--   83(404), 1190-1191.
