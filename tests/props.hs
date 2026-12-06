{-# LANGUAGE CPP          #-}
{-# LANGUAGE ViewPatterns #-}
{-# LANGUAGE MultiParamTypeClasses #-}
import Control.Monad
import Data.Proxy
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as MVU
import Numeric.SpecFunctions           (logChoose,incompleteGamma,log1p,logFactorial)

import Test.Tasty
import Test.Tasty.QuickCheck
import Test.Tasty.Runners
import Test.Tasty.Options
import Test.Tasty.HUnit

import System.Random.MWC
import System.Random.MWC.Distributions
import System.Random.Stateful (StatefulGen(..))

import TST.Utils
import qualified TST.MWC

----------------------------------------------------------------
--
----------------------------------------------------------------

-- | Average number of events per bin for binned statistical tests
newtype NPerBin = NPerBin Int

instance IsOption NPerBin where
  defaultValue = NPerBin 100
  parseValue = fmap NPerBin . safeRead
  optionName = pure "n-per-bin"
  optionHelp = pure "Average number of events per bin"


-- | P-value for statistical test.
newtype PValue = PValue Double

instance IsOption PValue where
  defaultValue = PValue 1e-9
  parseValue = fmap PValue . safeRead
  optionName = pure "pvalue"
  optionHelp = pure "P-value for statistical test"

----------------------------------------------------------------
--
----------------------------------------------------------------

main :: IO ()
main = do
  -- Set up tasty
  let tasty_opts  = [ Option (Proxy :: Proxy NPerBin)
                    , Option (Proxy :: Proxy PValue)
                    , Option (Proxy :: Proxy QuickCheckTests)
                    , Option (Proxy :: Proxy QuickCheckReplay)
                    , Option (Proxy :: Proxy QuickCheckShowReplay)
                    , Option (Proxy :: Proxy QuickCheckMaxSize)
                    , Option (Proxy :: Proxy QuickCheckMaxRatio)
                    , Option (Proxy :: Proxy QuickCheckVerbose)
                    , Option (Proxy :: Proxy QuickCheckMaxShrinks)
                    ]
      ingredients = includingOptions tasty_opts : defaultIngredients
  opts <- parseOptions ingredients (testCase "Fake" (pure ()))
  let n_per_bin = lookupOption opts :: NPerBin
      p_val     = lookupOption opts
  --
  g0 <- createSystemRandom
  defaultMainWithIngredients ingredients $ testGroup "mwc"
    [ TST.MWC.tests g0
    , testCase "beta binomial mean"   $ prop_betaBinomialMean
    , testProperty "binomial is binomial" $ prop_binomial_PMF n_per_bin p_val g0
    , testProperty "Poisson is Poisson"   $ prop_Poisson_PMF  n_per_bin p_val g0
    , testCase "poisson mean and variance of 1" $ prop_poissonMeanAndVar 1
    , testCase "poisson mean and variance of 5" $ prop_poissonMeanAndVar 5
    , testCase "poisson mean and variance of 40" $ prop_poissonMeanAndVar 40 
    , testCase "poisson mean and variance of 150" $ prop_poissonMeanAndVar 150
    , testCase "poisson 0" $ do
        n <- poisson 0 g0
        0 @=? n
    , testCase "exponential endpoint" exponentialEndpoint
    ]

-- With the uniform word at maxBound the uniform double is exactly 1,
-- and the endpoint of the exponential distribution is +0
exponentialEndpoint :: IO ()
exponentialEndpoint = do
  x <- exponential 1 (ConstGen maxBound)
  assertBool ("expected +0.0, got " ++ show x) (x == 0 && not (isNegativeZero x))





-- We can test two for the price of one
betaBinomial :: StatefulGen g m =>
                Double -> Double -> Int -> g -> m Int
betaBinomial a b n g = do
  p <- beta a b g
  binomial n p g

nSamples :: Int
nSamples = 10000

alpha, delta :: Double
alpha = 600.0
delta = 400.0

nTrials :: Int
nTrials = 10

prop_betaBinomialMean :: IO ()
prop_betaBinomialMean = do
  g <- create
  ss <- replicateM nSamples $ betaBinomial alpha delta nTrials g
  let m = fromIntegral (sum ss) / fromIntegral nSamples
  let x1 = fromIntegral nTrials * alpha / (alpha + delta)
  assertBool ("Mean is " ++ show x1 ++ " but estimated as " ++ show m) (abs (m - x1) < 0.001)

prop_poissonMeanAndVar :: Double -> IO ()
prop_poissonMeanAndVar lambda = do
  gen <- create
  ss <- replicateM nSamples $ poisson lambda gen
  let m = fromIntegral (sum ss) / fromIntegral nSamples :: Double 
  let v = (fromIntegral (sum (map (^ 2) ss)) / fromIntegral nSamples) - (m ** 2)
  assertBool 
    ("True mean and var: " ++ show lambda ++ " but estimated as " ++ show (m, v) ++ " respectively") 
    ((abs (lambda - m) / lambda < 0.025) && (abs (lambda - v) / lambda < 0.025))


-- Test that `binomial` really samples from binomial distribution.
--
-- If we have binomial random variate with number of trials N and
-- sample it M times. Then number of events with K successes is
-- described by multinomial distribution and we can test whether
-- experimental distribution is described using likelihood ratio test
prop_binomial_PMF :: NPerBin -> PValue -> GenIO -> Property
prop_binomial_PMF (NPerBin n_per_bin) (PValue p_val) g = property $ do
  p       <- choose (0, 1.0) -- Success probability
  n_trial <- choose (2, 100) -- Number of trials in binomial distribution
  -- Number of binomial samples to generate
  let n_samples  = n_trial * n_per_bin
      n_samples' = fromIntegral n_samples
  -- Compute number of outcomes
  pure $ ioProperty $ do
    hist <- do
      buf <- MVU.new (n_trial + 1)
      replicateM_ n_samples $
        MVU.modify buf (+(1::Int)) =<< binomial n_trial p g
      U.unsafeFreeze buf
    -- Here we compute twice log of likelihood ratio. Alternative
    -- hypothesis is some distribution which fits data perfectly
    --
    -- Asymtotically it's ditributed as χ² with n_trial-1 degrees of
    -- freedom
    let likelihood _ 0
          = 0
        likelihood k (fromIntegral -> n_obs)
          = n_obs * (log (n_obs / n_samples') - logProbBinomial n_trial p k)
    let logL = 2 * U.sum (U.imap likelihood hist)
    let significance = 1 - cumulativeChi2 (n_trial - 1) logL
    pure $ counterexample ("p     = " ++ show p)
         $ counterexample ("N     = " ++ show n_trial)
         $ counterexample ("p-val = " ++ show significance)
         $ counterexample ("chi2  = " ++ show logL)
         $ significance > p_val

-- Similar test for Poisson distribution. We build histogram by moving
-- all values >λ+2σ into overflow bin.
prop_Poisson_PMF :: NPerBin -> PValue -> GenIO -> Property
prop_Poisson_PMF (NPerBin n_per_bin) (PValue p_val) g = property $ do
  lam  <- choose (0, 100.0)                     -- Poisson rate
  let max_n      = ceiling $ lam + 2 * sqrt lam -- Maximum histogram bin
      n_samples  = max_n * n_per_bin            -- Number of samples to generate
      n_samples' = fromIntegral n_samples
  pure $ ioProperty $ do
    hist <- do
      buf <- MVU.new (max_n + 1)
      replicateM_ n_samples $ do
        k <- poisson lam g
        MVU.modify buf (+(1::Int)) (min max_n k)
      U.unsafeFreeze buf
    let likelihood _ 0
          = 0
        likelihood k (fromIntegral -> n_obs)
          = n_obs * (log (n_obs / n_samples') - p)
          where
            p | k == max_n = logComlCdfPoisson lam k
              | otherwise  = logProbPoisson    lam k
    let logL         = 2 * U.sum (U.imap likelihood hist)
    let significance = 1 - cumulativeChi2 max_n logL
    pure $ counterexample ("lambda = " ++ show lam)
         $ counterexample ("p-val  = " ++ show significance)
         $ counterexample ("chi2   = " ++ show logL)
         $ significance > p_val

----------------------------------------------------------------
-- Statistical helpers
----------------------------------------------------------------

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
