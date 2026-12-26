{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE ImplicitParams  #-}
{-# LANGUAGE ViewPatterns    #-}
-- |
module TST.StatTest
  ( CtxStatTest
  , chi2test
  , andersonDarling
  ) where

import Control.Monad
import Data.List (sort)
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as MVU
import Numeric.SpecFunctions (incompleteGamma)
import System.Random.MWC
import Test.Tasty.QuickCheck

import TST.Utils


type CtxStatTest = ( ?n_per_bin :: NPerBin
                   , ?p_val     :: PValue
                   )


chi2test :: (CtxStatTest) 
         => Int               -- N of bins
         -> (GenIO -> IO Int) -- Generator
         -> (Int   -> Double) -- bin log-probability
         -> Property
chi2test n_bin gen logPMF = property $ do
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
    NPerBin n_per_bin = ?n_per_bin
    PValue  p_val     = ?p_val


-- Anderson-Darling test. Since we know what distribution we're
-- sampling from we're dealing with completely specified hypothesis
-- and test statistic is distribution independent.
andersonDarling
  :: CtxStatTest
  => (GenIO -> IO Double) -- Generator
  -> (Double -> Double)   -- log CDF
  -> (Double -> Double)   -- log SF  (Survival Function)
  -> Property
andersonDarling gen logCDF logSF = property $ do
  seed <- arbitrary
  pure $ ioProperty $ do
    g  <- restore seed
    xs <- sort <$> replicateM n_samples (gen g)
    let a2 = -n - sum [ (2*i-1)/n * (logCDF x + logSF y)
                      | (i,x,y) <- zip3 [1..] xs (reverse xs)
                      ]

    let significance = andersonDarlingPValue a2
    pure $ counterexample ("A2    = " ++ show a2)
         $ counterexample ("p-val = " ++ show significance)
         $ significance > ?p_val
  where
    n_samples = 50 * n_per_bin         -- somewhat arbitrary choice
    n         = fromIntegral n_samples
    --
    NPerBin n_per_bin = ?n_per_bin


-- Compute critical value using approximation proposed by
-- SinclairSpurr1988. It gives good precision for small p, less than
-- 0.01 or so and easy to compute. We're working with much smaller p.
andersonDarlingPValue :: Double -> PValue
andersonDarlingPValue x
  = PValue $ sqrt (3 / pi) * exp( -x) / sqrt x

cumulativeChi2 :: Int -> Double -> Double
cumulativeChi2 (fromIntegral -> ndf) x
  | x <= 0    = 0
  | otherwise = incompleteGamma (ndf/2) (x/2)
