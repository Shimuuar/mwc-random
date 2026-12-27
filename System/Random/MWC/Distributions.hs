{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE BangPatterns, GADTs, FlexibleContexts, ScopedTypeVariables #-}
-- |
-- Module    : System.Random.MWC.Distributions
-- Copyright : (c) 2012 Bryan O'Sullivan
-- License   : BSD3
--
-- Maintainer  : bos@serpentine.com
-- Stability   : experimental
-- Portability : portable
--
-- Pseudo-random number generation for non-uniform distributions.

module System.Random.MWC.Distributions
    (
    -- * Variates: non-uniformly distributed values
    -- ** Continuous distributions
      normal
    , standard
    , exponential
    , truncatedExp
    , gamma
    , chiSquare
    , beta
    , weibull
    , tStudent
      -- ** Discrete distribution
    , categorical
    , logCategorical
    , geometric0
    , geometric1
    , bernoulli
    , binomial
    , poisson
      -- ** Multivariate
    , dirichlet
      -- * Permutations
    , uniformPermutation
    , uniformShuffle
    , uniformShuffleM
    -- * References
    -- $references
    ) where

import Prelude hiding (mapM)
import Control.Monad.Primitive (PrimMonad, PrimState)
import Data.Bits
import Data.Foldable (foldl')
import Data.Traversable (mapM)
import Data.Word (Word32,Word64)
import System.Random.Stateful (StatefulGen(..),Uniform(..),UniformRange(..),uniformDoublePositive01M, uniformDouble01M)
import qualified Data.Vector.Unboxed         as I
import qualified Data.Vector.Generic         as G
import qualified Data.Vector.Generic.Mutable as M
import Numeric.SpecFunctions           (logFactorial,log1p,expm1,stirlingError)
import Numeric.SpecFunctions.Extra     (bd0)
import Numeric.MathFunctions.Constants (m_ln_sqrt_2_pi)


-- Unboxed 2-tuple
data T = T {-# UNPACK #-} !Double {-# UNPACK #-} !Double


-- | Generate a normally distributed random variate with given mean
-- and standard deviation.
normal :: StatefulGen g m
       => Double                -- ^ Mean
       -> Double                -- ^ Standard deviation
       -> g
       -> m Double
{-# INLINE normal #-}
normal m s gen = do
  x <- standard gen
  return $! m + s * x

-- | Generate a normally distributed random variate with zero mean and
-- unit variance.
--
-- The implementation uses Doornik's modified ziggurat algorithm.
-- Compared to the ziggurat algorithm usually used, this is slower,
-- but generates more independent variates that pass stringent tests
-- of randomness.
standard :: StatefulGen g m => g -> m Double
{-# INLINE standard #-}
standard gen = loop
  where
    loop = do
      u  <- subtract 1 . (*2) <$> uniformDoublePositive01M gen
      ri <- uniformM gen
      let i  = fromIntegral ((ri :: Word32) .&. 127)
          bi = I.unsafeIndex blocks i
          bj = I.unsafeIndex blocks (i+1)
      case () of
        _| abs u < I.unsafeIndex ratios i -> return $! u * bi
         | i == 0                         -> normalTail (u < 0)
         | otherwise                      -> do
             let x  = u * bi
                 xx = x * x
                 d  = exp (-0.5 * (bi * bi - xx))
                 e  = exp (-0.5 * (bj * bj - xx))
             c <- uniformDoublePositive01M gen
             if e + c * (d - e) < 1
               then return x
               else loop
    normalTail neg  = tailing
      where tailing  = do
              x <- (/ rNorm) . log <$> uniformDoublePositive01M gen
              y <- log             <$> uniformDoublePositive01M gen
              if y * (-2) < x * x
                then tailing
                else return $! if neg then x - rNorm else rNorm - x

-- Constants used by standard/normal. They are floated to the top
-- level to avoid performance regression (Bug #16) when blocks/ratios
-- are recalculated on each call to standard/normal. It's also
-- somewhat difficult to trigger reliably.
blocks :: I.Vector Double
blocks = (`I.snoc` 0) . I.cons (v/f) . I.cons rNorm . I.unfoldrN 126 go $! T rNorm f
  where
    go (T b g) = let !u = T h (exp (-0.5 * h * h))
                     h  = sqrt (-2 * log (v / b + g))
                 in Just (h, u)
    v = 9.91256303526217e-3
    f = exp (-0.5 * rNorm * rNorm)
{-# NOINLINE blocks #-}

rNorm :: Double
rNorm = 3.442619855899

ratios :: I.Vector Double
ratios = I.zipWith (/) (I.tail blocks) blocks
{-# NOINLINE ratios #-}



-- | Generate an exponentially distributed random variate with given
-- rate parameter. The mean of the distribution is @1 / rate@.
exponential :: StatefulGen g m
            => Double            -- ^ Rate parameter
            -> g                 -- ^ Generator
            -> m Double
{-# INLINE exponential #-}
exponential b
  | not (b > 0) || isInfinite b
    = pkgError "exponential" $ "invalid rate: " ++ show b
  | otherwise
    = twoTailedInversion
    (\p -> -(log1p (-p) / b))       -- CDF
    (\p -> -(log (p + p_2_65) / b)) -- SF

-- | Generate truncated exponentially distributed random variate with
-- given rate parameter: its density on the range is proportional to
-- @exp (-rate * x)@.
truncatedExp :: StatefulGen g m
             => Double            -- ^ Rate parameter
             -> (Double,Double)   -- ^ Range to which distribution is
                                  --   truncated. Values may be negative.
             -> g                 -- ^ Generator.
             -> m Double
{-# INLINE truncatedExp #-}
-- NOTE:
--
-- > CDF = 1 - exp(-k(x-a))
--       / 1 - exp(-k(b-a))
-- > SF  = exp(k(b-x)) - 1
--       / exp(k(b-a)) - 1
truncatedExp k (a,b)
  | not (k > 0) || isInfinite k
    = pkgError "truncatedExp" $ "rate must be positive, got" ++ show k
  | not (b > a) || isInfinite a
    = pkgError "truncatedExp" $ "bad range, got" ++ show (a,b)
  | otherwise
    = twoTailedInversion invCDF invSF
  where
    invCDF p = a - log1p(p * expm1(-l)) / k
    -- For SF inversion we must take care that intermediate expression
    -- doesn't overflow. `l` can be large!
    invSF  p
      -- No overflow. exp(700)≈1e304
      | l < 700   = b - log1p(p * expm1(l)) / k
      -- In case of overflow upper bound is so far away we cannot reach
      -- it. We can simply sample from upper tail of exponential
      | otherwise = a - (log (p + p_2_65) / k)
    --
    l = k * (b - a)


-- | Random variate generator for gamma distribution.
gamma :: (StatefulGen g m)
      => Double                 -- ^ Shape parameter
      -> Double                 -- ^ Scale parameter
      -> g                      -- ^ Generator
      -> m Double
{-# INLINE gamma #-}
gamma a b gen
  | not (a > 0) || isInfinite a
  = pkgError "gamma" $ "shape parameter must be positive, got " ++ show a
  | not (b > 0) || isInfinite b
  = pkgError "gamma" $ "scale parameter must be positive, got " ++ show b
  | otherwise = do x <- stdGammaWorker a gen
                   return $! x * b


stdGammaWorker :: (StatefulGen g m)
  => Double -- Shape. Must be positive
  -> g
  -> m Double
{-# INLINE stdGammaWorker #-}
stdGammaWorker a gen = mainloop where
  -- This is implementation of well known algorithm due to
  -- Marsaglia&Tsang.
  --
  -- Acceptance test in paper:
  --  > y = x/sqrt(9d)
  --  > v = (1 + y)³
  --  > log(u) < x²/2 + d·(1 - v + log(v))
  --
  -- RHS of inequality is very bad expression numerically. If we
  -- expand it in powers of `x` we get:
  --  > x⁴/(108·d) + O(x⁵)
  -- That's a lot of cancellation. However it's difficult to evaluate robustly.
  -- and bias introduced by numerical noise is negligible: at 1e-13 for a=3e7.
  mainloop = do
    T x v <- innerloop
    u     <- uniformDoublePositive01M gen
    let cont =  u > 1 - 0.331 * sqr (sqr x)
             && log u > 0.5 * sqr x + a1 * (1 - v + log v) -- Rarely evaluated
    case () of
      _| cont      -> mainloop
       | a >= 1    -> return $! a1 * v
       | otherwise -> do y <- uniformDoublePositive01M gen
                         return $! y ** (1 / a) * a1 * v
  -- inner loop
  innerloop = do
    x <- standard gen
    case 1 + a2*x of
      v | v <= 0    -> innerloop
        | otherwise -> return $! T x (v*v*v)
  -- constants
  a' | a < 1     = a + 1
     | otherwise = a
  a1 = a' - 1/3
  a2 = 1 / sqrt(9 * a1)


-- | Random variate generator for the chi square distribution.
chiSquare :: StatefulGen g m
          => Int                -- ^ Number of degrees of freedom
          -> g                  -- ^ Generator
          -> m Double
{-# INLINE chiSquare #-}
chiSquare n gen
  | n <= 0    = pkgError "chiSquare" "number of degrees of freedom must be positive"
  | otherwise = do x <- stdGammaWorker (0.5 * fromIntegral n) gen
                   return $! 2 * x

-- | Random variate generator for the geometric distribution,
-- computing the number of failures before success. Distribution's
-- support is [0..].
--
-- For very small p (less than 1e-19) generated start to get too large
-- to be represented by 64-bit @Int@. They're clamped to @maxBound@.
geometric0 :: StatefulGen g m
           => Double            -- ^ /p/ success probability lies in (0,1]
           -> g                 -- ^ Generator
           -> m Int
{-# INLINE geometric0 #-}
geometric0 p gen
  | p == 1          = return 0
  | p >  0 && p < 1 = do q <- uniformDoublePositive01M gen
                         return $! saturatingFloor $ log q / log1p (-p)
  | otherwise       = pkgError "geometric0" "probability out of (0,1] range"


-- | Random variate generator for geometric distribution for number of
-- trials. Distribution's support is [1..] (i.e. just 'geometric0'
-- shifted by 1).
--
-- For very small p (less than 1e-19) generated start to get too large
-- to be represented by 64-bit @Int@. They're clamped to @maxBound@.
geometric1 :: StatefulGen g m
           => Double            -- ^ /p/ success probability lies in (0,1]
           -> g                 -- ^ Generator
           -> m Int
{-# INLINE geometric1 #-}
geometric1 p gen = geometric0 p gen >>= \case
  n | n == maxBound -> pure n
    | otherwise     -> pure $! n + 1

-- | Random variate generator for Beta distribution
beta :: StatefulGen g m
     => Double            -- ^ alpha (>0)
     -> Double            -- ^ beta  (>0)
     -> g                 -- ^ Generator
     -> m Double
{-# INLINE beta #-}
beta a b gen
  -- Johnk's algorithm (1964)
  | a <= 1 && b <= 1
  = betaJohnk
  -- Standard construction as ratio of two gamma variables
  | (a > 1 || b > 1) && not (isInfinite a) && not (isInfinite b)
  = do x <- stdGammaWorker a gen
       y <- stdGammaWorker b gen
       return $! x / (x+y)
  | otherwise
  = pkgError "beta" $ "alpha and beta must be positive, got " ++ show (a,b)
  where
    betaJohnk = do
      ua <- uniformDoublePositive01M gen
      ub <- uniformDoublePositive01M gen
      let x   = ua ** (1/a)
          y   = ub ** (1/b)
          x_y = x + y
      if | x_y <= 0  -> pure $! do
             -- Both values underflowed. Switch to log scale (approach copied from numpy)
             let lx = log ua / a
                 ly = log ub / b
                 d  = lx - ly
             if | d > 0     -> exp $ negate $ log1p $ exp (-d)
                | otherwise -> exp $ d - log1p (exp d)
         | x_y <= 1  -> pure $! x / x_y
         | otherwise -> betaJohnk

-- | Random variate generator for Dirichlet distribution
dirichlet :: (StatefulGen g m, Traversable t)
          => t Double          -- ^ container of parameters
          -> g                 -- ^ Generator
          -> m (t Double)
{-# INLINE dirichlet #-}
dirichlet t gen = do
  t' <- mapM (\x -> gamma x 1 gen) t
  let total = foldl' (+) 0 t'
  return $ fmap (/total) t'

-- | Random variate generator for Bernoulli distribution
bernoulli :: StatefulGen g m
          => Double            -- ^ Probability of success (returning True)
          -> g                 -- ^ Generator
          -> m Bool
{-# INLINE bernoulli #-}
bernoulli p gen = (<= p) <$> uniformDoublePositive01M gen

-- | Random variate generator for categorical distribution.
--
--   Note that if you need to generate a lot of variates functions
--   "System.Random.MWC.CondensedTable" will offer better
--   performance.  If only few is needed this function will faster
--   since it avoids costs of setting up table.
categorical :: (StatefulGen g m, G.Vector v Double)
            => v Double          -- ^ List of weights [>0]
            -> g                 -- ^ Generator
            -> m Int
{-# INLINE categorical #-}
categorical v gen
  | G.null v
    = pkgError "categorical" "empty weights!"
  | not (s > 0) || isInfinite s
    = pkgError "categorical" "cannot normalize weights"
  | otherwise = do
      u <- (*s) <$> uniformDoublePositive01M gen
      let find !p i
            | i == n1   = i
            | u <= p'   = i
            | otherwise = find p' (i+1)
            where p' = p + G.unsafeIndex v i
      pure $! find 0 0
  where
    n  = G.length v
    n1 = n - 1
    s  = G.sum v


-- | Random variate generator for categorical distribution where the
--   weights are in the log domain. It's implemented in terms of
--   'categorical'.
logCategorical :: (StatefulGen g m, G.Vector v Double)
               => v Double          -- ^ List of logarithms of weights
               -> g                 -- ^ Generator
               -> m Int
{-# INLINE logCategorical #-}
logCategorical v gen
  | G.null v  = pkgError "logCategorical" "empty weights!"
  | otherwise = categorical (G.map (exp . subtract m) v) gen
  where
    m = G.maximum v

-- | Random variate generator for uniformly distributed permutations.
--   It returns random permutation of vector /[0 .. n-1]/.
--
--   This is the Fisher-Yates shuffle
uniformPermutation :: forall g m v. (StatefulGen g m, PrimMonad m, G.Vector v Int)
                   => Int
                   -> g
                   -> m (v Int)
{-# INLINE uniformPermutation #-}
uniformPermutation n gen
  | n < 0     = pkgError "uniformPermutation" "size must be >=0"
  | otherwise = uniformShuffle (G.generate n id :: v Int) gen

-- | Random variate generator for a uniformly distributed shuffle (all
--   shuffles are equiprobable) of a vector. It uses Fisher-Yates
--   shuffle algorithm.
uniformShuffle :: (StatefulGen g m, PrimMonad m, G.Vector v a)
               => v a
               -> g
               -> m (v a)
{-# INLINE uniformShuffle #-}
uniformShuffle vec gen
  | G.length vec <= 1 = return vec
  | otherwise         = do
      mvec <- G.thaw vec
      uniformShuffleM mvec gen
      G.unsafeFreeze mvec

-- | In-place uniformly distributed shuffle (all shuffles are
--   equiprobable)of a vector.
uniformShuffleM :: (StatefulGen g m, PrimMonad m, M.MVector v a)
                => v (PrimState m) a
                -> g
                -> m ()
{-# INLINE uniformShuffleM #-}
uniformShuffleM vec gen
  | M.length vec <= 1 = return ()
  | otherwise         = loop 0
  where
    n   = M.length vec
    lst = n-1
    loop i | i == lst  = return ()
           | otherwise = do j <- uniformRM (i,lst) gen
                            M.unsafeSwap vec i j
                            loop (i+1)


sqr :: Double -> Double
sqr x = x * x
{-# INLINE sqr #-}

pkgError :: String -> String -> a
pkgError func msg = error $ "System.Random.MWC.Distributions." ++ func ++
                            ": " ++ msg

-- | Random variate generator for Binomial distribution. Will throw
-- exception when parameters are out range.
--
-- The probability of getting exactly k successes in n trials is
-- given by the probability mass function:
--
-- \[
-- f(k;n,p) = \Pr(X = k) = \binom n k  p^k(1-p)^{n-k}
-- \]
--
-- @since 0.15.1.0
binomial :: forall g m . StatefulGen g m
         => Int               -- ^ Number of trials, must be positive.
         -> Double            -- ^ Probability of success \(p \in [0,1]\)
         -> g                 -- ^ Generator
         -> m Int
{-# INLINE binomial #-}
binomial n p gen
  | n <= 0             = pkgError "binomial" "number of trials must be positive"
  | p < 0.0 || p > 1.0 = pkgError "binomial" "probability must be >= 0 and <= 1"
  | p == 0.0 = return 0
  | p == 1.0 = return n
  | p <= 0.5 = if
      | n' * p < inv_thr -> binomialInv n p q gen
      | otherwise        -> binomialTPE n p q gen
  | p > 0.5  = do
      k <- if
        | n' * q < inv_thr -> binomialInv n q p gen
        | otherwise        -> binomialTPE n q p gen
      pure $! n - k
    -- Reachable when p is NaN
  | otherwise = pkgError "binomial" "probability must be >= 0 and <= 1"
  where
    -- Threshold for preferring the BINV algorithm / inverse cdf
    -- logic. The paper suggests 10, Ranlib uses 30, R uses 30, Rust uses
    -- 10 and GSL uses 14.
    inv_thr = 10
    q  = 1 - p
    n' = fromIntegral n

-- Binomial-Triangle-Parallelogram-Exponential algorithm (BTPE)
-- described in Kachitvichyanukul1988
binomialTPE :: forall g m . StatefulGen g m => Int -> Double -> Double -> g -> m Int
{-# INLINE binomialTPE #-}
binomialTPE n p q g = loop
  where
    -- Main accept/reject loop
    loop = do
      u <- uniformRM (0.0, p4) g
      v <- uniformDoublePositive01M g
      selectArea u v
    -- Acceptance / rejection of sample [Step 5.0]
    acceptReject :: Int -> Double -> m Int
    acceptReject !y !v
      | k > 20 && k' < nrq / 2.0 - 1.0 = acceptLarge y v k'
      | otherwise                      = acceptSmall y v
      where
        !k  = abs (y - bigM)
        !k' = fromIntegral k
    -- Exact ratio test for values close to the mode [Step 5.1]
    acceptSmall :: Int -> Double -> m Int
    acceptSmall !y !v
      | v > f     = loop
      | otherwise = return y
      where
        !s = p / q
        !a = s * (n' + 1.0)
        !f | bigM < y  = productUp   (bigM + 1) 1.0
           | bigM > y  = productDown (y + 1)    1.0
           | otherwise = 1.0
        productUp !i !acc
          | i > y     = acc
          | otherwise = productUp (i + 1) (acc * (a / fromIntegral i - s))
        productDown !i !acc
          | i > bigM  = acc
          | otherwise = productDown (i + 1) (acc / (a / fromIntegral i - s))
    -- Asymptotic acceptance test for values far from the mode [Step 5.1]
    acceptLarge :: Int -> Double -> Double -> m Int
    acceptLarge !y !v !kd
      | aLog < t - rho = return y
      | aLog > t + rho = loop
      | aLog > detailedLog y = loop
      | otherwise            = return y
      where
        !rho  = (kd / nrq) *
                ((kd * (kd / 3.0 + 0.625) + 1.0 / 6.0) / nrq + 0.5)
        !t    = -kd * kd / (2.0 * nrq)
        !aLog = log v
    -- Precise acceptance test. Last two terms are subtracted,
    -- correcting the sign error in the original 1988 paper (as in
    -- numpy's random_binomial_btpe).
    detailedLog :: Int -> Double
    detailedLog !y =
      let y'    = fromIntegral y
          bigM' = fromIntegral bigM
          x1 = y'    + 1
          f1 = bigM' + 1
          z  = n' + 1 - bigM'
          w  = n' - y' + 1
          x2 = x1 * x1
          f2 = f1 * f1
          z2 = z * z
          w2 = w * w
      in xm * log (f1 / x1)
         + (n' - bigM' + 0.5) * log (z / w)
         + (y' - bigM') * log (w * p / (x1 * q))
         + stirlingCorr f2 / f1
         + stirlingCorr z2 / z
         - stirlingCorr x2 / x1
         - stirlingCorr w2 / w
    stirlingCorr :: Double -> Double
    stirlingCorr !u
      = (13860.0 - (462.0 - (132.0 - (99.0 - 140.0 / u) / u) / u) / u)
      / 166320.0
    -- Select area to be used [Steps 1-4]
    selectArea :: Double -> Double -> m Int
    selectArea !u !v
        -- Triangular region [Step 1]
      | u <= p1 = return $! floor $ xm - p1 * v + u
        -- Parallelogram region [Step 2]
      | u <= p2 = do
        let x = xl + (u - p1) / c
            w = v * c + 1.0 - abs (x - xm) / p1
        if | w > 1 || w <= 0 -> loop
           | otherwise       -> acceptReject (floor x) w
        -- Left tail [Step 3]
      | u <= p3 = if
          | v <= 0 -> loop
          | otherwise -> do
              let y = floor $ xl + log v / lambdaL
              if | y < 0     -> loop
                 | otherwise -> do let v' = v * (u - p2) * lambdaL
                                   acceptReject y v'
        -- Right tail [Step 4]
      | otherwise = if
          | v <= 0    -> loop
          | otherwise -> do
              let y = floor $ xr - log v / lambdaR
              if | y > n     -> loop
                 | otherwise -> do let v' = v * (u - p3) * lambdaR
                                   acceptReject y v'
    ----------------------------------------
    -- Constants used in algorithm. See [Step 0]
    n'   = fromIntegral n
    np   = n' * p
    nrq  = np * q
    ffm  = np + p
    bigM = floor ffm
    -- Half integer mean (tip of triangle)
    xm   = fromIntegral bigM + 0.5
    -- p1: the distance to the left and right edges of the triangle
    -- region below the target distribution; since height=1, also:
    -- area of region (half base * height)
    !p1 = let npq  = np * q
          in fromIntegral (floor (2.195 * sqrt npq - 4.6 * q) :: Int) + 0.5
    xl = xm - p1   -- Left edge of triangle
    xr = xm + p1   -- Right edge of triangle
    c  = 0.134 + 20.5 / (15.3 + fromIntegral bigM)
    -- p1 + area of parallelogram region
    !p2 = p1 * (1.0 + c + c)
    --
    lambdaL = let al = (ffm - xl) / (ffm - xl * p)
              in al * (1.0 + 0.5 * al)
    lambdaR = let ar = (xr - ffm) / (xr * q)
              in ar * (1.0 + 0.5 * ar)
    -- p2 + area of left tail
    !p3 = p2 + c / lambdaL
    -- p3 + area of right tail
    !p4 = p3 + c / lambdaR


-- Compute binomial variate using inversion method (BINV in
-- Kachitvichyanukul1988)
binomialInv :: StatefulGen g m => Int -> Double -> Double -> g -> m Int
{-# INLINE binomialInv #-}
binomialInv n p q g = loop where
  loop = do
    u <- uniformDoublePositive01M g
    let k = invertBinomial n p q u
    if | k < 0     -> loop
       | otherwise -> pure k

-- This function is defined on top level to avoid inlining it since it's rather
-- large and we don't need specializations since it's monomorphic anyway
--
-- We're computing CDF as sum in this method. And it can to sum below
-- 1 due to rounding. Algorithm will diverge in this case. We bound it
-- at ≈10σ.
invertBinomial
  :: Int    -- N of trials
  -> Double -- probability of success
  -> Double -- 1-p
  -> Double -- Output of PRNG
  -> Int
invertBinomial !n !p !q !u0
  = invert (exp $ n' * log1p (-p)) u0 0
  where
    -- We forcing s&a in order to avoid allocating thunks. Those are
    -- more expensive than computing them unconditionally
    !n' = fromIntegral n
    !s  = p / q
    !a  = fromIntegral (n + 1) * s
    !np = n' * p
    !bound = min n (floor $ np + 10*sqrt (np * q + 1))
    --
    invert !r !u !x
      | u <= r    = x
      | x > bound = -1
      | otherwise = invert r' u' x'
      where
        u' = u - r
        x' = x + 1
        r' = r * ((a / fromIntegral x') - s)


-- | Random variate generate for Poisson distribution.
--
--   If parameter λ is within 10 σ or greater than @maxBound :: Int@
--   error is raised since result may not be representable as @Int@
--
-- @since 0.15.3.0
poisson
  :: StatefulGen g m
  => Double    -- ^ Rate parameter, also known as \( \lambda \)
  -> g         -- ^ Generator
  -> m Int
{-# INLINE poisson #-}
poisson lambda gen
  | lambda > maxPoissonLam
    = pkgError "poisson"
    $ "lambda is too large: "++show lambda++" Result won't fit into Int"
  | lambda >  10 = poissonAtkinson     lambda gen
  | lambda >= 0  = poissonInterArrival lambda gen
  | otherwise
    = pkgError "poisson" $ "Lambda parameter must be >=0, got " ++ show lambda

maxPoissonLam :: Double
maxPoissonLam = m - 10 * sqrt m where
  m = fromIntegral (maxBound :: Int)


-- This uses the fact that if N(t) is a Poisson process
-- with rate lambda, then the counting process N(t) can
-- be represented as interarrival times X[1], X[2],... with
-- X[i] ~ Exp(lambda).
poissonInterArrival :: StatefulGen g m
  => Double    -- ^ Rate parameter, also known as lambda
  -> g         -- ^ Generator
  -> m Int
{-# INLINE poissonInterArrival #-}
poissonInterArrival lambda gen = do
  loop 0 1.0
    where
      loop !k !p = do
        p' <- (*p) <$> uniformDouble01M gen
        if p' <= bigL then return $! k else loop (k+1) p'
      bigL = exp (negate lambda)

-- Rejection sampling by Atkinson, algorithm PA in original paper
--
-- This method uses rejection sampling with logistic distribution as
-- the envelope distribution. Note that algorithm as described in
-- paper allow some simplifications:
--
-- Step1:
--  > u1 ~ U(0,1)
--  > t  = log(u1 / (1 - u1)      -- Standard logistic
--  > x  = (α - t)/β
--
-- Then LHS in acceptance test in step 4 could be simplified:
--  > t + log(u2/(1+exp(t))^2)
--  > log(u2) + log(u1·(1-u1))
--
--
-- Another problem is catastrophic loss of precision in RHS of
-- acceptance test:
--  > logC - λ + log(β) + N·log(λ) - logFactorial(n)
--
-- For large λ we can take N≈λ and use Stirling approximation. For
-- leading terms we get proper catastrophe:
--  > -λ + λ·log(λ) - λ·log(λ) + λ
--
-- So we use Stirling approximation to manually cancel leading terms:
--  > logPMF = -λ + n·log(λ) - logFactorial(n)
--  >        = -λ + n·log(λ) - (n·log(n) - n + 1/2·log(n) + log(sqrt(2π)))
--  >        = n·log(λ/n) + (n - λ) - 1/2·log(n) - log(sqrt(2π))
poissonAtkinson :: forall g m . StatefulGen g m
  => Double    -- ^ Rate parameter, also known as lambda
  -> g         -- ^ Generator
  -> m Int
{-# INLINE poissonAtkinson #-}
poissonAtkinson lambda gen = loop where
  loop :: m Int
  loop = do
    -- Sample from logistic envelope
    --
    -- We sample `u1` in range (0,0.5] and use bit 63 as sign of `t`.
    -- `u1` is also used for computation of `u1(1-u1)`, this
    -- expression is symmetric around 0.5 so we can use `u1` here
    w64::Word64 <- uniformM gen
    let u1 = fromIntegral (clearBit w64 63) / fromIntegral (maxBound::Word64) + p_2_65
        t0 = log (u1 / (1 - u1))
        t | testBit w64 63 = -t0
          | otherwise      =  t0
    let x = (alpha - t) / bbeta
    -- Acceptance test
    if | x <  -0.5                         -> loop
       | x >= fromIntegral (maxBound::Int) -> loop
       | otherwise  -> do
         u2 <- uniformDoublePositive01M gen
         let n   = floor (x + 0.5) :: Int
             lhs = log u2 + log u1 + log1p (-u1)
             rhs = bigK + logPMF n
         if lhs <= rhs
           then return n
           else loop
  --
  alpha,bbeta,bigC,bigK,logLambda :: Double
  bbeta     = pi / sqrt (3.0 * lambda) -- Inverse scale of logistic envelope
  alpha     = bbeta * lambda           -- Mean of logistic envelope
  bigC      = 0.767 - 3.36 / lambda
  bigK      = log bigC - log bbeta
  logLambda = log lambda
  --
  logPMF 0 = -lambda
  logPMF n
    | lambda <= 35 = -lambda + n' * logLambda - logFactorial n
    | otherwise    = -bd0 n' lambda - 0.5*log n' - m_ln_sqrt_2_pi - stirlingError n'
    where n' = fromIntegral n


-- | Random variate generator for the Weibull distribution.
weibull :: StatefulGen g m
        => Double             -- ^ Shape parameter of the distribution. Must be nonnegative.
        -> Double             -- ^ Scale parameter (\(+\infty\) is accepted)
        -> g                  -- ^ Generator
        -> m Double
{-# INLINE weibull #-}
weibull k lambda gen
  | k == 0 = return 0
  | k > 0  = do
      e <- exponential 1 gen
      return $! lambda * e ** (1.0 / k)
  | otherwise = pkgError "weibull" $ "`k` must be nonnegative, got: " ++ show k


-- | Random variate generator for the Stundent's t-distribution.
tStudent :: StatefulGen g m
         => Double          -- ^ Degrees of freedom, must be > 0.
         -> g
         -> m Double
{-# INLINE tStudent #-}
tStudent df gen
  | not (df > 0) || isInfinite df = pkgError "tStudent" "number of degrees of freedom must be positive"
  | otherwise = do
      num   <- standard gen
      denom <- stdGammaWorker (df / 2) gen
      return $! sqrt (df / 2) * num / sqrt denom


-- Invert quantile function using
--
-- See NOTE: [Quantile function reconditioning]
twoTailedInversion
  :: StatefulGen g m
  => (Double -> Double) -- Inverse CDF
  -> (Double -> Double) -- Inverse SF
  -> g
  -> m Double
{-# INLINE twoTailedInversion #-}
twoTailedInversion invCDF invSF g = do
  w::Word64 <- uniformM g
  let x | testBit w top = invSF  $ fromIntegral (clearBit w top) / m
        | otherwise     = invCDF $ fromIntegral w / m
  return $! x
  where
    top = 63 -- top bit
    m   = fromIntegral (maxBound :: Word64) :: Double

-- 2^{-65}.
--
-- 2^{-64} is smallest nonzero Double in range [0,1] which could be
-- generated by random. When we need to generate nonzero we offset it
-- by half step.
p_2_65 :: Double
p_2_65 = 2.710505431213761e-20


saturatingFloor :: Double -> Int
saturatingFloor x
  | x >= maxX = maxBound
  | otherwise = floor x
  where
    maxX = fromIntegral (maxBound :: Int) :: Double


-- NOTE: [Quantile function reconditioning]
-- ~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~~
--
-- We use trick described in Pedersen2017. Standard inversion method
-- uses:
--
--  > x = CDF⁻¹(p)
--
-- It's however poorly conditioned for p close to 1. To combat this we
-- use instead:
--
--  > x | p <= 0.5 = CDF⁻¹(p)
--  >   | p >  0.5 = SF⁻¹(1-p)
--
-- And compute p or 1-p as (w & 2^64-1) / 2^64 depending on whether
-- topmost bit is set. This way we don't suffer from precision loss.



-- $references
--
-- * Doornik, J.A. (2005) An improved ziggurat method to generate
--   normal random samples. Mimeo, Nuffield College, University of
--   Oxford.  <http://www.doornik.com/research/ziggurat.pdf>
--
-- * Thomas, D.B.; Leong, P.G.W.; Luk, W.; Villasenor, J.D.
--   (2007). Gaussian random number generators.
--   /ACM Computing Surveys/ 39(4).
--   <http://www.cse.cuhk.edu.hk/~phwl/mt/public/archives/papers/grng_acmcs07.pdf>
--
-- * Kachitvichyanukul, V. and Schmeiser, B. W.  Binomial Random
--   Variate Generation.  Communications of the ACM, 31, 2 (February,
--   1988) 216. <https://dl.acm.org/doi/pdf/10.1145/42372.42381>
--   Here's an example of how the algorithm's sampling regions look
--   ![Something](docs/RecreateFigure.svg)
-- 
-- * Devroye, L. (1986) Non-uniform Random Variate Generation.
--   Springer Verlag. Chapter 10: Discrete Univariate Distributions.
--   <http://https://luc.devroye.org/chapter_ten.pdf>
-- 
-- * Pedersen, K. (2017). Reconditioning your quantile function. arXiv
--   preprint arXiv:1704.07949.
--
-- * Atkinson, A. C. (1979). The computer generation of Poisson random
--   variables. Journal of the Royal Statistical Society: Series C
--   (Applied Statistics), 28(1), 29-35.
--
-- * Marsaglia, G., & Tsang, W. W. (2000). A simple method for
--   generating gamma variables. ACM Transactions on Mathematical
--   Software (TOMS), 26(3), 363-372.
