{-# LANGUAGE AllowAmbiguousTypes #-}
-- |
-- Collection of models which verify some properties of
-- RNG generators
module Main where

import Data.Kind
import Data.SBV
import Data.Word
import Data.Bits


-- Find counterexample for naive method of generating floating numbers
-- in range:
--  > u ~ U(0,1)
--  > x = a + (b - a)*u
rangeIsCorrect
  :: forall (a::Type).
     (IEEEFloating a, OrdSymbolic (SBV a), Num (SBV a))
  => IO SatResult
rangeIsCorrect = sat $ do
  a <- free @a "a"
  b <- free @a "b"
  let d  = b - a
      b' = a + d
  -- Preconditions
  constrain $ a .< b
  constrain (sNot (fpIsInfinite d))
  constrain (sNot (fpIsNaN      d))
  -- Invariant violation
  constrain $ b' .> b


main :: IO ()
main = do
  putStrLn "== Uniform range with floating point =="
  print =<< rangeIsCorrect @Float
  print =<< rangeIsCorrect @Double
