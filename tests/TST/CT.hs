-- |
module TST.CT (tests) where

import qualified Data.Vector.Unboxed as U
import Test.Tasty
import Test.Tasty.QuickCheck
import System.Random.MWC.CondensedTable

import TST.StatTest


tests :: CtxStatTest => TestTree
tests = testGroup "CondensedTable"
  [ ctableTest [1]
  , ctableTest [0.5,  0.5]
  , ctableTest [0.25, 0.25, 0.25, 0.25]
  , ctableTest [0.25, 0.5,  0.25]
  , ctableTest [1/3 , 1/3, 1/3]
  , ctableTest [0.1,  0.9]
  , ctableTest (replicate 10 0.1)
  ]

-- Test for condensed tables
ctableTest :: CtxStatTest => [Double] -> TestTree
ctableTest ps
  = testProperty (show ps)
  $ chi2test
      (length ps)
      (genFromTable tbl)
      (\i -> probs U.! i)
  where
    probs = U.fromList ps
    tbl   = tableFromProbabilities $ U.indexed probs
