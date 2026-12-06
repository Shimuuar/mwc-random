{-# LANGUAGE CPP                   #-}
{-# LANGUAGE MultiParamTypeClasses #-}
-- |
-- Helpers for tests
module TST.Utils where

import Data.Word
import System.Random.Stateful
import Test.Tasty.Options
#if MIN_VERSION_random(1,3,0)
import Control.Monad.ST (stToIO)
import qualified System.Random.Stateful as Random (fillByteArrayST)
#endif



-- | Generator which returns the same word on every draw
newtype ConstGen = ConstGen Word64

instance StatefulGen ConstGen IO where
  uniformWord64 (ConstGen w) = return w
#if MIN_VERSION_random(1,3,0)
  uniformByteArrayM isPinned n (ConstGen w) =
    stToIO (Random.fillByteArrayST isPinned n (return w))
#endif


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
