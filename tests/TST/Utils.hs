{-# LANGUAGE CPP                   #-}
{-# LANGUAGE MultiParamTypeClasses #-}
-- |
-- Helpers for tests
module TST.Utils where

import Data.Word
import System.Random.Stateful
#if MIN_VERSION_random(1,3,0)
import Control.Monad.ST (stToIO)
import qualified System.Random.Stateful as Random (SeedGen(..), fillByteArrayST)
#endif



-- Generator which returns the same word on every draw
newtype ConstGen = ConstGen Word64

instance StatefulGen ConstGen IO where
  uniformWord64 (ConstGen w) = return w
#if MIN_VERSION_random(1,3,0)
  uniformByteArrayM isPinned n (ConstGen w) =
    stToIO (Random.fillByteArrayST isPinned n (return w))
#endif
