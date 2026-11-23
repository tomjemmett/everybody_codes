module TimeQuest where

import GHC.Clock (getMonotonicTimeNSec)
import Text.Printf (printf)

timeQuest :: IO a -> IO a
timeQuest action = do
  start <- getMonotonicTimeNSec
  result <- action
  end <- getMonotonicTimeNSec
  printf "Elapsed: %.2fs\n" (fromIntegral (end - start) / 1e9 :: Double)
  pure result