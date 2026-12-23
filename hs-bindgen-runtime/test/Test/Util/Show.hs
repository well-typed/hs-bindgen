module Test.Util.Show (
    showRangesOf
  ) where

import Text.Printf

showRangesOf :: Int -> Int -> String
showRangesOf range n
  | range <= 0 = error "showRangesOf: range must be larger than 0"
  | n == 0     = "n == 0"
  | m == 0     = printf "%d < n < %d" lb ub
  | otherwise  = printf "%d <= n < %d" lb ub
  where
    m = n `div` range
    lb = m * range
    ub = (m + 1) * range
