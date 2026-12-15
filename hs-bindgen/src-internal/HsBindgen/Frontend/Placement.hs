module HsBindgen.Frontend.Placement (
    Mode(..)
  ) where

-- | How many units a run can produce. This is independent of file layout.
data Mode = Single | Library
