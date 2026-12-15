module HsBindgen.Frontend.Placement (
    Mode(..)
  , ModeConfig(..)
  , PlacementError(..)
  ) where

import HsBindgen.Imports

-- | How many units a run can produce. This is independent of file layout.
data Mode = Single | Library

-- | The mode chosen by the caller. The CLI passes the directories from
-- @--library@ here. Both modes can take several input headers.
data ModeConfig (m :: Mode) where
  SingleHeaderMode :: ModeConfig Single
  LibraryMode      :: NonEmpty FilePath -> ModeConfig Library

-- | No active declaration is in a header under the given directories.
newtype PlacementError = NoHeadersFound (NonEmpty FilePath)
  deriving stock (Show)
