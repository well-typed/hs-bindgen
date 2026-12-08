module HsBindgen.Macro.Undefs (
    getUndefs
  ) where

import Data.Maybe
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text qualified as Text

import HsBindgen.Macro.UniqueExpansion.Types

getUndefs :: FilePath -> IO (Set Undefinition)
getUndefs path = do
    contents <- readFile path
    pure $ getUndefs' contents

getUndefs' :: String -> Set Undefinition
getUndefs' contents = Set.fromList $ mapMaybe goLine ls
  where
    ls = lines contents

    goLine :: String -> Maybe Undefinition
    goLine l
      | "#undef" : name : _ <- ws
      = Just (Undefinition (Name (Text.pack name)))
      | otherwise
      = Nothing
      where
        ws = words l
