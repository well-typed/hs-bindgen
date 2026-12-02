-- | File system utilities
module Test.Common.Util.FS (
    DirEntry (..)
  , listDirectoryRecursive
  , listDirectoryRecursiveFiles
  ) where

import Data.Foldable (foldlM)
import Data.Set (Set)
import Data.Set qualified as Set
import GHC.Stack (HasCallStack)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath ((</>))
import Text.Printf (printf)

data DirEntry a = Dir !a | File !a
  deriving stock (Show, Eq, Ord, Functor)

-- | List all files and directories in the given directory and recursively in all
-- sub-directories.
--
-- The prefix of the returned file paths is the given directory.
listDirectoryRecursive :: HasCallStack => FilePath -> IO (Set (DirEntry FilePath))
listDirectoryRecursive = go Set.empty
  where
    go :: Set (DirEntry FilePath) -> FilePath -> IO (Set (DirEntry FilePath))
    go !acc path = do
      entries <- listDirectory path
      forFoldlM acc entries $ \ !acc' entry -> do
        let path' = path </> entry
        isFile <- doesFileExist path'
        if isFile then
          pure (File path' `Set.insert` acc')
        else do
          isDirectory <- doesDirectoryExist path'
          if isDirectory then
            go (Dir path' `Set.insert` acc') path'
          else
            error $ printf
              "listDirectoryRecursive: %s is not a file or directory"
              (show path')

    -- 'foldlM' with the function argument last
    forFoldlM :: (Foldable t, Monad m) => b -> t a -> (b -> a -> m b) -> m b
    forFoldlM z xs f = foldlM f z xs

-- | List all files in the given directory and recursively in all
-- sub-directories.
--
-- The prefix of the returned file paths is the given directory.
listDirectoryRecursiveFiles :: HasCallStack => FilePath -> IO (Set FilePath)
listDirectoryRecursiveFiles dir = do
    dirEntries <- listDirectoryRecursive dir
    pure $ mapMaybe isFile dirEntries
  where
    isFile :: DirEntry a -> Maybe a
    isFile (File x) = Just x
    isFile Dir{}    = Nothing

    -- "Data.Set" has a @mapMaybe@ function since @containers-0.8.1@, but we'd
    -- like to support older versions too so we instead define our own
    -- @mapMaybe@ here
    mapMaybe :: Ord b => (a -> Maybe b) -> Set a -> Set b
    mapMaybe f = Set.foldl go Set.empty
      where
        go !acc entry = case f entry of
          Nothing -> acc
          Just path -> Set.insert path acc
