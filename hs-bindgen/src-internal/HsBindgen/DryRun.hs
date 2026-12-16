-- | What a dry run lists, in single-header and in library mode
--
-- A dry run of @hs-bindgen-cli preprocess@ checks the files that an
-- @hs-bindgen@ run would write, then writes nothing. Both modes describe these
-- files with one 'DryRunListing': each base module with the headers its
-- bindings come from, and the path of every file. The CLI prints the listing
-- with 'renderDryRunListing'.
--
-- Single-header mode has at most one base module. Library mode has one for
-- each unit that writes a file (see "HsBindgen.Library"). The global callback
-- module of library mode binds no declaration of its own, so it appears among
-- the files only.
module HsBindgen.DryRun (
    -- * Listing
    DryRunListing(..)
  , renderDryRunListing
    -- * Headers of a base module
  , ModuleHeaders(..)
  , moduleHeaders
  , headerIncludeArgs
  ) where

import Data.Containers.ListUtils (nubOrdOn)
import Data.List qualified as List
import Data.Map.Strict qualified as Map
import Data.Maybe (listToMaybe)
import System.FilePath (isRelative, makeRelative, splitDirectories)
import System.FilePath.Posix qualified as Posix

import Clang.HighLevel.Types (singleLocPath)
import Clang.Paths (RealPath, getRealPath)

import HsBindgen.Config.Prelims (BaseModuleName, baseModuleNameToString)
import HsBindgen.Frontend.DeclDB (DeclDB)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Translation (DeclIdPair (..))

{-------------------------------------------------------------------------------
  Listing
-------------------------------------------------------------------------------}

-- | What an @hs-bindgen@ run writes, as a dry run lists it
data DryRunListing = DryRunListing {
      -- | Each base module with the headers its bindings come from
      modules :: [ModuleHeaders]
      -- | The path of every file the @hs-bindgen@ run writes, in the order of
      -- the writes
    , files   :: [FilePath]
    }
  deriving stock (Show, Eq)

-- | The lines that a dry run prints on standard output
--
-- First comes one line per base module, sorted by base module, such as
-- @M: a.h, b.h@. Then come an empty line and the paths of the files, sorted.
-- The empty line only appears when both parts have lines.
renderDryRunListing :: DryRunListing -> [String]
renderDryRunListing listing =
    List.intercalate [""] $ filter (not . null) [
        map renderModuleLine $ List.sortOn (.baseModule) listing.modules
      , List.sort listing.files
      ]

-- | The line of a base module, such as @M: a.h, b.h@
--
-- A base module with no headers prints as @M:@.
renderModuleLine :: ModuleHeaders -> String
renderModuleLine m =
    baseModuleNameToString m.baseModule ++ ":" ++ headers
  where
    headers :: String
    headers = case m.headers of
      [] -> ""
      hs -> ' ' : List.intercalate ", " (map (.path) hs)

{-------------------------------------------------------------------------------
  Headers of a base module
-------------------------------------------------------------------------------}

-- | A base module and the headers its bindings come from
--
-- The base module is the name of the family of modules that hold the
-- bindings, one per binding category
-- (see 'HsBindgen.Config.Prelims.fromBaseModuleName').
data ModuleHeaders = ModuleHeaders {
      baseModule :: BaseModuleName
      -- | Each header once, ordered by its first binding (see 'moduleHeaders')
    , headers    :: [C.HashIncludeArg]
    }
  deriving stock (Show, Eq)

-- | The headers of a base module, from the declarations it binds
--
-- The caller decides which declarations make up the base module, and passes
-- them in the order of their bindings. A typedef squashed into one of them
-- counts too, right after it, because the binding of the declaration also
-- covers the typedef. Each header that holds one of these declarations is
-- listed once, where its first binding is. Macros defined by root directives
-- or @-D@ options are in no header, so the list can be empty.
--
-- A header appears as it was @#include@d when that spelling reaches it from
-- one of the include directories. Otherwise it appears relative to the first
-- include directory that contains it. With the include directory above
-- @geometry@, the header that @geometry\/io\/svg-export.h@ includes as
-- @..\/shape.h@ appears as @geometry\/shape.h@. A header under no include
-- directory keeps its @#include@ spelling.
moduleHeaders ::
     forall l.
     [FilePath]       -- ^ The @-I@ directories, canonicalized
  -> DeclDB l Final   -- ^ Holds the typedefs squashed into the declarations
  -> BaseModuleName
  -> [C.Decl l Final] -- ^ The declarations of the base module, in binding order
  -> ModuleHeaders
moduleHeaders includeDirs db name decls = ModuleHeaders{
      baseModule = name
    , headers    = map snd $ nubOrdOn fst headerArgs
    }
  where
    -- All declarations in a header have the same include argument, so it does
    -- not matter which one 'nubOrdOn' keeps.
    headerArgs :: [(RealPath, C.HashIncludeArg)]
    headerArgs = [
        (path, printed path info.includeArg)
      | declInfo <- concatMap bound decls
      , C.InHeader path   <- [singleLocPath declInfo.loc]
      , C.FromHeader info <- [declInfo.origin]
      ]

    -- A declaration, then the typedefs squashed into it
    bound :: C.Decl l Final -> [C.DeclInfo]
    bound decl =
        decl.info : Map.findWithDefault [] decl.id.declId squashedInto

    squashedInto :: Map C.DeclId [C.DeclInfo]
    squashedInto = Map.fromListWith (flip (++)) [
        (target.c, [info])
      | (_, DeclDB.Squashed info target) <- DeclDB.toList db
      ]

    -- The #include spelling if it reaches the header from an include
    -- directory, else the path relative to the first one that contains it
    printed :: RealPath -> C.HashIncludeArg -> C.HashIncludeArg
    printed path arg
      | arg `elem` relative = arg
      | otherwise           = fromMaybe arg (listToMaybe relative)
      where
        relative :: [C.HashIncludeArg]
        relative = headerIncludeArgs includeDirs path

-- | The names of a header relative to each include directory that contains
-- it, such as @rpm\/argv.h@ for the header @\/usr\/include\/rpm\/argv.h@ and
-- the include directory @\/usr\/include@
--
-- An @hs-bindgen@ run with the same include directories finds the header by
-- each of these names. A binding specification of library mode gives the
-- headers of each entry this way, so that such an @hs-bindgen@ run can read
-- the specification back. A dry run prints the first of them when the
-- @#include@ spelling of the header is not one of them (see 'moduleHeaders').
headerIncludeArgs :: [FilePath] -> RealPath -> [C.HashIncludeArg]
headerIncludeArgs includeDirs header = [
      C.HashIncludeArg (Posix.joinPath (splitDirectories relPath))
    | dir <- includeDirs
    , let relPath = makeRelative dir (getRealPath header)
    , isRelative relPath
    ]
