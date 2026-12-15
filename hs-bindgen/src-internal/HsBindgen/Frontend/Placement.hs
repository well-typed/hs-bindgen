module HsBindgen.Frontend.Placement (
    Mode(..)
  , ModeConfig(..)
  , Unit(..)
  , Placement(..)
  , unitBaseModule
  , placedUnits
  , PlacementError(..)
  , placeDecls
  , unitOf
  , lookupBaseModule
  , baseModuleFromPath
  ) where

import Data.Char qualified as Char
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import System.FilePath (dropExtension, makeRelative, splitDirectories)

import Clang.HighLevel.Types (singleLocPath)
import Clang.Paths (RealPath, getRealPath)

import HsBindgen.Errors (panicPure)
import HsBindgen.Frontend.Predicate (findLibraryDir)
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs (BaseModuleName (..))
import HsBindgen.IR.Pass (Id)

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

{-------------------------------------------------------------------------------
  Placement
-------------------------------------------------------------------------------}

-- | The unit and base module of every declaration that 'placeDecls' places
--
-- 'placeDecls' places every declaration that is still active after the
-- @ResolveBindingSpecs@ pass. It leaves out the unusable declarations, such as
-- a struct that failed to parse. It also leaves out the declarations that a
-- prescriptive binding specification omits, or that an external one replaces.
-- A library declaration has its header under a
-- @--library@ directory, and goes to the unit of that header. Every other
-- declaration is a vendor declaration, and goes to the unit of the vendor
-- declarations, whose base module is @\<base\>.Vendor@.
--
-- Two headers can get the same base module, such as @_foo.h@ and @foo.h@
-- (see 'baseModuleFromPath'). The placement keeps both. Whether that is an
-- error depends on which units end up writing files, so 'planLibrary' decides
-- (see 'checkModuleNames'). The vendor unit takes part too: a header such as
-- @vendor.h@ directly under a library directory also gets the base module
-- @Lib.Vendor@.
--
-- Until then, name mangling uses that base module for the declarations of
-- both headers: in their Haskell identifiers, and as the scope in which two
-- names clash. So a name in one header can clash with a name in the other,
-- even when the other header ends up writing nothing. With
--
-- > // lib/_foo.h
-- > struct x { int a; };
-- >
-- > // lib/foo.h
-- > typedef int x;
-- > int f(x v);
--
-- both @struct x@ and the typedef get the Haskell name @X@ in @Lib.Foo@. Name
-- mangling reports the clash and drops both, and @f@ with them, even when the
-- selection keeps only @foo.h@. Single-header mode reports the same clash for
-- these two headers.
--
-- A library header such as @vendor.h@ shares its base module with the vendor
-- declarations in the same way. Name mangling runs before the selection, so
-- it scopes the names of @vendor.h@ together with every vendor declaration,
-- also those that the selection drops later.
--
-- This is a known limitation. Avoiding it would need name mangling to scope
-- clashes by header rather than by base module. However, to hit this
-- limitation three things need to happen: two units with the same base module,
-- a selection that leaves one of them with nothing to write, and a tag in one
-- unit with the same name as an ordinary identifier, such as a typedef, in the
-- other.
--
data Placement = Placement {
      -- | The unit of every placed declaration
      unitOf           :: Map C.DeclId Unit
      -- | The base module of the vendor declarations, @\<base\>.Vendor@
    , vendorBaseModule :: BaseModuleName
    }

-- | A unit: one header under a @--library@ directory, or the vendor
-- declarations
--
-- 'LibraryUnit' carries the base module of the unit. It is the name of the
-- unit's family of modules and the scope of clashes between its Haskell names.
-- 'VendorUnit' is nullary; its base module lives in
-- 'Placement'.'vendorBaseModule'.
data Unit =
    -- | One header under a @--library@ directory
    LibraryUnit RealPath BaseModuleName
    -- | The vendor declarations: those of the headers outside every
    -- @--library@ directory, and those without a header
  | VendorUnit
  deriving stock (Show, Eq, Ord)

-- | The base module of a unit
--
-- The first argument is the vendor base module from the 'Placement'.
unitBaseModule :: BaseModuleName -> Unit -> BaseModuleName
unitBaseModule _                (LibraryUnit _ base) = base
unitBaseModule vendorBaseModule VendorUnit           = vendorBaseModule

-- | The distinct units in a placement
placedUnits :: Placement -> Set Unit
placedUnits placement = Set.fromList (Map.elems placement.unitOf)

-- | The unit of a placed declaration
--
-- Panics if 'placeDecls' never placed the declaration.
unitOf :: Placement -> C.DeclId -> Unit
unitOf placement declId =
    fromMaybe (notPlaced declId) (Map.lookup declId placement.unitOf)

-- | The base module of a declaration, if 'placeDecls' placed it
--
-- Name mangling needs this lookup. Besides the placed declarations, it meets
-- the declarations that a typedef refers to, and some of those are not
-- active: unusable ones, such as a struct that failed to parse, and ones that
-- a prescriptive binding specification omits. 'placeDecls' never places such
-- a declaration, and it generates nothing.
lookupBaseModule :: Placement -> C.DeclId -> Maybe BaseModuleName
lookupBaseModule placement declId =
    unitBaseModule placement.vendorBaseModule
      <$> Map.lookup declId placement.unitOf

notPlaced :: C.DeclId -> a
notPlaced declId =
    panicPure $ "library mode never placed the declaration " ++ show declId

-- | Place each declaration in its unit
--
-- Takes the active declarations after the @ResolveBindingSpecs@ pass, before
-- name mangling. That pass applies both kinds of binding specification.
--
-- Fails if no declaration has a header under a library directory.
placeDecls ::
     forall l p.
     (Id p ~ C.DeclId)
  => NonEmpty FilePath -- ^ Library directories (canonicalized)
  -> BaseModuleName -- ^ Base module of the @hs-bindgen@ run (e.g. @\"Lib\"@)
  -> [C.Decl l p]
  -> Either PlacementError Placement
placeDecls libraryDirs baseModule decls
    -- Report an @hs-bindgen@ run without library declarations rather than
    -- silently generating nothing.
    | not (any isLibraryUnit (Map.elems declUnits)) =
        Left (NoHeadersFound libraryDirs)
    | otherwise =
        Right Placement {
            unitOf           = declUnits
          , vendorBaseModule = vendorBase
          }
  where
    declUnits :: Map C.DeclId Unit
    declUnits = Map.fromList [
        (decl.id, placeDecl decl)
      | decl <- decls
      ]

    placeDecl :: C.Decl l p -> Unit
    placeDecl decl = case libraryHeader decl of
      Just (header, libDir) ->
        LibraryUnit header (baseModuleFromPath baseModule libDir header)
      Nothing ->
        VendorUnit

    isLibraryUnit :: Unit -> Bool
    isLibraryUnit (LibraryUnit _ _) = True
    isLibraryUnit VendorUnit        = False

    vendorBase :: BaseModuleName
    vendorBase = BaseModuleName $ baseModule.text <> ".Vendor"

    -- The header of a library declaration, with the library directory that
    -- contains it
    libraryHeader :: C.Decl l p -> Maybe (RealPath, FilePath)
    libraryHeader decl = do
        header <- C.declPathRealPath (singleLocPath decl.info.loc)
        libDir <- findLibraryDir (NonEmpty.toList libraryDirs) header
        pure (header, libDir)

{-------------------------------------------------------------------------------
  Base module derivation
-------------------------------------------------------------------------------}

-- | Derive the base module of a unit from the header's path.
--
-- Strips the library directory prefix and file extension, then converts
-- each path component into a valid Haskell module component: drop dots and
-- leading non-alphanumeric characters, replace other non-alphanumeric
-- characters with @_@, upper-case the first letter, and prefix with @C@ if the
-- component starts with a digit.
--
-- > baseModuleFromPath "Lib" "/inc" (RealPath "/inc/geo/point.h")
-- >   == BaseModuleName "Lib.Geo.Point"
--
-- Different headers can get the same name. Leading non-alphanumeric
-- characters are dropped (@_foo.h@ and @foo.h@), other ones become @_@
-- (@foo-bar.h@ and @foo_bar.h@), and the first letter is upper-cased (@Foo.h@
-- and @foo.h@). 'planLibrary' accepts such a pair only when one of the two
-- headers writes no file (see 'checkModuleNames'). Names that differ in case
-- past the first letter, such as @Lib.Point@ and @Lib.POINT@, are different
-- base modules. 'planLibrary' rejects them only if they write the same file on
-- a case-insensitive file system (see 'checkOutputPaths').
baseModuleFromPath ::
     BaseModuleName -- ^ Base module of the @hs-bindgen@ run, the prefix
  -> FilePath       -- ^ Library directory
  -> RealPath       -- ^ Header path (absolute, canonical)
  -> BaseModuleName
baseModuleFromPath (BaseModuleName base) libDir header =
    BaseModuleName $ base <> "." <> Text.intercalate "." components
  where
    relPath = makeRelative libDir (getRealPath header)
    components =
      map (sanitizeComponent . Text.pack) $
        splitDirectories (dropExtension relPath)

-- | Sanitize a single path component into a valid Haskell module component.
sanitizeComponent :: Text.Text -> Text.Text
sanitizeComponent t = case Text.uncons stripped of
    Nothing       -> "C"
    Just (c, rest)
      | Char.isDigit c -> "C" <> stripped
      | otherwise      -> Text.cons (Char.toUpper c) rest
  where
    sanitized = Text.map (\c -> if Char.isAlphaNum c then c else '_')
              $ Text.filter (/= '.') t
    stripped  = Text.dropWhile (not . Char.isAlphaNum) sanitized
