-- | Assign base modules before mangling names. Selection can later remove
-- declarations, but it does not change the unit of a surviving declaration.
-- Two headers can have the same base module. Keep both until the file
-- request tells us whether both write anything.
module HsBindgen.Frontend.Placement (
    Mode(..)
  , ModeConfig(..)
  , Unit(..)
  , ByUnit(..)
  , mapWithUnit
  , Placement
  , baseModules
  , PlacementError(..)
  , placeDecls
  , unitOf
  , lookupBaseModule
  , baseModuleFromPath
  ) where

import Data.Char qualified as Char
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import System.FilePath (dropExtension, makeRelative, splitDirectories)

import Clang.HighLevel.Types (singleLocPath)
import Clang.Paths (RealPath, getRealPath)

import HsBindgen.Frontend.DeclDB (DeclDB)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Predicate (findLibraryDir)
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs (BaseModuleName (..))

-- | How many units a run can produce. This is independent of file layout.
data Mode = Single | Library

-- | The mode chosen by the caller. The CLI passes the directories from
-- @--library@ here. Both modes can take several input headers.
data ModeConfig (m :: Mode) where
  SingleHeaderMode :: ModeConfig Single
  LibraryMode      :: NonEmpty FilePath -> ModeConfig Library

-- | A unit groups the declarations and instances we generate together.
-- One unit can produce several modules, such as @Geometry.Shape@ and
-- @Geometry.Shape.Safe@. Two units can have the same base module name.
data Unit (m :: Mode) where
  -- | All input headers share the root in single-header mode.
  RootUnit     :: Unit Single
  -- | The canonical path distinguishes headers such as @foo.h@ and @_foo.h@.
  LibraryUnit  :: RealPath -> Unit Library
  -- | Declarations outside the library directories, including root macros.
  VendorUnit   :: Unit Library
  -- | Instances for raw function types shared across the library.
  -- Only the backend knows whether the selected declarations need them.
  CallbackUnit :: Unit Library

deriving stock instance Eq   (Unit m)
deriving stock instance Ord  (Unit m)
deriving stock instance Show (Unit m)

-- | One value per unit. Single-header mode always has a root, even when
-- selection drops every declaration. Library traversal visits headers in
-- path order, then the vendor and finally the shared callbacks.
--
-- The backend uses 'mapWithUnit' to turn each 'BaseModuleName' into a
-- @BindingPlan@, then 'traverse' to set up the cached @Bindings@. Both
-- operations change the value type while preserving the units and their order.
data ByUnit (m :: Mode) a where
  SingleUnit   :: a -> ByUnit Single a
  LibraryUnits :: Map (Unit Library) a -> ByUnit Library a

deriving stock instance Functor     (ByUnit m)
deriving stock instance Foldable    (ByUnit m)
deriving stock instance Traversable (ByUnit m)

-- | Like 'fmap', with the unit that owns each value.
mapWithUnit :: (Unit m -> a -> b) -> ByUnit m a -> ByUnit m b
mapWithUnit f (SingleUnit x)    = SingleUnit (f RootUnit x)
mapWithUnit f (LibraryUnits xs) = LibraryUnits (Map.mapWithKey f xs)

-- | Name mangling and the backend must agree on where a declaration belongs.
-- 'placeDecls' fixes this assignment before selection. No C declaration
-- belongs to 'CallbackUnit'.
newtype Placement m = Placement (ByUnit m BaseModuleName)

-- | The name of each unit's family of modules, including units that
-- selection may later leave empty.
baseModules :: Placement m -> ByUnit m BaseModuleName
baseModules (Placement modules) = modules

-- | No active declaration is in a header under the given directories.
newtype PlacementError = NoHeadersFound (NonEmpty FilePath)
  deriving stock (Show)
  deriving anyclass (Exception)

-- | Use the same canonical directories as the header predicates. External
-- and omitted declarations have already left the active set.
placeDecls ::
     ModeConfig m
  -> BaseModuleName
  -> DeclDB l ResolveBindingSpecs
  -> Either PlacementError (Placement m)
placeDecls SingleHeaderMode base _ = Right (Placement (SingleUnit base))
placeDecls (LibraryMode dirs) base db
    | Map.null (Map.delete VendorUnit modules) = Left (NoHeadersFound dirs)
    | otherwise = Right (Placement (LibraryUnits modules))
  where
    modules = Map.fromList [
        place decl.info
      | decl <- DeclDB.active DeclDB.AnyOrder db
      ]

    place :: C.DeclInfo -> (Unit Library, BaseModuleName)
    place info
      | Just header <- headerOf info
      , Just dir <- findLibraryDir (toList dirs) header =
          (LibraryUnit header, baseModuleFromPath base dir header)
      | otherwise =
          (VendorUnit, BaseModuleName (base.text <> ".Vendor"))

headerOf :: C.DeclInfo -> Maybe RealPath
headerOf = C.declPathRealPath . singleLocPath . (.loc)

-- | Classify a declaration active at placement or in a subsequent pass.
-- Root macros and headers outside the library go to the vendor.
unitOf :: Placement m -> C.DeclInfo -> Unit m
unitOf (Placement SingleUnit{}) _ = RootUnit
unitOf (Placement (LibraryUnits modules)) info
  | Just header <- headerOf info
  , Map.member (LibraryUnit header) modules = LibraryUnit header
  | otherwise                              = VendorUnit

-- | Typedef analysis also asks about inactive tags. In single mode all
-- names share a scope. In library mode only active declarations have one.
lookupBaseModule ::
     Placement m
  -> DeclDB l ResolveBindingSpecs
  -> C.DeclId
  -> Maybe BaseModuleName
lookupBaseModule (Placement (SingleUnit base)) _ _ = Just base
lookupBaseModule placement@(Placement (LibraryUnits modules)) db declId = do
    DeclDB.Active decl <- DeclDB.lookupEntry declId db
    Map.lookup (unitOf placement decl.info) modules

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
-- and @foo.h@). The output checks reject such a pair when both headers
-- have files to write.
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
