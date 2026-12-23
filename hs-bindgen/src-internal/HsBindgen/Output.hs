-- | Decide which files a binding request will produce. All decisions use
-- the binding plans, so we can detect collisions before generating Haskell
-- declarations. "HsBindgen.Artefact.Bindings" renders and queues the files.
module HsBindgen.Output (
    BindingOutput(..)
  , planOutput
  , UnitOutput(..)
  , OutputFile(..)
  , FileKind(..)
  , FileLocation(..)
  , RelativeToOutputDir(..)
  , fileLocationToPath
  , bindingSpecFileName
  , PlanError(..)
  , LibraryMsg(..)
  ) where

import Data.Char qualified as Char
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import System.FilePath ((</>))
import Text.SimplePrettyPrint (hsep, nest, string, text, vcat, ($$))
import Text.SimplePrettyPrint qualified as PP

import Clang.Paths (RealPath, getRealPath)

import HsBindgen.Backend (Bindings (..))
import HsBindgen.Backend.Category
import HsBindgen.Backend.Hs.Translation (declCategories)
import HsBindgen.Backend.Plan
import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Config.Prelims
import HsBindgen.Frontend.Placement
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Util.Tracer

-- | How to group bindings into modules and where to write them.
data BindingOutput (m :: Mode) where
  -- | Write a single module to the path supplied by the literate preprocessor.
  LiterateFile  :: FilePath -> BindingOutput Single
  -- | Combine all selected binding categories into a single module.
  CombinedFile  :: FilePath -> Maybe FilePath -> BindingOutput Single
  -- | Generate a separate module for each nonempty binding category.
  CategoryFiles :: FilePath -> Maybe FilePath -> BindingOutput Single
  -- | Split each library unit into category modules with an optional spec.
  LibraryFiles  :: FilePath -> Maybe FilePath -> BindingOutput Library

-- | The files planned for one unit, paired with the bindings needed to
-- render them. An empty list lets us report a header that lost all its
-- bindings to filtering, without reserving its module name.
data UnitOutput m l = UnitOutput {
      unit     :: Unit m
    , bindings :: Bindings l
    , files    :: [OutputFile]
    }

-- | The kind determines which renderer supplies the contents.
data FileKind = CombinedModule | CategoryModule Category | BootFile | SpecFile
  deriving stock (Show, Eq, Ord)

-- | A destination and the description to report when writing it.
data OutputFile = OutputFile {
      location    :: FileLocation
    , kind        :: FileKind
    , description :: String
    }
  deriving stock (Show)

-- | A caller can supply an exact path or let the module name determine
-- the path relative to an output directory.
data FileLocation =
      UserSpecified FilePath
    | RelativeFileLocation RelativeToOutputDir
  deriving stock (Show, Generic)

-- | Keep the directory separate so collision checks can compare local
-- paths for Haskell files and binding specs separately.
data RelativeToOutputDir = RelativeToOutputDir {
      outputDir :: FilePath
    , localPath :: FilePath
    }
  deriving stock (Show, Generic)

-- | The path to write or list in a dry run.
fileLocationToPath :: FileLocation -> FilePath
fileLocationToPath = \case
    UserSpecified p -> p
    RelativeFileLocation relative -> relative.outputDir </> relative.localPath

-- | A rejected placement or a collision between outputs.
data PlanError =
    PlacementFailed PlacementError
  | ModuleNameCollision BaseModuleName
      (Unit Library, NonEmpty OutputFile) (Unit Library, NonEmpty OutputFile)
  | OutputPathCollision (Unit Library, OutputFile) (Unit Library, OutputFile)
  deriving stock (Show)

-- | Trace messages emitted by a library file request.
data LibraryMsg =
    -- | A library header whose unit writes no file: the selection kept none of
    -- its declarations, or they only have bindings in categories the user
    -- excluded. Carries the base module of the unit.
    LibraryEmptyUnit BaseModuleName RealPath
    -- | This library request needs boot files for an import cycle.
  | LibraryAutoBootFiles
    -- | Base module and declaration count for a planned vendor unit.
    -- Dry runs report this too.
  | LibraryVendorModule BaseModuleName Int
    -- | The declarations of the vendor module, at a lower level than
    -- 'LibraryVendorModule', since there can be hundreds of them
  | LibraryVendorDecls BaseModuleName (NonEmpty C.DeclId)
    -- | The files the @hs-bindgen@ run writes differ from the files the plan
    -- predicted.
    -- Carries the planned paths and the written paths. This is a bug in
    -- @hs-bindgen@: the plan decides output path collisions, so it must predict
    -- the files that are written.
  | LibraryOutputMismatch [FilePath] [FilePath]
  deriving stock (Show)

instance PrettyForTrace LibraryMsg where
  prettyForTrace = \case
    LibraryEmptyUnit base path -> hsep [
        "Library module"
      , string (baseModuleNameToString base)
      , "for header"
      , string (getRealPath path)
      , "has no declarations after filtering"
      ]
    LibraryAutoBootFiles -> hsep [
        "Some types modules form an import cycle."
      , "Generating boot files for them automatically"
      ]
    LibraryVendorModule base count -> hsep [
        "Library module"
      , string (baseModuleNameToString base)
      , "holds"
      , string (show count)
      , if count == 1 then "declaration" else "declarations"
      , "from outside the --library directories"
      ]
    LibraryVendorDecls base declIds ->
      hsep [
          "Library module"
        , string (baseModuleNameToString base)
        , "holds:"
        ]
      $$ nest 2 (vcat (map (text . C.renderDeclId) (NonEmpty.toList declIds)))
    LibraryOutputMismatch planned written ->
      "The files written differ from the library plan"
      $$ nest 2 (vcat [
          title $$ nest 2 (vcat (map string paths))
        | (title, paths) <- [
              ("planned, not written:", planned List.\\ written)
            , ("written, not planned:", written List.\\ planned)
            ]
        , not (null paths)
        ])

instance IsTrace SafeLevel LibraryMsg where
  getDefaultLogLevel = \case
    LibraryEmptyUnit{}              -> SafeNotice
    LibraryAutoBootFiles            -> SafeInfo
    LibraryVendorModule{}           -> SafeNotice
    LibraryVendorDecls{}            -> SafeInfo
    LibraryOutputMismatch{}         -> SafeNotice
  getSource = const HsBindgen
  getTraceId = const "library"

-- | Check the whole request before rendering any files. In library mode,
-- two headers can produce the same base module even if their file paths
-- differ. Check names first so the diagnostic lists both families of files.
planOutput ::
     BindingOutput m
  -> ByUnit m (Bindings l)
  -> Either PlanError [UnitOutput m l]
planOutput request byUnit = do
    let outputs = toList (mapWithUnit outputFor byUnit)
    case request of
      LibraryFiles{} -> checkModuleNames outputs >> checkOutputPaths outputs
      _              -> pure ()
    pure outputs
  where
    outputFor unit bindings =
      UnitOutput unit bindings (filesFor request unit bindings.plan)

filesFor :: BindingOutput m -> Unit m -> BindingPlan l -> [OutputFile]
filesFor request unit plan = case request of
    LiterateFile path      -> [combined (UserSpecified path)]
    CombinedFile dir spec  ->
      combined (relative dir (hsPath Nothing)) : standalone spec
    CategoryFiles dir spec -> modules dir ++ standalone spec
    LibraryFiles dir specs -> modules dir ++ librarySpecs specs
  where
    name = fromBaseModuleName plan.baseModule
    hsPath = Hs.moduleNamePath . name
    relative dir = RelativeFileLocation . RelativeToOutputDir dir

    -- The build can depend on the combined module even when it is empty.
    combined loc = OutputFile loc CombinedModule "bindings"

    categories = Set.filter (categoryIncluded plan.categoryChoice) $
         foldMap declCategories plan.decls
      <> Set.fromList [plan.callbackCategory | not (null plan.instances)]
    hasTypes = CType `Set.member` categories

    modules dir = [
          OutputFile (relative dir (hsPath (Just cat))) (CategoryModule cat)
                     (description cat)
        | cat <- Set.toList categories
        ] ++ [
          OutputFile (relative dir (Hs.moduleNameBootPath (name (Just CType))))
                     BootFile "Boot file"
        | hasTypes, not (Set.null plan.sourcePeers)
        ]

    description :: Category -> String
    description cat = case unit of
      RootUnit     -> "Bindings (" ++ show cat ++ ")"
      CallbackUnit -> "Global callback module"
      _            -> "Bindings"

    standalone spec = [
        OutputFile (UserSpecified path) SpecFile "Binding specifications"
      | Just path <- [spec]
      ]
    librarySpecs Nothing = []
    librarySpecs (Just dir) = [
        OutputFile (relative dir path) SpecFile "Binding specification"
      | hasTypes || not (Map.null plan.squashedIn)
      , let path = bindingSpecFileName (BindingSpec.getFormat dir)
                     (name (Just CType))
      ]

-- | Does the user's category choice keep the module of a category?
categoryIncluded :: ByCategory Choice -> Category -> Bool
categoryIncluded choice = \case
    CType     -> included choice.cType
    CTerm cat -> included (view (lensForTermCategory cat) choice)
  where
    included :: Choice lvl -> Bool
    included = \case
      ExcludeCategory       -> False
      IncludeTypeCategory   -> True
      IncludeTermCategory _ -> True

-- | Reject two units with the same base module
--
-- 'baseModuleFromPath' can assign the same name to different headers.
-- For example, @_foo.h@ and @foo.h@ both get @Lib.Foo@. Selecting just
-- @foo.h@ must succeed, so wait until we know which units write files.
-- The vendor unit participates too, since @vendor.h@ can clash with it.
--
-- Even disjoint paths can belong to units with the same base module.
--
-- > // lib/_foo.h
-- > struct point { int x, y; };
-- >
-- > // lib/foo.h
-- > int area(int w, int h);
--
-- @_foo.h@ writes @Lib\/Foo.hs@, and @foo.h@ writes @Lib\/Foo\/Safe.hs@,
-- @Lib\/Foo\/Unsafe.hs@ and @Lib\/Foo\/FunPtr.hs@. No path appears twice,
-- so 'checkOutputPaths' finds nothing. Yet @Lib.Foo@ and @Lib.Foo.Safe@
-- would look like the bindings of one header.
--
-- Base modules that differ only in case, such as @Lib.Point@ and @Lib.POINT@,
-- are different. 'checkOutputPaths' rejects them if they write the same file
-- on a case-insensitive file system.
checkModuleNames :: [UnitOutput Library l] -> Either PlanError ()
checkModuleNames outputs =
    case [ (base, a, b) | (base, a : b : _) <- Map.toList byBase ] of
      [] -> Right ()
      (base, firstUnit, other) : _ ->
        Left $ ModuleNameCollision base firstUnit other
  where
    byBase = Map.map reverse $ Map.fromListWith (++) [
        (bindings.plan.baseModule, [(unit, files)])
      | UnitOutput unit bindings planned <- outputs
      , unit /= CallbackUnit
      , Just files <- [NonEmpty.nonEmpty planned]
      ]

-- | The name of the binding specification file of a module, such as
-- @Lib.Geo.Point.bindingspec.yaml@
bindingSpecFileName :: BindingSpec.Format -> Hs.ModuleName -> FilePath
bindingSpecFileName format modName =
    Hs.moduleNameToString modName ++ case format of
      BindingSpec.FormatJSON -> ".bindingspec.json"
      BindingSpec.FormatYAML -> ".bindingspec.yaml"

-- | Reject two output files with the same path
--
-- Paths are compared within each root, ignoring case. On a case-insensitive
-- file system (the default on macOS and Windows), paths that differ only in
-- case name the same file. The check ignores case on every system, so an
-- @hs-bindgen@ run that succeeds on Linux also succeeds on macOS.
--
-- For example, @Point.h@ and @POINT.h@ get the base modules @Lib.Point@ and
-- @Lib.POINT@. If both have types, they write @Lib\/Point.hs@ and
-- @Lib\/POINT.hs@, one file on macOS, and the @hs-bindgen@ run is rejected. If
-- one has only types and the other only functions, they write @Lib\/Point.hs@
-- and @Lib\/POINT\/Safe.hs@ (and so on), and the @hs-bindgen@ run succeeds.
--
-- Two files can have the same path without their units sharing a base module:
-- a header @a\/safe.h@ has the types module @Lib.A.Safe@, which is also the
-- name of the @Safe@ module of @a.h@.
checkOutputPaths :: [UnitOutput Library l] -> Either PlanError ()
checkOutputPaths outputs =
    case [ (f1, f2) | f1 : f2 : _ <- Map.elems byPath ] of
      []           -> Right ()
      (f1, f2) : _ -> Left (OutputPathCollision f1 f2)
  where
    -- The spec directory and Haskell output directory are separate logical
    -- roots, even when the caller supplied the same path for both.
    byPath = Map.map reverse $ Map.fromListWith (++) [
        ( (file.kind == SpecFile, map Char.toLower (outputPath file))
        , [(unit, file)]
        )
      | UnitOutput unit _ files <- outputs
      , file <- files
      ]

outputPath :: OutputFile -> FilePath
outputPath file = case file.location of
    UserSpecified path            -> path
    RelativeFileLocation relative -> relative.localPath

instance PrettyForTrace PlanError where
  prettyForTrace = \case
    ModuleNameCollision m (h1, files1) (h2, files2) ->
      PP.vcat [
          PP.hsep [
              "Module name collision:"
            , prettyUnit h1
            , "and"
            , prettyUnit h2
            , "both get the module name"
            , prettyForTrace m
            ]
        , PP.nest 2 $ PP.vcat [
              PP.hsep [
                  prettyUnit h
                , writes h
                , PP.string $ List.intercalate ", " $
                    List.sort (map outputPath (NonEmpty.toList files))
                ]
            | (h, files) <- [(h1, files1), (h2, files2)]
            ]
        ]
    PlacementFailed (NoHeadersFound dirs) ->
      PP.hsep [
          "No C headers found under library"
        , if length dirs == 1 then "directory:" else "directories:"
        , PP.string (List.intercalate ", " (toList dirs))
        ]
    OutputPathCollision (u1, f1) (u2, f2) ->
      PP.hsep [
          "Output path collision:"
        , PP.string (outputPath f1)
        , PP.parens (prettyOrigin u1 f1.kind)
        , "vs"
        , PP.string (outputPath f2)
        , PP.parens (prettyOrigin u2 f2.kind)
        ]
    where
      prettyOrigin :: Unit Library -> FileKind -> PP.CtxDoc
      prettyOrigin CallbackUnit _ = "global callback module"
      prettyOrigin unit kind = PP.hsep [what, "of", prettyUnit unit]
        where
          what = case kind of
            CombinedModule     -> "combined module"
            CategoryModule cat -> categoryModule cat
            BootFile           -> "boot file"
            SpecFile           -> "binding specification"

      prettyUnit :: Unit Library -> PP.CtxDoc
      prettyUnit = \case
        LibraryUnit header -> PP.string (getRealPath header)
        VendorUnit         -> "the vendor declarations"
        CallbackUnit       -> "the global callback module"

      -- The verb after 'prettyUnit', in agreement with it
      writes :: Unit Library -> PP.CtxDoc
      writes = \case
        LibraryUnit _ -> "writes"
        VendorUnit    -> "write"
        CallbackUnit  -> "writes"

      categoryModule :: Category -> PP.CtxDoc
      categoryModule = \case
        CType           -> "Types module"
        CTerm CCallback -> "Callback module"
        CTerm CSafe     -> "Safe module"
        CTerm CUnsafe   -> "Unsafe module"
        CTerm CFunPtr   -> "FunPtr module"
        CTerm CGlobal   -> "Global module"
