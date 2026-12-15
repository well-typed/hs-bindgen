-- | Plan a library: place declarations in units, then plan the output
--
-- Library mode turns each C header under a @--library@ directory into a
-- /unit/: everything the @hs-bindgen@ run generates for that header. Only
-- headers that the @hs-bindgen@ run parses count, that is, the root headers and
-- the headers they include. A unit has one base module, derived from the header
-- path ('baseModuleFromPath'), such as @Lib.Geo.Point@. The base module is the
-- name of the family of modules that the unit can write, and it is the scope in
-- which name mangling checks the unit's Haskell names for clashes (see
-- 'Hs.Identifier').
-- A unit can write
--
-- * one module per binding category: the types module, which has the name of
--   the base module, @Lib.Geo.Point@, and its sub-modules @Lib.Geo.Point.Safe@,
--   @.Unsafe@, @.FunPtr@, @.Global@ and @.Callback@;
-- * a boot file for the types module;
-- * a binding specification file.
--
-- The /vendor declarations/ form one unit, with the base module
-- @Lib.Vendor@. They are the declarations of headers outside every library
-- directory, and the declarations without a header, such as the macros of
-- @--hash-define@. The unit holds those that the selection keeps, usually
-- because program slicing pulls in what the library uses.
--
-- One more module can be generated: the global callback module, such as
-- @Lib.Callback@. It holds the @ToFunPtr@ and @FromFunPtr@ instances of the raw
-- function types that mention a type the @hs-bindgen@ run generates, such as
-- @Ptr S -> IO ()@ for a field @void (*f)(struct s *)@ (see
-- "HsBindgen.Frontend.Pass.FunPtrInstances"). Two headers can use the same raw
-- function type, and one
-- shared module defines each instance only once. Function types that mention
-- no such type get no instance here.
-- @hs-bindgen-runtime@ provides instances for the common ones.
--
-- Library mode plans in two steps.
--
-- 1. 'placeDecls' runs before name mangling. It decides the unit of each
--    declaration, and derives the base module of each unit. Name mangling
--    needs nothing else.
-- 2. 'planLibrary' runs on the translation unit after the final selection. It
--    decides which declarations each unit gets, which units form import
--    cycles, which get boot files, and which files the @hs-bindgen@ run
--    writes. It then rejects the plan if two units have the same base module,
--    or two files the same path. The backend has not run yet, so a rejected
--    @hs-bindgen@ run writes nothing.
--
-- Intended for qualified import.
module HsBindgen.Library (
    PlanConfig(..)
  , Plan(..)
  , UnitPlan(..)
  , planLibrary
    -- * Output files
  , planOutputs
  , globalCallbackOutput
  , OutputFile(..)
  , OutputRoot(..)
  , OutputOrigin(..)
  , bindingSpecFileName
    -- * Errors
  , PlanError(..)
  ) where

import Data.Char qualified as Char
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe, maybeToList)
import Data.Set (Set)
import Data.Set qualified as Set
import Optics.Core (view)
import Text.SimplePrettyPrint qualified as PP

import Clang.HighLevel.Types (singleLocPath)
import Clang.Paths (RealPath, getRealPath)

import HsBindgen.Backend.Category (ByCategory (..), Category (..), Choice (..),
                                   TermCategory (..), lensForTermCategory)
import HsBindgen.Backend.Hs.Translation (callbackCategory, declCategories)
import HsBindgen.Backend.Plan (findSourcePeers)
import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Config.Prelims (BaseModuleName (..), fromBaseModuleName)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Frontend.Pass.MangleNames.IsPass (TypedefNewtype (..))
import HsBindgen.Frontend.Placement
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.FunPtrInstance
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Translation (DeclIdPair (..))
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Util.Tracer (PrettyForTrace (..))

{-------------------------------------------------------------------------------
  Plan
-------------------------------------------------------------------------------}

-- | What the plan needs from the configuration of the @hs-bindgen@ run
data PlanConfig = PlanConfig {
      -- | The base module of the @hs-bindgen@ run, @--module@, such as @Lib@
      baseModule        :: BaseModuleName
    , categoryChoice    :: ByCategory Choice
      -- | The format of the binding specification files, if the
      -- @hs-bindgen@ run writes them
    , bindingSpecFormat :: Maybe BindingSpec.Format
    }

-- | The units of a library
--
data Plan l = Plan {
      -- | The units that write at least one file: the units of library headers
      -- in header path order, then the unit of the vendor declarations
      units          :: [UnitPlan l]
      -- | The global callback module, if the @hs-bindgen@ run writes it, with
      -- the instances for raw function types ('HeadFunType') that it holds,
      -- in output order
    , globalCallback :: Maybe (Hs.ModuleName, NonEmpty FunPtrInstance)
    }

-- | The plan for one unit (see the module header)
data UnitPlan l = UnitPlan {
      -- | The base module of the unit: the name of its family of modules, and
      -- the scope in which its Haskell names must not clash
      baseModule   :: BaseModuleName
    , unit         :: Unit Library
      -- | The active declarations of the unit, in output order
    , decls        :: [C.Decl l Final]
      -- | The @ToFunPtr@ and @FromFunPtr@ instances for the newtypes of the
      -- unit ('HeadNewtype'), in output order
    , instances    :: [FunPtrInstance]
      -- | The typedefs squashed into a declaration of this unit, for the unit's
      -- binding specification
    , squashedIn   :: Map C.DeclId (RealPath, Hs.Name Hs.NsTypeConstr)
      -- | The declarations of the header that a prescriptive binding
      -- specification omits, each with the header that declares it, for the
      -- unit's binding specification
      --
      -- The map also holds each typedef squashed into one of those omitted
      -- declarations (see 'DeclDB.getOmitted'), with its own header. If the
      -- prescriptive specification omits @struct S@ from @b.h@, and @a.h@ has
      -- @typedef struct S S;@, both are in the map of @b.h@'s unit: @struct S@
      -- with @b.h@, and the typedef with @a.h@. The unit's binding
      -- specification has an @omit@ entry for each.
      --
      -- Empty for the unit of the vendor declarations. The placement knows only
      -- the library headers with active declarations, so the plan cannot tell
      -- the header of an omitted vendor declaration from a library header
      -- without them.
    , omitted      :: Map C.DeclId RealPath
      -- | The base modules of the other units in this unit's import cycle that
      -- its types refer to directly. Empty outside a cycle.
      --
      -- The types module imports the boot file of the types module of each of
      -- them with a @{-\# SOURCE \#-}@ import. A unit with source peers is in
      -- an import cycle, so its types module gets a boot file, and its
      -- callback code goes to its callback module.
    , sourcePeers  :: Set BaseModuleName
      -- | The binding categories that get a module, after the user's category
      -- choice
    , categories   :: Set Category
      -- | Every file the unit writes (see 'unitOutputs')
    , outputs      :: NonEmpty OutputFile
    }

-- | Plan the units and output files of a library
--
-- Takes the translation unit after the final selection. Each declaration that
-- is active there goes to the unit of its header, or to the unit of the vendor
-- declarations. The user's category choice decides which of its bindings are
-- written.
--
-- Fails if two units have the same base module (see 'checkModuleNames'), or
-- two output files the same path (see 'checkOutputPaths').
--
-- For example, with @--library lib --module Lib --enable-program-slicing@:
--
-- > // lib/a.h
-- > struct a { struct b *b; };
-- > int a_size(struct a *p);
-- >
-- > // lib/b.h
-- > struct b { struct a *a; };
-- >
-- > // lib/c.h, with vendor/v.h outside every library directory
-- > #include "v.h"
-- > struct c { struct v *v; };
--
-- * Program slicing selects the vendor declaration @struct v@, because
--   @struct c@ uses it. It goes to the vendor module @Lib.Vendor@, which
--   @Lib.C@ imports.
-- * The types of @Lib.A@ and @Lib.B@ refer to each other. Each module imports
--   the other with a @SOURCE@ import, so both get a boot file.
-- * The @hs-bindgen@ run writes @Lib\/A.hs@, @Lib\/A.hs-boot@,
--   @Lib\/A\/Safe.hs@, @Lib\/A\/Unsafe.hs@, @Lib\/A\/FunPtr.hs@,
--   @Lib\/B.hs@, @Lib\/B.hs-boot@, @Lib\/C.hs@ and @Lib\/Vendor.hs@.
planLibrary ::
     forall l.
     PlanConfig
  -> Placement Library
  -> C.TranslationUnit l Final
  -> [FunPtrInstance] -- ^ In output order
  -> Either PlanError (Plan l)
planLibrary config placement tu insts = do
    -- 1. The active declarations, in output order
    --
    -- A vendor declaration is active when the selection keeps it and no
    -- external binding specification covers it.
    let activeDecls :: [C.Decl l Final]
        activeDecls =
          DeclDB.active (DeclDB.outputOrder tu.includeGraph) tu.db

    -- 2. The SOURCE imports between the types modules of each import cycle
    let sourcePeers :: Map BaseModuleName (Set BaseModuleName)
        sourcePeers = findSourcePeers tu.db activeDecls

    -- 3. One unit per library header and one for the vendor declarations,
    -- without the units that write no file
    let declsByUnit :: Map (Unit Library) [C.Decl l Final]
        declsByUnit = Map.map reverse $ Map.fromListWith (++)
                    [ (unitOf placement decl.info, [decl])
                    | decl <- activeDecls
                    ]

        -- 'DeclDB.getOmitted' gives a typedef squashed into an omitted
        -- declaration the header of that declaration, which decides the unit.
        -- The entry keeps the header that declares the typedef, unless the
        -- typedef is in no header.
        omittedByHeader :: Map RealPath (Map C.DeclId RealPath)
        omittedByHeader = Map.fromListWith Map.union [
            (header, Map.singleton declId ownHeader)
          | (declId, header) <- Map.toList (DeclDB.getOmitted tu.db)
          , let ownHeader = fromMaybe header (declaringHeader declId)
          ]

        declaringHeader :: C.DeclId -> Maybe RealPath
        declaringHeader declId = do
          locs <- DeclDB.lookupLoc declId tu.db
          C.declPathRealPath (singleLocPath (C.declLocsMin locs))

        planUnit :: Unit Library -> BaseModuleName -> Maybe (UnitPlan l)
        planUnit unit base = do
            outputs <- NonEmpty.nonEmpty $
              unitOutputs
                config.bindingSpecFormat
                base
                unit
                unitSourcePeers
                categories
                squashedIn
            pure UnitPlan {
                baseModule   = base
              , unit         = unit
              , decls        = unitDecls
              , instances    = unitInstances
              , squashedIn   = squashedIn
              , omitted      = unitOmitted
              , sourcePeers  = unitSourcePeers
              , categories   = categories
              , outputs      = outputs
              }
          where
            unitDecls :: [C.Decl l Final]
            unitDecls = Map.findWithDefault [] unit declsByUnit

            -- A newtype is defined in the unit of the base module that its
            -- identifier names
            unitInstances :: [FunPtrInstance]
            unitInstances = [
                inst
              | inst@FunPtrInstance{head = HeadNewtype nt _} <- insts
              , (Hs.typeRefIdent nt.ref).baseModule == base
              ]

            squashedIn :: Map C.DeclId (RealPath, Hs.Name Hs.NsTypeConstr)
            squashedIn =
              DeclDB.getSquashed tu.db $
                Set.fromList (map (.id.declId) unitDecls)

            unitOmitted :: Map C.DeclId RealPath
            unitOmitted = case unit of
              LibraryUnit header ->
                Map.findWithDefault Map.empty header omittedByHeader
              VendorUnit ->
                Map.empty

            unitSourcePeers :: Set BaseModuleName
            unitSourcePeers = Map.findWithDefault Set.empty base sourcePeers

            categories :: Set Category
            categories = Set.filter (categoryIncluded config.categoryChoice)
                       $ foldMap declCategories unitDecls
                      <> Set.fromList [
                             callbackCategory unitSourcePeers
                           | not (null unitInstances)
                           ]

        units :: [UnitPlan l]
        units = case baseModules placement of
          LibraryUnits bases -> mapMaybe (uncurry planUnit) (Map.toList bases)

    -- 4. The global callback module, written when a raw function type needs
    -- callback instances
    let globalCallback :: Maybe (Hs.ModuleName, NonEmpty FunPtrInstance)
        globalCallback = do
          funTypeInsts <- NonEmpty.nonEmpty [
              inst
            | inst@FunPtrInstance{head = HeadFunType} <- insts
            ]
          pure ( fromBaseModuleName config.baseModule (Just (CTerm CCallback))
               , funTypeInsts
               )

        plan :: Plan l
        plan = Plan {
            units          = units
          , globalCallback = globalCallback
          }

    -- 5. No two units with the same base module, and no two files with the
    -- same path
    checkModuleNames units
    checkOutputPaths (planOutputs plan)
    pure plan

-- | The files a unit writes
--
-- One module per binding category. A types module gets a boot file when the
-- unit has source peers. With @--gen-binding-spec-dir@, a unit that has a
-- types module or a squashed typedef also gets a binding specification file.
--
unitOutputs ::
     Maybe BindingSpec.Format
  -> BaseModuleName
  -> Unit Library
  -> Set BaseModuleName -- ^ Source peers of the unit
  -> Set Category -- ^ Categories that get a module
  -> Map C.DeclId (RealPath, Hs.Name Hs.NsTypeConstr)
     -- ^ Typedefs squashed into the unit's types
  -> [OutputFile]
unitOutputs mFormat base unit sourcePeers categories squashedIn =
    concat [
        [ OutputFile {
              root   = HsOutputDir
            , path   = Hs.moduleNamePath $ fromBaseModuleName base (Just cat)
            , origin = UnitModule unit cat
            }
        | cat <- Set.toList categories
        ]
      , [ OutputFile {
              root   = HsOutputDir
            , path   = Hs.moduleNameBootPath typesModule
            , origin = UnitBootFile unit
            }
        | hasTypesModule
        , not (Set.null sourcePeers)
        ]
      , [ OutputFile {
              root   = BindingSpecDir
            , path   = bindingSpecFileName format typesModule
            , origin = BindingSpecFile unit
            }
        | hasTypesModule || not (Map.null squashedIn)
        , Just format <- [mFormat]
        ]
      ]
  where
    hasTypesModule :: Bool
    hasTypesModule = CType `Set.member` categories

    -- The module that the boot file and the binding specification describe
    typesModule :: Hs.ModuleName
    typesModule = fromBaseModuleName base (Just CType)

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
-- Different headers can get the same base module (see 'baseModuleFromPath').
-- The check only looks at units in the plan, which write at least one file. A
-- header with nothing left to write takes no part: with @_foo.h@ and @foo.h@,
-- both @Lib.Foo@, an @hs-bindgen@ run that selects only @foo.h@ succeeds. That
-- is why the check runs here and not in 'placeDecls': only the plan knows which
-- headers write files. The unit of the vendor declarations takes part like any
-- other: a library header such as @vendor.h@ with something to write collides
-- with it.
--
-- Two units can still be rejected even when they write no file in common:
--
-- > // lib/_foo.h
-- > struct point { int x, y; };
-- >
-- > // lib/foo.h
-- > int area(int w, int h);
--
-- @_foo.h@ writes @Lib\/Foo.hs@, and @foo.h@ writes @Lib\/Foo\/Safe.hs@,
-- @Lib\/Foo\/Unsafe.hs@ and @Lib\/Foo\/FunPtr.hs@. No path appears twice,
-- so 'checkOutputPaths' finds nothing. But the result would mislead: @Lib.Foo@
-- and @Lib.Foo.Safe@ look like the bindings of one header, yet they belong to
-- two different units.
--
-- Base modules that differ only in case, such as @Lib.Point@ and @Lib.POINT@,
-- are different. 'checkOutputPaths' rejects them if they write the same file
-- on a case-insensitive file system.
checkModuleNames :: forall l. [UnitPlan l] -> Either PlanError ()
checkModuleNames units =
    case [ (u1, u2) | u1 : u2 : _ <- Map.elems byBaseModule ] of
      []           -> Right ()
      (u1, u2) : _ ->
        Left $ ModuleNameCollision u1.baseModule
          (u1.unit, u1.outputs)
          (u2.unit, u2.outputs)
  where
    byBaseModule :: Map BaseModuleName [UnitPlan l]
    byBaseModule = Map.map reverse
                 $ Map.fromListWith (++)
                 [ (unitPlan.baseModule, [unitPlan])
                 | unitPlan <- units
                 ]

{-------------------------------------------------------------------------------
  Output files
-------------------------------------------------------------------------------}

-- | Every file the @hs-bindgen@ run writes
--
-- The collision check and the comparison with the files actually written use
-- this list. A dry run lists the files written, which that comparison keeps
-- equal to this list.
planOutputs :: Plan l -> [OutputFile]
planOutputs plan =
    concatMap (NonEmpty.toList . (.outputs)) plan.units
    ++ maybeToList (globalCallbackOutput plan)

-- | The 'OutputFile' for the global callback module, if the plan has one
globalCallbackOutput :: Plan l -> Maybe OutputFile
globalCallbackOutput plan = do
    (modName, _insts) <- plan.globalCallback
    pure OutputFile {
        root   = HsOutputDir
      , path   = Hs.moduleNamePath modName
      , origin = GlobalCallbackModule
      }

-- | The directory an output file is relative to
data OutputRoot =
    -- | @--hs-output-dir@
    HsOutputDir
    -- | @--gen-binding-spec-dir@
  | BindingSpecDir
  deriving stock (Show, Eq, Ord)

-- | Why the @hs-bindgen@ run writes a file
data OutputOrigin =
    -- | The module of a binding category of a unit
    UnitModule (Unit Library) Category
    -- | The boot file of the types module of a unit
  | UnitBootFile (Unit Library)
    -- | The module of the callbacks of raw function types, shared by every
    -- unit
  | GlobalCallbackModule
    -- | The binding specification of the module of a unit
  | BindingSpecFile (Unit Library)
  deriving stock (Show, Eq, Ord)

-- | A file the @hs-bindgen@ run writes
data OutputFile = OutputFile {
      root   :: OutputRoot
      -- | Relative to the root
    , path   :: FilePath
    , origin :: OutputOrigin
    }
  deriving stock (Show)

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
checkOutputPaths :: [OutputFile] -> Either PlanError ()
checkOutputPaths files =
    case [ (f1, f2) | f1 : f2 : _ <- Map.elems byPath ] of
      []           -> Right ()
      (f1, f2) : _ -> Left (OutputPathCollision f1 f2)
  where
    byPath :: Map (OutputRoot, FilePath) [OutputFile]
    byPath = Map.map reverse
           $ Map.fromListWith (++)
           [ ((file.root, map Char.toLower file.path), [file])
           | file <- files
           ]

{-------------------------------------------------------------------------------
  Errors
-------------------------------------------------------------------------------}

-- | Planning errors that prevent the library from being generated.
data PlanError =
    -- | Two units have the same base module: the base module, then the headers
    -- and the files of each unit (see 'checkModuleNames')
    ModuleNameCollision
      BaseModuleName
      (Unit Library, NonEmpty OutputFile)
      (Unit Library, NonEmpty OutputFile)
    -- | No library declaration: no active declaration after the
    -- @ResolveBindingSpecs@ pass is in a header under the library directories
    -- (see 'placeDecls')
    --
    -- The @hs-bindgen@ run does not scan the directories. A header under them
    -- counts only if the @hs-bindgen@ run parses it, as a root header or
    -- through an @#include@, and it declares something.
  | PlacementFailed PlacementError
    -- | Two output files have the same path within their root, ignoring case
    -- (see 'checkOutputPaths')
  | OutputPathCollision OutputFile OutputFile
  deriving stock (Show)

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
                    List.sort (map (.path) (NonEmpty.toList files))
                ]
            | (h, files) <- [(h1, files1), (h2, files2)]
            ]
        ]
    PlacementFailed (NoHeadersFound dirs) ->
      PP.hsep [
          "No C headers found under library"
        , if length dirs == 1 then "directory:" else "directories:"
        , PP.string (List.intercalate ", " (NonEmpty.toList dirs))
        ]
    OutputPathCollision f1 f2 ->
      PP.hsep [
          "Output path collision:"
        , PP.string f1.path
        , PP.parens (prettyOutputOrigin f1.origin)
        , "vs"
        , PP.string f2.path
        , PP.parens (prettyOutputOrigin f2.origin)
        ]
    where
      prettyOutputOrigin :: OutputOrigin -> PP.CtxDoc
      prettyOutputOrigin = \case
        UnitModule unit cat ->
          PP.hsep [categoryModule cat, "of", prettyUnit unit]
        UnitBootFile unit ->
          PP.hsep ["boot file of", prettyUnit unit]
        GlobalCallbackModule ->
          "global callback module"
        BindingSpecFile unit ->
          PP.hsep ["binding specification of", prettyUnit unit]

      prettyUnit :: Unit Library -> PP.CtxDoc
      prettyUnit = \case
        LibraryUnit header -> PP.string (getRealPath header)
        VendorUnit           -> "the vendor declarations"

      -- The verb after 'prettyUnit', in agreement with it
      writes :: Unit Library -> PP.CtxDoc
      writes = \case
        LibraryUnit _ -> "writes"
        VendorUnit      -> "write"

      categoryModule :: Category -> PP.CtxDoc
      categoryModule = \case
        CType           -> "Types module"
        CTerm CCallback -> "Callback module"
        CTerm CSafe     -> "Safe module"
        CTerm CUnsafe   -> "Unsafe module"
        CTerm CFunPtr   -> "FunPtr module"
        CTerm CGlobal   -> "Global module"
