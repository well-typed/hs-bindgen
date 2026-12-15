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
  , planLibrary
  ) where

import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Set (Set)
import Data.Set qualified as Set

import Clang.HighLevel.Types (singleLocPath)
import Clang.Paths (RealPath)

import HsBindgen.Backend.Category (ByCategory (..), Category (..), Choice (..),
                                   TermCategory (..))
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
import HsBindgen.Output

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
