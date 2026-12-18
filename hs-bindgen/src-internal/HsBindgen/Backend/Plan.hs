-- | Partition the final translation unit for code generation. The frontend
-- has already chosen the names and instances across all headers. Keep that
-- order within each unit, including for callbacks.
module HsBindgen.Backend.Plan (
    BindingPlan(..)
  , planBindings
  ) where

import Data.Graph (SCC (..), stronglyConnComp)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import Clang.HighLevel.Types (singleLocPath)
import Clang.Paths (RealPath)

import HsBindgen.Backend.Category
import HsBindgen.Backend.Hs.Translation (declCategories)
import HsBindgen.Config.Prelims (BaseModuleName)
import HsBindgen.Frontend.Analysis.DeclUseGraph (UseDeclGraph)
import HsBindgen.Frontend.Analysis.DeclUseGraph qualified as DeclUseGraph
import HsBindgen.Frontend.DeclDB (DeclDB)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Frontend.Pass.MangleNames.IsPass (TypedefNewtype (..))
import HsBindgen.Frontend.Placement
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.FunPtrInstance
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Translation (DeclIdPair (..))
import HsBindgen.Language.Haskell qualified as Hs

-- | What to generate for one unit. The same plan serves Template Haskell,
-- module rendering and binding specs. It makes no choice of output files.
data BindingPlan l = BindingPlan {
      -- | The name shared by the unit's family of modules.
      baseModule       :: BaseModuleName
      -- | Selected declarations in output order. The shared callback unit
      -- has no C declarations of its own.
    , decls            :: [C.Decl l Final]
      -- | @ToFunPtr@ and @FromFunPtr@ instances in frontend order.
    , instances        :: [FunPtrInstance]
      -- | Types modules that this unit imports with @SOURCE@ to break a
      -- cycle. If there are any, its own types module needs a boot file.
    , sourcePeers      :: Set BaseModuleName
      -- | Omitted declarations and their declaring headers. Suppose we
      -- squash a typedef from @a.h@ into @struct S@ from @b.h@. If a
      -- prescriptive spec omits the struct, the spec for @b.h@ records
      -- both omissions. The entry for the typedef still names @a.h@.
    , omitted          :: Map C.DeclId RealPath
      -- | Typedefs squashed into declarations of this unit.
    , squashedIn       :: Map C.DeclId (RealPath, Hs.Name Hs.NsTypeConstr)
      -- | Keep callback instances with their newtypes to avoid orphan
      -- instances. In an import cycle, boot files lack the @FFIType@
      -- equations that callback conversions need. Emit the conversions
      -- and instances in a separate callback module in that case.
    , callbackCategory :: Category
      -- | Which bindings to keep. The shared callback unit always includes
      -- its callback category.
    , categoryChoice   :: ByCategory Choice
    }

-- | Group declarations and instances after selection. Keep the frontend's
-- order within each unit and retain empty units for library diagnostics.
planBindings ::
     forall m l. BaseModuleName
  -> ByCategory Choice
  -> Placement m
  -> C.TranslationUnit l Final
  -> [FunPtrInstance]
  -> ByUnit m (BindingPlan l)
planBindings runBase choice placement tu insts =
    mapWithUnit planFor units
  where
    -- Only shared callbacks can add a unit after selection. Several headers
    -- can use the same raw function type, so group the instances under the
    -- run's base name. With --module Geometry the usual category naming
    -- gives Geometry.Callback. In single mode they stay with the root.
    units :: ByUnit m BaseModuleName
    units = case baseModules placement of
      LibraryUnits bases | not (null raw) ->
        LibraryUnits (Map.insert CallbackUnit runBase bases)
      modules -> modules

    -- TODO <https://github.com/well-typed/hs-bindgen/issues/2058>
    -- Keep dependency order, refined by source order, until we switch to
    -- source order for all generated code.
    active :: [C.Decl l Final]
    active = DeclDB.active (DeclDB.outputOrder tu.includeGraph) tu.db

    declsByUnit = groupInOrder [
        (unitOf placement decl.info, decl) | decl <- active
      ]
    peers = findSourcePeers tu.db active

    planFor :: Unit m -> BaseModuleName -> BindingPlan l
    planFor unit base = BindingPlan {
          baseModule       = base
        , decls            = decls
        , instances        = instancesFor unit base
        , sourcePeers      = sourcePeers
        , omitted          = omissionsFor unit
        , squashedIn       = DeclDB.getSquashed tu.db $
            Set.fromList (map (.id.declId) decls)
        , callbackCategory = case unit of
            CallbackUnit -> CTerm CCallback
            _ | Set.null sourcePeers -> CType
              | otherwise            -> CTerm CCallback
        , categoryChoice   = case unit of
            CallbackUnit -> choice{cCallback = IncludeTermCategory def}
            _            -> choice
        }
      where
        decls = Map.findWithDefault [] unit declsByUnit
        sourcePeers = case unit of
          RootUnit     -> Set.empty
          CallbackUnit -> Set.empty
          _            -> Map.findWithDefault Set.empty base peers

    -- A newtype's instances belong to its defining module. Raw function
    -- types can occur across headers. Keep the two kinds interleaved when
    -- they share the root.
    instancesFor :: Unit m -> BaseModuleName -> [FunPtrInstance]
    instancesFor RootUnit     _    = insts
    instancesFor CallbackUnit _    = raw
    instancesFor _            base = Map.findWithDefault [] base newtypes

    newtypes = groupInOrder [
        ((Hs.typeRefIdent nt.ref).baseModule, inst)
      | inst@FunPtrInstance{head = HeadNewtype nt _} <- insts
      ]
    raw = [inst | inst@FunPtrInstance{head = HeadFunType} <- insts]

    omissionsFor :: Unit m -> Map C.DeclId RealPath
    omissionsFor RootUnit             = omitted
    omissionsFor (LibraryUnit header) = Map.findWithDefault Map.empty header byHeader
    omissionsFor VendorUnit           = Map.empty
    omissionsFor CallbackUnit         = Map.empty

    omitted = DeclDB.getOmitted tu.db

    -- 'DeclDB.getOmitted' gives the header that owns the spec entry.
    -- Look up the original location to recover the declaring header.
    byHeader :: Map RealPath (Map C.DeclId RealPath)
    byHeader = Map.fromListWith Map.union [
        (header, Map.singleton declId (fromMaybe header (declaringHeader declId)))
      | (declId, header) <- Map.toList omitted
      ]

    declaringHeader :: C.DeclId -> Maybe RealPath
    declaringHeader declId = do
      locs <- DeclDB.lookupLoc declId tu.db
      C.declPathRealPath (singleLocPath (C.declLocsMin locs))

-- | Collect each group in input order without appending to a growing list.
groupInOrder :: Ord k => [(k, a)] -> Map k [a]
groupInOrder pairs =
    Map.map reverse $ Map.fromListWith (++) [(key, [x]) | (key, x) <- pairs]

-- | For each unit whose types module is in an import cycle, the other units of
-- the cycle whose types modules it imports, all given by their base modules
--
-- These imports are @{-\# SOURCE \#-}@ imports. Every types module in a cycle
-- gets a boot file. Units outside every cycle are absent from the result.
--
-- Only types modules form cycles: a term module (such as @Safe@ or @Global@)
-- imports types modules, but no types module imports a term module. A types
-- module imports the modules of the types its own types refer to directly. A
-- typedef squashed into a type has no binding of its own, so a reference to
-- the typedef leads to the module of the type.
--
-- > // lib/a.h
-- > typedef struct S S;          // squashed into struct S
-- >
-- > // lib/b.h
-- > struct S { struct C *c; };
-- >
-- > // lib/c.h
-- > #include "a.h"
-- > struct C { S *s; };          // refers to the typedef from a.h
--
-- @Lib.B@ imports @Lib.C@, and @Lib.C@ imports @Lib.B@ rather than @Lib.A@.
-- So @Lib.B@ and @Lib.C@ form a cycle, and each imports the other with a
-- @SOURCE@ import. Nothing is left for @a.h@.
findSourcePeers ::
     forall l.
     DeclDB l Final
  -> [C.Decl l Final]
  -> Map BaseModuleName (Set BaseModuleName)
findSourcePeers db decls = Map.fromList
    [ ( base
      , Map.findWithDefault Set.empty base imports
          `Set.intersection`
        members
      )
    | CyclicSCC cycleMembers <- stronglyConnComp [
          (base, base, Set.toList deps)
        | (base, deps) <- Map.toList imports
        ]
    , let members = Set.fromList cycleMembers
    , base <- cycleMembers
    ]
  where
    useDeclGraph :: UseDeclGraph
    useDeclGraph = DeclUseGraph.fromDeclUseGraph db.declUseGraph

    -- For each unit, the other units whose types modules its types module
    -- imports
    imports :: Map BaseModuleName (Set BaseModuleName)
    imports = Map.fromListWith Set.union [
        (base, Set.fromList depBases)
      | (declId, base) <- Map.toList ctypesBaseOf
      , let depBases = [
                depBase
              | dep <- Set.toList
                     $ DeclUseGraph.getDirectDeps useDeclGraph (Set.singleton declId)
              , Just depBase <- [Map.lookup (squashTarget dep) ctypesBaseOf]
              , depBase /= base
              ]
      ]

    -- The base module of each declaration that has bindings in the (C)types
    -- module of its unit
    ctypesBaseOf :: Map C.DeclId BaseModuleName
    ctypesBaseOf = Map.fromList [
        (decl.id.declId, decl.id.hsIdent.baseModule)
      | decl <- decls
      , CType `Set.member` declCategories decl
      ]

    squashTarget :: C.DeclId -> C.DeclId
    squashTarget declId =
      case DeclDB.lookupEntry declId db of
        Just (DeclDB.Squashed _ target) -> target.c
        _otherwise                      -> declId
