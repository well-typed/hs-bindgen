module HsBindgen.Backend.Plan (
    findSourcePeers
  ) where

import Data.Graph (SCC (..), stronglyConnComp)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import HsBindgen.Backend.Category
import HsBindgen.Backend.Hs.Translation (declCategories)
import HsBindgen.Config.Prelims (BaseModuleName)
import HsBindgen.Frontend.Analysis.DeclUseGraph (UseDeclGraph)
import HsBindgen.Frontend.Analysis.DeclUseGraph qualified as DeclUseGraph
import HsBindgen.Frontend.DeclDB (DeclDB)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Translation (DeclIdPair (..))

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
-- the typedef leads to the module of the type. For example:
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
  -> [(BaseModuleName, C.Decl l Final)]
     -- ^ Active declarations with the base modules of their units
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
        (decl.id.declId, base)
      | (base, decl) <- decls
      , CType `Set.member` declCategories decl
      ]

    squashTarget :: C.DeclId -> C.DeclId
    squashTarget declId =
      case DeclDB.lookupEntry declId db of
        Just (DeclDB.Squashed _ target) -> target.c
        _otherwise                      -> declId
