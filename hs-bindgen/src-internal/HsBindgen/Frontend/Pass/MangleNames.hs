module HsBindgen.Frontend.Pass.MangleNames (
    mangleNames
  ) where

import Data.Map qualified as Map
import Data.Set qualified as Set

import HsBindgen.Config.MangleCandidate (MangleCandidate (..))
import HsBindgen.Config.MangleCandidate qualified as MangleCandidate
import HsBindgen.Config.Prelims (BaseModuleName, FieldNamingStrategy)
import HsBindgen.Errors
import HsBindgen.Frontend.Analysis.Typedefs qualified as TypedefAnalysis
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.DelayedMsg
import HsBindgen.Frontend.Pass.MangleNames.CreateNames
import HsBindgen.Frontend.Pass.MangleNames.DetectClashes
import HsBindgen.Frontend.Pass.MangleNames.IsPass
import HsBindgen.Frontend.Pass.MangleNames.IsPass.Msg
import HsBindgen.Frontend.Pass.MangleNames.Names
import HsBindgen.Frontend.Pass.MangleNames.ResolveNames
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass
import HsBindgen.IR.Translation (DeclIdPair (..))
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Macro.Type qualified as Macro
import HsBindgen.Util.Tracer (withCallStack)

{-------------------------------------------------------------------------------
  Top-level

  Before naming anything, 'raiseAlignment' passes the alignment of each squashed
  typedef on to its target.

  Name mangling proceeds in three traversals:

  1. 'createNames' chooses top-level names and all within-declaration names
     (annotations and 'ScopedNamePair's), producing a 'CreateNames' AST whose
     'Id' and 'ScopedName' references are still unresolved. It also produces the
     'NameMap' and squash records.

  2. 'detectClashes' assembles a single 'NameRegistry' from the 'NameMap'
     (top-level names and scoped names) and the 'CreateNames' AST (local names
     in annotations) and reports collisions.

  3. 'resolveNames' rewrites 'C.DeclId' references into 'DeclIdPair's and
     'C.ScopedName' references into 'ScopedNamePair' using the 'NameMap',
     copying annotations across unchanged, and dropping the declarations flagged
     by 'detectClashes'. This produces the final 'MangleNames' AST.

  Importantly, name mangling can fail (Traversal 1), and names can conflict
  (Traversal 2), ultimately leading to dangling references (Traversal 3) in
  declarations referring to other declarations that have failed or are
  conflicting.

  In general, we commit to making /local decisions/, not caring about global
  consequences (i.e., the fate of reverse transitive dependencies). In
  particular, in Traversal 3, if we encounter a dangling reference, we mark the
  declaration we currently handle as /unusable/.

  /It is the job of selection to compute the consequences of all of these local
  decisions/.
-------------------------------------------------------------------------------}

mangleNames ::
     forall l. (HasCallStack, Macro.HasTypes l)
  => (C.DeclId -> Maybe BaseModuleName)
     -- ^ The base module of a declaration, if it has one (see
     -- 'HsBindgen.IR.Hs.Identifier')
     --
     -- Every declaration that the pass names has one. A declaration that the
     -- pass only meets through a typedef may have none: library mode gives no
     -- base module to a declaration that is not active. It is not active when
     --
     -- * it is unusable, for example because it failed to parse or conflicts
     --   with another declaration, or
     -- * a prescriptive binding specification omits it.
     --
     -- Such a declaration generates nothing.
  -> FieldNamingStrategy
  -> C.TranslationUnit l ResolveBindingSpecs
  -> (C.TranslationUnit l MangleNames, [AnnMsg MangleNames])
mangleNames lookupBaseModule fieldNaming unit = (
      unit{C.db =
          runIdentity $
            DeclDB.traverseActiveWithMsgs DeclDB.AnyOrder (pure . step) unit.db
        }
    , catMaybes [
          Just $ debugMsg $ MangleNamesNameMap nameMap
        , bugMsg . MangleNamesNameMapDuplicates <$> nameMapDups
        , Just $ debugMsg $ MangleNamesNameRegistry registry
        ]
    )
  where
    decls :: [C.Decl l ResolveBindingSpecs]
    decls = DeclDB.active DeclDB.AnyOrder unit.db

    -- The base module of a declaration that the pass names. The pass names
    -- only active declarations, and each of those has a base module, so a
    -- missing one is a bug. Used by 'nameBaseModule'.
    baseModuleOf :: C.DeclId -> BaseModuleName
    baseModuleOf declId = fromMaybe
        (panicPure $ "mangleNames: no base module for " ++ show declId)
        (lookupBaseModule declId)

    -- Whether two declarations have the same base module, where their Haskell
    -- names could clash.
    --
    -- The analysis can also ask about tags that are not active. In
    -- @struct foo { long double x; }; typedef struct foo *foo;@, the struct
    -- failed to parse, so it has no base module. A prescriptive binding
    -- specification that omits @struct foo@ has the same effect. That's why
    -- 'lookupBaseModule' is used.
    placedTogether :: C.DeclId -> C.DeclId -> Bool
    placedTogether a b = case (lookupBaseModule a, lookupBaseModule b) of
        (Just baseA, Just baseB) -> baseA == baseB
        _otherwise               -> False

    typedefAnalysis :: TypedefAnalysis.TypedefAnalysis
    typedefAnalysis = TypedefAnalysis.fromDecls placedTogether unit.db.declUseGraph decls

    alignedDecls :: [C.Decl l ResolveBindingSpecs]
    alignedDecls = [
          maybe decl (`raiseAlignment` decl) $
            TypedefAnalysis.squashedAlignment typedefAnalysis decl.id
        | decl <- decls
        ]

    mangleCandidateConfig :: MangleCandidate Maybe
    mangleCandidateConfig = MangleCandidate.mangleCandidateDefault

    -- Traversal 1: choose top-level names and within-declaration names.
    declsC      :: [C.Decl l CreateNames]
    squashes    :: [(C.DeclId, Hs.Name Hs.NsTypeConstr, TypedefAnalysis.Squash)]
    nameMap     :: NameMap
    nameMapDups :: Maybe (NonEmpty DupAssign)
    failures1   :: [MangleNamesFailure]
    msgs1       :: Map C.DeclId (NonEmpty DelayedMangleNamesMsg)
    (declsC, squashes, nameMap, nameMapDups, failures1, msgs1) =
      createNames typedefAnalysis mangleCandidateConfig fieldNaming alignedDecls

    -- Each squashed typedef, with the type it was squashed into
    squashTargets :: Map C.DeclId C.DeclId
    squashTargets = Map.fromList
      [ (typedefId, s.targetId)
      | (typedefId, _hsName, s) <- squashes
      ]

    -- The base module that defines the Haskell name of a declaration. A name
    -- can only clash with the names of that base module, and a reference to it
    -- from another base module imports a module of it. Used by 'detectClashes'
    -- and 'resolveNames'.
    --
    -- A squashed typedef has the Haskell name of the type it is squashed into,
    -- so it takes that type's base module. In library mode, that type has none
    -- when it is unusable, or when a prescriptive binding specification omits
    -- it. Nothing defines the name then, and the typedef keeps its own base
    -- module. No generated code shows it, but type translation compares the
    -- identifiers of references before the selection, so it must exist.
    nameBaseModule :: C.DeclId -> BaseModuleName
    nameBaseModule dId = case Map.lookup dId squashTargets of
        Just targetId -> fromMaybe (baseModuleOf dId) (lookupBaseModule targetId)
        Nothing       -> baseModuleOf dId

    -- Traversal 2: detect clashes among all names.
    registry  :: NameRegistry
    failures2 :: [MangleNamesFailure]
    (registry, failures2) =
      detectClashes nameBaseModule fieldNaming nameMap declsC

    dropped :: Set C.DeclId
    dropped = Set.fromList $ map (.id) failures2

    -- Traversal 3: resolve references.
    decls3    :: [C.Decl l MangleNames]
    failures3 :: [MangleNamesFailure]
    (decls3, failures3) = resolveNames nameBaseModule nameMap dropped declsC

    results :: Map C.DeclId (DeclDB.PassResult l MangleNames)
    results = mangleResults decls3 squashes (failures1 ++ failures2 ++ failures3)

    step :: C.Decl l ResolveBindingSpecs -> DeclDB.Step l MangleNames
    step decl = DeclDB.Step{
          result = case Map.lookup decl.id results of
            Just r  -> r
            Nothing -> panicPure $ "mangleNames: no result for " ++ show decl.id
        , msgs   =
            map DelayedMangleNames $ foldMap toList $ Map.lookup decl.id msgs1
        }

-- | Raise the alignment of a squash target to that of the squashed typedef
--
-- An attribute can also give the typedef a lower alignment than its target. We
-- then keep that of the target, as C code can use the target by its tag.
--
-- Panics if the declaration is not a tagged type, as only those are squash
-- targets.
raiseAlignment ::
     (HasCallStack, Id p ~ C.DeclId)
  => Int -- ^ Alignment of the squashed typedef
  -> C.Decl l p
  -> C.Decl l p
raiseAlignment typedefAlignment decl = decl & #kind %~ \case
    C.DeclStruct x -> C.DeclStruct $ x & #alignment %~ raise
    C.DeclUnion  x -> C.DeclUnion  $ x & #alignment %~ raise
    C.DeclEnum   x -> C.DeclEnum   $ x & #alignment %~ raise
    C.DeclOpaque x -> C.DeclOpaque $ x & #size %~ fmap (over #alignment raise)
    _otherwise     -> panicPure $
      "raiseAlignment: unexpected squash target " ++ show decl.id
  where
    raise :: Int -> Int
    raise = max typedefAlignment

-- | Panics if a declaration has more than one result
mangleResults ::
      HasCallStack
   => [C.Decl l MangleNames]
   -> [(C.DeclId, Hs.Name Hs.NsTypeConstr, TypedefAnalysis.Squash)]
   -> [MangleNamesFailure]
   -> Map C.DeclId (DeclDB.PassResult l MangleNames)
mangleResults decls squashes failures =
    Map.fromListWithKey duplicate $ concat [
      [ (decl.id.declId, DeclDB.Advanced decl)
      | decl <- decls
      ]
    , [ (declId, DeclDB.Squash DeclDB.SquashTarget{
              c                = s.targetId
            , hs               = hsName
            , typedefAlignment = s.typedefAlignment
            })
      | (declId, hsName, s) <- squashes
      ]
      -- A declaration may fail more than once, e.g. in several clashes; the
      -- last failure is its reason. The failures of one declaration are in an
      -- order independent of the order of the declarations.
    , Map.toList $ Map.fromList [
          (f.id, DeclDB.Fail $ DeclDB.MangleNamesFailed f.err)
        | f <- failures
        ]
    ]
  where
    duplicate :: C.DeclId -> a -> a -> a
    duplicate declId _ _ =
        panicPure $ "mangleResults: more than one result for " ++ show declId

debugMsg :: MangleNamesMsg -> AnnMsg MangleNames
debugMsg = withCallStack . C.WithLocationInfo C.LocationUnavailable

bugMsg :: MangleNamesMsg -> AnnMsg MangleNames
bugMsg = withCallStack . C.WithLocationInfo C.LocationUnavailable
