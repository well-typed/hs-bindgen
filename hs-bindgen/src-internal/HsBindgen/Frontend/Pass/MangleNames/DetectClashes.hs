module HsBindgen.Frontend.Pass.MangleNames.DetectClashes (
    detectClashes
  ) where

import Data.Either (partitionEithers)
import Data.Foldable qualified as Foldable
import Data.Map qualified as Map
import Data.Set qualified as Set

import Clang.HighLevel.Types

import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Config.Prelims (BaseModuleName, FieldNamingStrategy (..))
import HsBindgen.Frontend.Pass.MangleNames.CreateNames
import HsBindgen.Frontend.Pass.MangleNames.Error
import HsBindgen.Frontend.Pass.MangleNames.IsPass
import HsBindgen.Frontend.Pass.MangleNames.Names
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Language.Haskell qualified as Hs

{-------------------------------------------------------------------------------
  Traversal 2: Detect clashes

  Build a single 'NameRegistry' from the 'NameMap' (top-level names and scoped
  names) and the 'CreateNames' AST (local names in annotations), then report all
  collisions in one sweep. Over-removal is explicitly accepted: a single
  declaration may participate in several collisions, and every participating
  owner is dropped.

  Ideally, we'd not purge all conflicts, but instead let selection resolve
  conflict groups. While this is possible, it is also a difficult problem: If we
  deselect a declaration in a conflict group, all reverse transitive
  dependencies of the deselected declaration can no longer be selected. This
  _may affect other conflict groups_, and so is a recursive problem with a fix
  point.

-------------------------------------------------------------------------------}

detectClashes ::
     forall l.
     (C.DeclId -> BaseModuleName)
     -- ^ The base module that defines the Haskell name of a declaration. Its
     -- names can only clash with names of the same base module (see
     -- 'BaseModuleScope').
  -> FieldNamingStrategy
  -> NameMap
  -> [C.Decl l CreateNames]
  -> (NameRegistry, [MangleNamesFailure])
detectClashes nameBaseModule strategy nameMap decls =
    (registry, collisionFailures (collisions registry) ++ deriveFailures ++ specSquashFailures)
  where
    registry :: NameRegistry
    deriveFailures :: [MangleNamesFailure]
    (registry, deriveFailures) = Foldable.foldl' aux (emptyNameRegistry, []) decls
      where
        aux (nameRegistry, failures) decl = fmap (++failures) (registerDecl nameRegistry decl)

    registerDecl :: NameRegistry -> C.Decl l CreateNames -> (NameRegistry, [MangleNamesFailure])
    registerDecl reg decl = (,failures) $
        Foldable.foldl'
          (\r (role, scope, loc', sname) -> registerSomeName role scope owner loc' sname r)
          reg0
          successes
      where
        owner :: C.DeclId
        owner = decl.id

        topScope :: Scope
        topScope = BaseModuleScope (nameBaseModule owner)

        loc :: SingleLoc C.DeclPath
        loc = decl.info.loc

        -- The declaration's own top-level name. Squashed declarations do not
        -- appear in 'decls', so they are never registered here.
        reg0 :: NameRegistry
        reg0 = case lookupSomeName owner nameMap of
          Just sname -> registerSomeName Declaration topScope owner loc sname reg
          Nothing    -> reg

        (failures, successes) = partitionEithers $ derivedNames topScope strategy nameMap owner loc decl.kind

    -- TODO <https://github.com/well-typed/hs-bindgen/issues/1436>
    -- Make squashing of typedefs configurable
    specSquashFailures :: [MangleNamesFailure]
    specSquashFailures =
        -- 3. Put in order (module, Haskell name, C name)
          concat
        . reverse
        -- 2. Create failures for those that collide
        . Map.foldlWithKey' step []
        -- 1. Create a map of declarations where the same Haskell name is
        -- specified for more than one C declaration in a prescriptive binding
        -- specification:
        . Map.filter ((> 1) . Set.size)
        $ Map.fromListWith Set.union
            [ ((nameBaseModule decl.id, hsName), Set.singleton decl.id)
            | decl <- decls
            , Just cTypeSpec <- [decl.ann.cSpec]
            , Just hsName <- [cTypeSpec.hsName]
            ]
      where
        step ::
            [[MangleNamesFailure]]
          -> (BaseModuleName, Hs.Name Hs.NsTypeConstr)
          -> Set C.DeclId
          -> [[MangleNamesFailure]]
        step acc (baseModuleName, name) cDeclIds =
          let inScope = (== (BaseModuleScope baseModuleName)) . (.scope)
          in  case filter inScope <$> lookupTypeConstr name registry of
                Just origins | length origins > 1 ->
                  [ MangleNamesFailure{
                        id  = cDeclId
                      , err = MangleNamesCollisionError $
                          DetectClashesSpecSquashingNotImpl cDeclId
                      }
                  | cDeclId <- Set.toAscList cDeclIds
                  ] : acc
                _otherwise -> acc

-- | Looking up created names for scoped names can fail
type DerivedNamesResult = Either MangleNamesFailure (NameRole, Scope, SingleLoc C.DeclPath, Hs.SomeName)

-- | All derived (non-top-level) names of a declaration, with the role, scope,
-- and location under which they must be unique.
--
-- Most derived names are blamed on (and located at) the enclosing declaration.
-- Record field selectors are the exception: they carry the field's /own/
-- location, so that a within-record duplicate-field collision points at the
-- offending fields.
derivedNames :: forall l.
     Scope
  -> FieldNamingStrategy
  -> NameMap
  -> C.DeclId
  -> SingleLoc C.DeclPath
  -> C.DeclKind l CreateNames
  -> [DerivedNamesResult]
derivedNames topScope strategy nameMap owner loc = \case
    C.DeclStruct struct ->
         success (Constructor, topScope, loc, Hs.demoteNs struct.ann.constr)
       : [ success (AuxType, topScope, loc, Hs.demoteNs flamNames.aux)
         | C.Flam _ flamNames <- [struct.flam] ]
      ++ concatMap fieldNames struct.fields
      ++ foldMap regularFieldNames (C.flamStructField struct.flam)
    C.DeclUnion union ->
         newtypeNames union.ann
      ++ concatMap fieldNames union.fields
    C.DeclEnum enum ->
         newtypeNames enum.ann
      ++ concatMap enumConstantName enum.constants
    -- An untagged enum constant is a top-level declaration in its own right;
    -- its name is registered as a 'Declaration'. We must /not/ also register
    -- the inner enum-constant scoped name, or it would collide with itself.
    C.DeclUntaggedEnumConstant{}      -> []
    C.DeclTypedef typedef             -> typedefNames typedef
    C.DeclMacro (MacroType macroType) -> newtypeNames macroType.ann
    C.DeclMacro MacroValue{}          -> []
    C.DeclMacro MacroRaw{}            -> []
    C.DeclFunction{}                  -> []
    C.DeclGlobal{}                    -> []
    C.DeclOpaque{}                    -> []
  where
    success :: (NameRole, Scope, SingleLoc C.DeclPath, Hs.SomeName) -> DerivedNamesResult
    success = Right

    failure :: C.DeclId -> C.ScopedName -> DerivedNamesResult
    failure declId scopedName =
        Left $ MangleNamesFailure owner $
          MangleNamesCollisionError $ DetectClashesScopedNameNotMangled declId scopedName

    -- Field selectors created under 'OmitFieldPrefixes' enable
    -- @DuplicateRecordFields@, so they need only be unique within a record.
    fieldScope :: Scope
    fieldScope = case strategy of
      AddFieldPrefixes  -> topScope
      OmitFieldPrefixes -> DeclScope owner

    fieldNames :: C.Field CreateNames -> [DerivedNamesResult]
    fieldNames = C.elimField regularFieldNames implicitFieldNames

    regularFieldNames :: C.RegularField CreateNames -> [DerivedNamesResult]
    regularFieldNames field =
        case lookupScopedName owner field.info.name nameMap of
          Nothing     -> [ failure owner field.info.name ]
          Just hsName -> [ success (Field, fieldScope, field.info.loc, hsName) ]

    implicitFieldNames :: C.ImplicitField CreateNames -> [DerivedNamesResult]
    implicitFieldNames field =
        ( case lookupScopedName owner field.info.name nameMap of
            Nothing     -> [ failure owner field.info.name ]
            Just hsName -> [ success (Field, fieldScope, field.info.loc, hsName) ]
        ) ++ concatMap indirectFieldNames field.indirect

    indirectFieldNames :: C.IndirectField CreateNames -> [DerivedNamesResult]
    indirectFieldNames field =
        case lookupScopedName owner field.info.name nameMap of
          Nothing     -> [ failure owner field.info.name ]
          Just hsName -> [ success (Field, fieldScope, field.info.loc, hsName) ]

    enumConstantName :: C.EnumConstant CreateNames -> [DerivedNamesResult]
    enumConstantName constant =
        case lookupScopedName owner constant.info.name nameMap of
          Nothing     -> [ failure owner constant.info.name ]
          Just hsName -> [ success (Constructor, topScope, constant.info.loc, hsName) ]

    -- The newtype "unwrap" field is recorded only under 'AddFieldPrefixes',
    -- where it is @unwrap<TypeName>@, unique within its base module. Under
    -- 'OmitFieldPrefixes' it is simply @unwrap@, lives alone in its own record,
    -- and so can never collide.
    newtypeNames :: NewtypeNames -> [DerivedNamesResult]
    newtypeNames n =
        success (Constructor, topScope, loc, Hs.demoteNs n.dataConstr)
      : [ success (Field, topScope, loc, Hs.demoteNs n.field)
        | AddFieldPrefixes <- [strategy] ]

    typedefNames :: C.Typedef CreateNames -> [DerivedNamesResult]
    typedefNames typedef =
         newtypeNames typedef.ann
      ++ case typedef.typ of
           C.TypedefFunIndirect _ _ _ aux ->
               success (AuxType, topScope, loc, Hs.demoteNs aux.typeConstr)
             : newtypeNames aux.newtypeNames
           C.TypedefFun{}   -> []
           C.TypedefOther{} -> []

-- | Turn registry collisions into per-declaration failures
--
-- Each 'Collision' produced by 'collisions' lives in a single 'Scope'. A
-- collision within a 'DeclScope' is a set of record field selectors of one
-- declaration that mangle to the same Haskell name (only possible under
-- 'OmitFieldPrefixes'); we report it as a more specific
-- 'DetectClashesDuplicateFieldName'. All other collisions are reported as
-- 'DetectClashesCollision', one failure per participating declaration.
collisionFailures :: [Collision] -> [MangleNamesFailure]
collisionFailures = concatMap getCollisionFailures
  where
    getCollisionFailures :: Collision -> [MangleNamesFailure]
    getCollisionFailures c = case c.origins of
        o:_ | DeclScope{} <- o.scope ->
          -- Within-record duplicate field selector. All origins share the same
          -- owner (the enclosing record), so this yields a single failure.
          [ MangleNamesFailure o.owner $ MangleNamesCollisionError $
              DetectClashesDuplicateFieldName c.name (map (.loc) c.origins)
          ]
        _otherwise ->
          [ MangleNamesFailure o.owner $ MangleNamesCollisionError $
              DetectClashesCollision c.name idsWithLocs
          | o <- origins
          ]
      where
        -- One failure per distinct declaration.
        origins :: [NameOrigin]
        origins = Map.elems $ Map.fromList $ map (\o -> (o.owner, o)) c.origins

        idsWithLocs :: [C.WithLocationInfo C.DeclId]
        idsWithLocs =
          [ C.WithLocationInfo (C.declIdLocationInfo o.owner [o.loc]) o.owner
          | o <- origins
          ]
