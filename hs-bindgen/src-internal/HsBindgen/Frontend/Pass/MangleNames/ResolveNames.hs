module HsBindgen.Frontend.Pass.MangleNames.ResolveNames (
    resolveNames
  ) where

import Control.Applicative (asum)
import Control.Monad.Except (ExceptT, MonadError (..), runExceptT)
import Control.Monad.Reader (Reader, ask, asks, runReader)
import Data.Either (partitionEithers)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Proxy
import Data.Set qualified as Set

import HsBindgen.BindingSpec
import HsBindgen.Frontend.Pass.MangleNames.CreateNames
import HsBindgen.Frontend.Pass.MangleNames.Error
import HsBindgen.Frontend.Pass.MangleNames.IsPass
import HsBindgen.Frontend.Pass.MangleNames.Names
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass (DeclRef (..), InstancesNotResolved (..), coercePass)
import HsBindgen.IR.Translation
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Macro.Type qualified as Macro

import Doxygen.Parser.Types qualified as Doxy

{-------------------------------------------------------------------------------
  Traversal 3: Resolve names

  Rewrite every 'C.DeclId' reference into a 'DeclIdPair' and every
  'C.ScopedName' reference into a 'ScopedNamePair' using the 'NameMap', copying
  annotations across unchanged. Declarations flagged by 'detectClashes' are
  dropped (their failure is already recorded); a reference to an unmangleable
  declaration drops the referring declaration with a
  'ResolveNamesUnderlyingDeclNotMangled' failure. A reference to an unmangleable
  scoped name drops the referring declaration with a
  'ResolveNamesScopedNameNotMangled' failure.
-------------------------------------------------------------------------------}

data ResolveEnv = ResolveEnv {
      nameMap        :: NameMap
      -- | The base module that defines the Haskell name of a declaration,
      -- which every reference to the declaration carries (see 'Hs.Identifier')
    , nameBaseModule :: C.DeclId -> Hs.BaseModuleName
    }

type ResolveM   = Reader ResolveEnv
type ResolveE a = ExceptT MangleNamesResolutionError ResolveM a

resolveNames ::
     forall l. Macro.HasTypes l
  => (C.DeclId -> Hs.BaseModuleName)
  -> NameMap
  -> Set C.DeclId
  -> [C.Decl l CreateNames]
  -> ([C.Decl l MangleNames], [MangleNamesFailure])
resolveNames nameBaseModule nameMap dropped decls = (oks, failures)
  where
    env :: ResolveEnv
    env = ResolveEnv{
        nameMap        = nameMap
      , nameBaseModule = nameBaseModule
      }

    failures :: [MangleNamesFailure]
    oks      :: [C.Decl l MangleNames]
    (failures, oks) = partitionEithers $ mapMaybe resolveOne decls

    resolveOne ::
         C.Decl l CreateNames
      -> Maybe (Either MangleNamesFailure (C.Decl l MangleNames))
    resolveOne decl
      | Set.member decl.id dropped = Nothing
      | otherwise = Just $
          case runReader (runExceptT (resolveDecl decl)) env of
            Left err    -> Left  $ toFailure decl (MangleNamesResolutionError err)
            Right decl' -> Right decl'

resolveDecl ::
     Macro.HasTypes l
  => C.Decl l CreateNames
  -> ResolveE (C.Decl l MangleNames)
resolveDecl decl =
    withDeclNamespace decl.kind $ \nsProxy -> do
      hsName     <- resolveDeclName nsProxy decl.id
      hsIdent    <- identifierR decl.id (Hs.demoteNs hsName)
      comment'   <- traverse (resolve decl.id) decl.comment
      enclosing' <- mapM resolveEnclosingRef decl.enclosing
      kind'      <- resolveDeclKind decl.id decl.kind
      pure C.Decl{
          info      = decl.info
        , id        = DeclIdPair{
              declId  = decl.id
            , hsIdent = hsIdent
            }
        , comment   = comment'
        , enclosing = enclosing'
        , kind      = kind'
        , ann       = decl.ann
        }

resolveFieldInfo ::
     C.DeclId
  -> C.FieldInfo CreateNames
  -> ResolveE (C.FieldInfo MangleNames)
resolveFieldInfo ownerId fieldInfo = do
    name'    <- lookupScopedNamePairR ownerId fieldInfo.name
    comment' <- traverse (resolve ownerId) fieldInfo.comment
    pure C.FieldInfo{
        loc   = fieldInfo.loc
      , name  = name'
      , comment = comment'
      }

resolveDeclName ::
     forall ns. Hs.SingNamespace ns
  => Proxy ns -> C.DeclId -> ResolveE (Hs.Name ns)
resolveDeclName _ declId = case Hs.singNamespace @ns of
    Hs.SNsTypeConstr -> lookupTypeR declId
    Hs.SNsConstr     -> lookupDataR declId
    Hs.SNsVar        -> lookupVarR  declId

resolveEnclosingRef ::
     C.EnclosingRef CreateNames
  -> ResolveE (C.EnclosingRef MangleNames)
resolveEnclosingRef = \case
    C.EnclosingRef e -> do
      -- We must not propagate potential name mangler failures of the enclosing
      -- declaration, which is a backwards reference. Instead, we mark the
      -- reference unresolved.
      r <- tryError $ lookupTypePairR e
      pure $ either (const (C.UnresolvedEnclosingRef e)) C.EnclosingRef r
    C.UnresolvedEnclosingRef e ->
      pure $ C.UnresolvedEnclosingRef e

resolveDeclKind ::
     Macro.HasTypes l
  => C.DeclId
  -> C.DeclKind l CreateNames
  -> ResolveE (C.DeclKind l MangleNames)
resolveDeclKind ownerId = \case
    C.DeclStruct               x -> C.DeclStruct               <$> resolve ownerId x
    C.DeclUnion                x -> C.DeclUnion                <$> resolve ownerId x
    C.DeclEnum                 x -> C.DeclEnum                 <$> resolve ownerId x
    C.DeclUntaggedEnumConstant x -> C.DeclUntaggedEnumConstant <$> resolve ownerId x
    C.DeclTypedef              x -> C.DeclTypedef              <$> resolve ownerId x
    C.DeclFunction             x -> C.DeclFunction             <$> resolve ownerId x
    C.DeclMacro                x -> C.DeclMacro                <$> resolveMacro x
    C.DeclGlobal               x -> C.DeclGlobal               <$> resolve ownerId x
    C.DeclOpaque               x -> C.DeclOpaque               <$> pure (coercePass x)

{-------------------------------------------------------------------------------
  Traversal 3: name-map lookups
-------------------------------------------------------------------------------}

lookupTypeR :: C.DeclId -> ResolveE (Hs.Name Hs.NsTypeConstr)
lookupTypeR declId = do
    nameMap <- asks (.nameMap)
    case lookupType declId nameMap of
      Nothing ->
        throwError $
          ResolveNamesUnderlyingDeclNotMangled declId (NonEmpty.singleton Hs.NsTypeConstr)
      Just hsNm -> pure hsNm

lookupDataR :: C.DeclId -> ResolveE (Hs.Name Hs.NsConstr)
lookupDataR declId = do
    nameMap <- asks (.nameMap)
    case lookupData declId nameMap of
      Nothing ->
        throwError $
          ResolveNamesUnderlyingDeclNotMangled declId (NonEmpty.singleton Hs.NsConstr)
      Just hsNm -> pure hsNm

lookupVarR :: C.DeclId -> ResolveE (Hs.Name Hs.NsVar)
lookupVarR declId = do
    nameMap <- asks (.nameMap)
    case lookupVar declId nameMap of
      Nothing ->
        throwError $
          ResolveNamesUnderlyingDeclNotMangled declId (NonEmpty.singleton Hs.NsVar)
      Just hsNm -> pure hsNm

lookupScopedNameR :: C.DeclId -> C.ScopedName -> ResolveE Hs.SomeName
lookupScopedNameR declId scopedName = do
    nameMap <- asks (.nameMap)
    case lookupScopedName declId scopedName nameMap of
      Nothing ->
        throwError $
          ResolveNamesScopedNameNotMangled declId scopedName
      Just hsNm -> pure hsNm

-- | The identifier of a declaration, given its Haskell name
identifierIn :: ResolveEnv -> C.DeclId -> Hs.SomeName -> Hs.Identifier
identifierIn env declId = Hs.Identifier (env.nameBaseModule declId)

identifierR :: C.DeclId -> Hs.SomeName -> ResolveE Hs.Identifier
identifierR declId hsName = asks $ \env -> identifierIn env declId hsName

lookupTypePairR :: C.DeclId -> ResolveE DeclIdPair
lookupTypePairR declId = do
    hsName <- lookupTypeR declId
    DeclIdPair declId <$> identifierR declId (Hs.demoteNs hsName)

lookupVarPairR :: C.DeclId -> ResolveE DeclIdPair
lookupVarPairR declId = do
    hsName <- lookupVarR declId
    DeclIdPair declId <$> identifierR declId (Hs.demoteNs hsName)

lookupScopedNamePairR :: C.DeclId -> C.ScopedName -> ResolveE ScopedNamePair
lookupScopedNamePairR declId scopedName =
    ScopedNamePair scopedName <$> lookupScopedNameR declId scopedName

{-------------------------------------------------------------------------------
  Traversal 3: the 'Resolve' class and its instances per IR type
-------------------------------------------------------------------------------}

class Resolve a where
  resolve :: C.DeclId -> a CreateNames -> ResolveE (a MangleNames)

instance Resolve C.Struct where
  resolve ownerId struct = do
    fields <- mapM (resolve ownerId) struct.fields
    flam   <- C.traverseFlamField (resolve ownerId) struct.flam
    pure C.Struct{
        fields    = fields
      , flam      = flam
      , instances = InstancesNotResolved
      , ann       = struct.ann
      , sizeof    = struct.sizeof
      , alignment = struct.alignment
      }

instance Resolve C.Union where
  resolve ownerId union = do
    fields <- mapM (resolve ownerId) union.fields
    pure C.Union{
        fields    = fields
      , instances = InstancesNotResolved
      , ann       = union.ann
      , sizeof    = union.sizeof
      , alignment = union.alignment
      }

instance Resolve C.Field where
  resolve ownerId = \case
      C.FieldRegular  field -> C.FieldRegular  <$> (resolve ownerId) field
      C.FieldImplicit field -> C.FieldImplicit <$> (resolve ownerId) field

instance Resolve C.RegularField where
  resolve ownerId field = do
    fieldInfo' <- resolveFieldInfo ownerId field.info
    typ'       <- (resolve ownerId) field.typ
    pure C.RegularField{
        info      = fieldInfo'
      , typ       = typ'
      , offset    = field.offset
      , width     = field.width
      , size      = field.size
      , availability = field.availability
      , accessors = InstancesNotResolved
      , ann       = field.ann
      }

instance Resolve C.ImplicitField where
  resolve ownerId field = do
    fieldInfo' <- resolveFieldInfo ownerId field.info
    typRef'    <- resolve ownerId field.typRef
    indirect'  <- mapM (resolveIndirectField ownerId field.typRef) field.indirect
    pure C.ImplicitField{
        info      = fieldInfo'
      , typRef    = typRef'
      , offset    = field.offset
      , indirect  = indirect'
      , accessors = InstancesNotResolved
      , ann       = field.ann
      }

instance Resolve C.AnonRef where
  resolve _ownerId (C.AnonRef ref) = C.AnonRef <$> traverse lookupTypePairR ref

resolveIndirectField ::
     C.DeclId
  -> C.AnonRef CreateNames
  -> C.IndirectField CreateNames
  -> ResolveE (C.IndirectField MangleNames)
resolveIndirectField ownerId anonRef field = do
    fieldInfo' <- resolveFieldInfo ownerId field.info
    typ' <- resolve ownerId field.typ
    path' <- mapM (resolve ownerId) field.path
    ann' <- IndirectFieldNames <$> lookupScopedNamePairR anonDeclId field.info.name
    pure C.IndirectField{
        info      = fieldInfo'
      , typ       = typ'
      , offset    = field.offset
      , width     = field.width
      , size      = field.size
      , availability = field.availability
      , path      = path'
      , accessors = InstancesNotResolved
      , ann       = ann'
      }
  where
    anonDeclId :: C.DeclId
    anonDeclId = case anonRef of
        C.AnonRef (RefLocal declId) -> declId
        C.AnonRef (RefExt ext)      -> ext.declId

instance Resolve C.Enum where
  resolve ownerId enum = do
    typ'       <- (resolve ownerId) enum.typ
    constants' <- mapM (resolve ownerId) enum.constants
    pure C.Enum{
        typ       = typ'
      , constants = constants'
      , instances = InstancesNotResolved
      , ann       = enum.ann
      , sizeof    = enum.sizeof
      , alignment = enum.alignment
      }

instance Resolve C.EnumConstant where
  resolve ownerId constant = do
    fieldInfo' <- resolveFieldInfo ownerId constant.info
    pure C.EnumConstant{
        info  = fieldInfo'
      , value = constant.value
      }

instance Resolve C.UntaggedEnumConstant where
  resolve ownerId enumConst = do
    typ'      <- (resolve ownerId) enumConst.typ
    constant' <- (resolve ownerId) enumConst.constant
    pure C.UntaggedEnumConstant{
        typ      = typ'
      , constant = constant'
      }

instance Resolve C.Typedef where
  resolve ownerId typedef = do
    typ' <- C.traverseTypedefType (resolve ownerId) (resolve ownerId) typedef.typ
    pure C.Typedef{
        typ = typ'
      , alignment = typedef.alignment
      , instances = InstancesNotResolved
      , ann = typedef.ann
      }

instance Resolve C.Function where
  resolve ownerId function = do
    sig <- bitraverse resolveArg resolveRes function.sig
    pure C.Function{
        sig   = sig
      , attrs = function.attrs
      , ann   = function.ann
      }
    where
      resolveArg ::
           C.FunctionArg CreateNames
        -> ResolveE (C.FunctionArg MangleNames)
      resolveArg arg = do
        name' <- mapM (lookupScopedNamePairR ownerId) arg.name
        typ' <- resolve ownerId arg.typ
        pure C.FunctionArg{
            name = name'
          , typ  = typ'
          , ann  = arg.ann
          }

      resolveRes ::
           C.FunctionRes CreateNames
        -> ResolveE (C.FunctionRes MangleNames)
      resolveRes res = do
        typ' <- resolve ownerId res.typ
        pure C.FunctionRes{
            typ = typ'
          , ann = res.ann
          }

instance Resolve C.Global where
  resolve ownerId global = do
    typ' <- resolve ownerId global.typ
    pure C.Global{
        typ = typ'
      , instances = InstancesNotResolved
      , ann = global.ann
      }

resolveMacro ::
     Macro.HasTypes l
  => TypecheckedMacro CreateNames l
  -> ResolveE (TypecheckedMacro MangleNames l)
resolveMacro = \case
    MacroType  typ -> MacroType  <$> resolveMacroType typ
    MacroValue val -> MacroValue <$> resolveMacroValue val
    MacroRaw   raw -> pure $ MacroRaw raw

resolveMacroType ::
     Macro.HasTypes l
  => TypecheckedMacroType l CreateNames
  -> ResolveE (TypecheckedMacroType l MangleNames)
resolveMacroType macroType = do
    body' <- traverse (traverse lookupTypePairR) macroType.body
    pure TypecheckedMacroType{
        body = body'
      , deps = macroType.deps
      , ann  = macroType.ann
      }

resolveMacroValue ::
     Macro.HasTypes l
  => TypecheckedMacroValue l CreateNames
  -> ResolveE (TypecheckedMacroValue l MangleNames)
resolveMacroValue macroValue = do
    body' <- traverse lookupVarPairR macroValue.body
    pure $ TypecheckedMacroValue body' macroValue.deps

instance Resolve C.Comment where
  resolve ownerId (C.Comment comment) = C.Comment <$> mapM (resolve ownerId) comment

instance Resolve C.CommentRef where
  resolve _ownerId = \case
    C.CommentRef name Nothing mKind -> do
      env <- ask
      pure $ C.CommentRef name (searchNameMap env name mKind) mKind
    C.CommentRef name (Just declId) mKind ->
      (\pair -> C.CommentRef name (Just pair) mKind) <$> lookupAnyPair declId

-- An external binding needs no name mangling: it already gives its Haskell
-- type and the module that exports it. So each reference maps only the
-- identifier of a declaration without an external binding ('RefLocal').
instance Resolve C.Type where
  resolve ownerId = \case
      -- Interesting cases
      C.TypeRef ref -> fmap C.TypeRef $
        traverse lookupTypePairR ref
      C.TypeEnum ref -> fmap C.TypeEnum $
        C.Ref
          <$> traverse lookupTypePairR ref.name
          <*> resolve ownerId ref.underlying
      C.TypeMacro ref -> fmap C.TypeMacro $
        C.MacroRef
          <$> traverse lookupTypePairR ref.name
          <*> resolve ownerId ref.underlying
      C.TypeTypedef ref -> fmap C.TypeTypedef $
        C.Ref
          <$> traverse lookupTypePairR ref.name
          <*> resolve ownerId ref.underlying

      -- Recursive cases
      C.TypePointers n typ             -> C.TypePointers n <$> resolve ownerId typ
      C.TypeFun sig                    -> C.TypeFun <$> bitraverse (resolve ownerId) (resolve ownerId) sig
      C.TypeConstArray n typ           -> C.TypeConstArray n <$> resolve ownerId typ
      C.TypeIncompleteArray typ        -> C.TypeIncompleteArray <$> resolve ownerId typ
      C.TypeBlock typ                  -> C.TypeBlock <$> resolve ownerId typ
      C.TypeQual qual typ              -> C.TypeQual qual <$> resolve ownerId typ

      -- The other entries do not need any name mangling
      C.TypePrim prim                  -> pure $ C.TypePrim prim
      C.TypeVoid                       -> pure C.TypeVoid
      C.TypeComplex prim               -> pure $ C.TypeComplex prim

instance Resolve C.TypeFunArg where
  resolve ownerId arg = C.TypeFunArgF <$> resolve ownerId arg.typ <*> pure arg.ann

{-------------------------------------------------------------------------------
  Resolving comment references
-------------------------------------------------------------------------------}

-- | Dispatch on the Doxygen @kindref@ attribute to choose which 'C.NameKind'
-- values to try. Per-kind lookup is handled by 'lookupByKind', which narrows
-- sub-map searches:
--
-- * Compound → only tagged kinds, only 'typeConstrs' (3 lookups)
-- * Member  → ordinary + macro kinds, 'typeConstrs' + 'vars' (4 lookups)
-- * Nothing → all kinds, per-kind dispatch (7 lookups, fallback)
searchNameMap :: ResolveEnv -> Text -> Maybe Doxy.RefKind -> Maybe DeclIdPair
searchNameMap env name = \case
    Just Doxy.RefCompound ->
      searchKinds
        [ C.NameKindTagged C.TagKindStruct
        , C.NameKindTagged C.TagKindUnion
        , C.NameKindTagged C.TagKindEnum ]
    Just Doxy.RefMember ->
      searchKinds [C.NameKindOrdinary, C.NameKindMacro]
    Nothing ->
      searchKinds [minBound .. maxBound]
  where
    -- | For each 'C.NameKind', construct a 'C.DeclId' and try the appropriate
    -- sub-maps via 'lookupByKind'. Return the first match.
    searchKinds :: [C.NameKind] -> Maybe DeclIdPair
    searchKinds kinds = asum
        [ lookupByKind env kind (C.DeclId (C.DeclName name kind) False)
        | kind <- kinds
        ]

-- | Dispatch to the appropriate sub-map(s) based on 'C.NameKind'.
--
-- Tagged names can only be type constructors; ordinary and macro names can be
-- type constructors or variables.
lookupByKind :: ResolveEnv -> C.NameKind -> C.DeclId -> Maybe DeclIdPair
lookupByKind env = \case
    C.NameKindTagged{} -> lookupTypeNs
    _                 -> lookupTypeOrVarNs
  where
    pairWith :: C.DeclId -> Hs.SomeName -> DeclIdPair
    pairWith declId = DeclIdPair declId . identifierIn env declId

    lookupTypeNs :: C.DeclId -> Maybe DeclIdPair
    lookupTypeNs declId =
        pairWith declId . Hs.demoteNs <$> lookupType declId env.nameMap

    lookupTypeOrVarNs :: C.DeclId -> Maybe DeclIdPair
    lookupTypeOrVarNs declId =
        pairWith declId <$> asum
          [ Hs.demoteNs <$> lookupType declId env.nameMap
          , Hs.demoteNs <$> lookupVar  declId env.nameMap
          ]

lookupAnyPair :: C.DeclId -> ResolveE DeclIdPair
lookupAnyPair declId = do
    env <- ask
    case lookupByKind env declId.name.kind declId of
      Nothing ->
        throwError $
          ResolveNamesUnderlyingDeclNotMangled declId $ case declId.name.kind of
            C.NameKindTagged{} -> NonEmpty.singleton Hs.NsTypeConstr
            _                 -> NonEmpty.fromList [Hs.NsTypeConstr, Hs.NsVar]
      Just pair ->
        pure pair

{-------------------------------------------------------------------------------
  Internal auxiliary
-------------------------------------------------------------------------------}

-- The function 'tryError' is only available in `mtl` versions 2.3 and newer.
tryError :: MonadError e m => m a -> m (Either e a)
tryError action = (Right <$> action) `catchError` (pure . Left)
