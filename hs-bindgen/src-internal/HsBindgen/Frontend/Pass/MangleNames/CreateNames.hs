module HsBindgen.Frontend.Pass.MangleNames.CreateNames (
    -- * Pass definition
    CreateNames
    -- * Traversal 1: create names
  , createNames
    -- * Shared types (needed by traversals 2 and 3)
  , MangleNamesFailure(..)
  , toFailure
    -- * Shared utility (needed by traversal 3)
  , withDeclNamespace
  ) where

import Control.Applicative ((<|>))
import Control.Monad.Except (ExceptT, MonadError (..), liftEither, runExcept,
                             runExceptT)
import Control.Monad.Reader (Reader, asks, runReader)
import Control.Monad.State (StateT (runStateT), modify)
import Data.Foldable qualified as Foldable
import Data.List.Compat (unsnoc)
import Data.List.NonEmpty (nonEmpty)
import Data.Map qualified as Map
import Data.Proxy

import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Config.MangleCandidate (MangleCandidate (..))
import HsBindgen.Config.MangleCandidate qualified as MangleCandidate
import HsBindgen.Config.Prelims (FieldNamingStrategy (..))
import HsBindgen.Frontend.Analysis.Typedefs (TypedefAnalysis)
import HsBindgen.Frontend.Analysis.Typedefs qualified as TypedefAnalysis
import HsBindgen.Frontend.Pass.MangleNames.Error
import HsBindgen.Frontend.Pass.MangleNames.IsPass
import HsBindgen.Frontend.Pass.MangleNames.IsPass.Msg
import HsBindgen.Frontend.Pass.MangleNames.Names
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass
import HsBindgen.IR.Translation
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Macro.Type qualified as Macro

{-------------------------------------------------------------------------------
  Intermediate pass: CreateNames

  This pass is local to name mangling: it is /not/ exposed as a frontend
  artefact and not selectable via the CLI. It is the result of the first of the
  three name-mangling traversals ("create names").

  'CreateNames' creates top-level declaration names (the 'Id' slots), scoped
  names ('ScopedName'), and all local auxiliary names such as auxiliary type or
  data constructor names.

  'CreateNames', however, does not resolve names within declarations; names that
  can be referred to from other declarations are stored in the 'NameMap'
  (top-level names and scoped names). Names that are used purely locally are
  stored in annotations (local auxiliary type and data constructor names).

  The final 'resolveNames' traversal rewrites 'C.DeclId's into 'DeclIdPair's and
  'C.ScopedName's into 'ScopedNamePair's, producing 'MangleNames'.

  Note that @'Ann' ix 'CreateNames'@ and @'Ann' ix 'MangleNames'@ reduce to the
  same bundle types. The annotations can therefore be carried across directly
  during 'resolveNames'.
-------------------------------------------------------------------------------}

-- | Create names pass (local to name mangling)
type CreateNames :: Pass
data CreateNames a

type family AnnCreateNames ix where
  AnnCreateNames "Decl"                 = PrescriptiveDeclSpec
  AnnCreateNames "Enum"                 = NewtypeNames
  AnnCreateNames "Flam"                 = FlamNames
  AnnCreateNames "Struct"               = StructNames
  AnnCreateNames "Typedef"              = NewtypeNames
  AnnCreateNames "TypedefFunIndirect"   = AuxNames
  AnnCreateNames "TypecheckedMacroType" = NewtypeNames
  AnnCreateNames "Union"                = NewtypeNames
  AnnCreateNames _                      = NoAnn

instance IsPass CreateNames

instance PassId CreateNames where
  type Id CreateNames = C.DeclId

instance PassScopedName CreateNames where
  type ScopedName CreateNames = C.ScopedName

instance PassTypes CreateNames

instance PassMacro CreateNames where
  type MacroId         CreateNames = C.DeclId
  type MacroBody       CreateNames = TypecheckedMacro CreateNames
  type MacroUnderlying CreateNames = C.Type CreateNames

  macroIdId _ = id

instance PassExtBinding CreateNames where
  type ExtBinding CreateNames = BindingSpec.ResolvedExtBinding

  extBindingDeclId _ = (.declId)

instance PassCommentDecl CreateNames where
  type CommentDecl CreateNames = Maybe (C.Comment CreateNames)

instance PassInstances CreateNames

instance PassAnn CreateNames where
  type Ann ix CreateNames = AnnCreateNames ix

instance PassMsg CreateNames where
  type Msg CreateNames = C.WithLocationInfo MangleNamesMsg

{-------------------------------------------------------------------------------
  CoercePass: ResolveBindingSpecs → CreateNames

  Used by the "create names" traversal to reindex the parts of a declaration
  that do not change representation (types, comments, scoped names, enclosing
  references). The 'Id' (and hence 'MacroId'), 'ScopedName', and 'ExtBinding'
  representations agree between the two passes, so these coercions are pure
  reindexing.
-------------------------------------------------------------------------------}

instance CoercePassId                ResolveBindingSpecs CreateNames
instance CoercePassMacroId           ResolveBindingSpecs CreateNames
instance CoercePassTypes             ResolveBindingSpecs CreateNames
instance CoercePassAnn "FunctionRes" ResolveBindingSpecs CreateNames
instance CoercePassAnn "TypeFunArg"  ResolveBindingSpecs CreateNames

instance CoercePassMacroUnderlying ResolveBindingSpecs CreateNames where
  coercePassMacroUnderlying _ = coercePass

instance CoercePassCommentDecl ResolveBindingSpecs CreateNames where
  coercePassCommentDecl _ = fmap coercePass

{-------------------------------------------------------------------------------
  Shared types
-------------------------------------------------------------------------------}

data MangleNamesFailure = MangleNamesFailure {
      id  :: C.DeclId
    , err :: MangleNamesError
    }
  deriving (Show, Eq, Ord, Generic)

toFailure :: (Id p ~ C.DeclId) => C.Decl l p -> MangleNamesError -> MangleNamesFailure
toFailure d e = MangleNamesFailure d.id e

{-------------------------------------------------------------------------------
  Shared utility
-------------------------------------------------------------------------------}

withDeclNamespace ::
     (MacroBody p ~ TypecheckedMacro p)
  => C.DeclKind l p
  -> (forall ns. Hs.SingNamespace ns => Proxy ns -> r)
  -> r
withDeclNamespace kind k =
    case kind of
      C.DeclStruct{}               -> k (Proxy @Hs.NsTypeConstr)
      C.DeclUnion{}                -> k (Proxy @Hs.NsTypeConstr)
      C.DeclTypedef{}              -> k (Proxy @Hs.NsTypeConstr)
      C.DeclEnum{}                 -> k (Proxy @Hs.NsTypeConstr)
      C.DeclUntaggedEnumConstant{} -> k (Proxy @Hs.NsConstr)
      C.DeclOpaque{}               -> k (Proxy @Hs.NsTypeConstr)
      C.DeclFunction{}             -> k (Proxy @Hs.NsVar)
      C.DeclGlobal{}               -> k (Proxy @Hs.NsVar)

      C.DeclMacro macro ->
        case macro of
          MacroType{}  -> k (Proxy @Hs.NsTypeConstr)
          MacroValue{} -> k (Proxy @Hs.NsVar)
          MacroRaw{}   -> k (Proxy @Hs.NsVar)

{-------------------------------------------------------------------------------
  Internal: working with 'MangleCandidate'
-------------------------------------------------------------------------------}

type E m a = ExceptT MangleNamesCreationError m a

mangleCandidate :: forall ns.
     Hs.SingNamespace ns
  => MangleCandidate Maybe
  -> Proxy ns
  -> Text
  -> E Identity (Hs.Name ns)
mangleCandidate mc _ cName =
    case MangleCandidate.mangleCandidate mc cName of
      Just hsName -> pure hsName
      Nothing     -> throwError $ CreateNamesCouldNotMangle cName

{-------------------------------------------------------------------------------
  Traversal 1: Create names

  For each declaration we first choose its top-level name (step 1a,
  'nameForDecl'). When that succeeds, we immediately create all its
  within-declaration names (step 1b, 'createDecl'). This includes creating
  scoped names and purely local names.

  The top-level name feeds the 'NameMap' regardless of what happens in 1b: a
  squashed or otherwise un-emitted declaration must still be resolvable by name.
  Scoped names are also fed into the 'NameMap'.
-------------------------------------------------------------------------------}

createNames ::
     forall l. Macro.HasTypes l
  => TypedefAnalysis
  -> MangleCandidate Maybe
  -> FieldNamingStrategy
  -> [C.Decl l ResolveBindingSpecs]
  -> ( [C.Decl l CreateNames]
     , [(C.DeclId, Hs.Name Hs.NsTypeConstr, TypedefAnalysis.Squash)]
     , NameMap
     , Maybe (NonEmpty DupAssign)
     , [MangleNamesFailure]
     , Map C.DeclId (NonEmpty DelayedMangleNamesMsg)
     )
createNames td mc strategy decls = (
      [ decl | (_cName, _hsName, (_scopedNamePairs, decl)) <- successes ]
    , squashes
    , nameMap
    , nameMapDups
    , failures
    , messages
    )
  where
    specifiedNames :: Map C.DeclId (Hs.Name Hs.NsTypeConstr)
    specifiedNames = Map.fromList $ mapMaybe getSpecifiedName decls

    getSpecifiedName ::
      C.Decl l ResolveBindingSpecs -> Maybe (C.DeclId, Hs.Name Hs.NsTypeConstr)
    getSpecifiedName decl = (decl.id,) <$> ((.hsName) =<< decl.ann.cSpec)

    env :: CreateEnv
    env = CreateEnv{
        mangleCandidate     = mc
      , fieldNamingStrategy = strategy
      }

    results :: [CreateNamesResult ([ScopedNamePair], C.Decl l CreateNames)]
    messages :: Map C.DeclId (NonEmpty DelayedMangleNamesMsg)
    (results, messages) =
        second (Map.fromList . catMaybes) $ unzip $ map perDecl decls

    perDecl ::
         C.Decl l ResolveBindingSpecs
      -> ( CreateNamesResult ([ScopedNamePair], C.Decl l CreateNames)
         , Maybe (C.DeclId, NonEmpty DelayedMangleNamesMsg)
         )
    perDecl decl = (,(decl.id,) <$> nonEmpty msgs) $ case nameResult of
        CnFailure err      -> CnFailure err
        CnSquashed nC nH s -> CnSquashed nC nH s
        CnMangled _ nH ()  -> createNamesWithin env nH decl
      where
        nameResult :: CreateNamesResult ()
        msgs       :: [DelayedMangleNamesMsg]
        (nameResult, msgs) = nameForDecl td mc specifiedNames decl

    failures  :: [MangleNamesFailure]
    squashes  :: [(C.DeclId, Hs.Name Hs.NsTypeConstr, TypedefAnalysis.Squash)]
    successes :: [(C.DeclId, Hs.SomeName, ([ScopedNamePair], C.Decl l CreateNames))]
    (failures, squashes, successes) = partitionCreateNamesResults results

    nameMap :: NameMap
    nameMapDups :: Maybe (NonEmpty DupAssign)
    (nameMap, nameMapDups) = fromNames $
         map fromSuccess successes
      ++ map fromSquash squashes
      where
        fromSuccess (cN, hN, (scopedNamePairs, _)) = (cN, hN, scopedNamePairs)
        fromSquash (cN, hN, _)                     = (cN, Hs.demoteNs hN, [])

nameForDecl ::
     TypedefAnalysis
  -> MangleCandidate Maybe
  -> Map C.DeclId (Hs.Name Hs.NsTypeConstr)
  -> C.Decl l ResolveBindingSpecs
  -> (CreateNamesResult (), [DelayedMangleNamesMsg])
nameForDecl td mc specifiedNames decl =
    withDeclNamespace decl.kind $ \(nsProxy :: Proxy ns) ->
      let mangleNs :: Text -> Either MangleNamesCreationError (Hs.Name ns)
          mangleNs d = runExcept $ mangleCandidate mc nsProxy d
      in case Map.lookup declId td.map of
        -- Squashing always affects two declarations: the surrounding typedef
        -- (squashed) and the inner declaration, which "uses the name of" the
        -- typedef (see 'UseNameOf' below). We generate no binding for the
        -- typedef, but we still need _two_ name-map entries pointing at the same
        -- Haskell name: one for the inner declaration and one for the typedef.
        --
        -- Crucially, this squash decision is independent of whether a name was
        -- specified: a squashed typedef must never be emitted as an ordinary
        -- binding, or it would collide with the inner declaration it shares a
        -- name with. A specified name (on the typedef itself, or failing that on
        -- its squash target) is honoured for the name-map entry; otherwise we
        -- mangle the typedef's own name.
        --
        -- TODO <https://github.com/well-typed/hs-bindgen/issues/1436>
        -- When squashing becomes configurable, revisit how a specified name
        -- interacts with squashing here.
        Just (TypedefAnalysis.Squash s) ->
          case Hs.singNamespace @ns of
            Hs.SNsTypeConstr ->
              case Map.lookup declId specifiedNames
                     <|> Map.lookup s.targetId specifiedNames of
                Just hsNm -> (CnSquashed declId hsNm s, [])
                Nothing   ->
                  mangleType declId.name.text & \case
                    Left err   -> failWith err
                    Right hsNm -> (CnSquashed declId hsNm s, [])
            _otherwise ->
              failWith $ CreateNamesSquashMustBeTypeConstr
                (Hs.namespaceOf $ Hs.singNamespace @ns)

        mConclusion ->
          case Map.lookup declId specifiedNames of
            Just hsNm ->
              -- Binding spec specified a name for this declaration. This
              -- overrides any naming decision we might make here.
              (succeedWith hsNm, [])
            Nothing ->
              case mConclusion of
                Nothing ->
                  mangleNs declId.name.text & \case
                    Left err   -> failWith err
                    Right hsNm -> (succeedWith hsNm, [])
                Just (TypedefAnalysis.AddSuffix suffix) ->
                  mangleNs (declId.name.text <> suffix) & \case
                    Left err ->
                      failWith err
                    Right hsNm ->
                      ( succeedWith hsNm
                      , [MangleNamesAssignedName (Hs.demoteNs hsNm)] )
                Just (TypedefAnalysis.UseNameOf declId') ->
                  case Map.lookup declId' specifiedNames of
                    Just hsNm ->
                      ( succeedWith hsNm
                      , [ MangleNamesReusedAssignedName (Hs.demoteNs hsNm) ] )
                    Nothing ->
                      mangleNs declId'.name.text & \case
                        Left err ->
                          failWith err
                        Right hsNm ->
                          ( succeedWith hsNm
                          , [ MangleNamesAssignedName (Hs.demoteNs hsNm)
                            | declId.name.text /= declId'.name.text ] )
  where
    declId :: C.DeclId
    declId = decl.id

    failWith :: MangleNamesCreationError -> (CreateNamesResult a, [DelayedMangleNamesMsg])
    failWith err = (CnFailure $ toFailure decl (MangleNamesCreationError err), [])

    succeedWith :: Hs.SingNamespace ns => Hs.Name ns -> CreateNamesResult ()
    succeedWith n = CnMangled declId (Hs.demoteNs n) ()

    mangleType :: Text -> Either MangleNamesCreationError (Hs.Name Hs.NsTypeConstr)
    mangleType d =
      runExcept $
        mangleCandidate mc (Proxy :: Proxy Hs.NsTypeConstr) d

{-------------------------------------------------------------------------------
  Traversal 1b: within-declaration names
-------------------------------------------------------------------------------}

data CreateEnv = CreateEnv{
      mangleCandidate     :: MangleCandidate Maybe
    , fieldNamingStrategy :: FieldNamingStrategy
    }
  deriving stock (Generic)

type CreateM   = Reader CreateEnv

data CreateSt = CreateSt{
      scopedNames :: [ScopedNamePair]
    }
  deriving stock (Generic)

emptyCreateSt :: CreateSt
emptyCreateSt = CreateSt []

type CreateS   = StateT CreateSt CreateM

type CreateE a = ExceptT MangleNamesCreationError CreateS a

runCreate :: CreateEnv -> CreateSt -> CreateE a -> (Either MangleNamesCreationError a, CreateSt)
runCreate env st action = runReader (runStateT (runExceptT action) st) env

-- | Apply Haskell naming rules to a candidate name
mkName ::
     Hs.SingNamespace ns
  => Proxy ns -> Text -> CreateE (Hs.Name ns)
mkName ns candidate = do
    mc <- asks (.mangleCandidate)
    liftEither . runExcept $ mangleCandidate mc ns candidate

data CreateNamesResult a =
      CnFailure   MangleNamesFailure
    | CnSquashed  C.DeclId (Hs.Name Hs.NsTypeConstr) TypedefAnalysis.Squash
    | CnMangled   C.DeclId Hs.SomeName a

partitionCreateNamesResults ::
     [CreateNamesResult a]
  -> ( [MangleNamesFailure]
     , [(C.DeclId, Hs.Name Hs.NsTypeConstr, TypedefAnalysis.Squash)]
     , [(C.DeclId, Hs.SomeName, a)] )
partitionCreateNamesResults = rev . Foldable.foldl' aux ([], [], [])
  where
    aux (fs, ss, ds) = \case
      CnFailure  f       -> (f:fs, ss,           ds         )
      CnSquashed cN hN s -> (fs,   (cN,hN,s):ss, ds         )
      CnMangled  cN hN d -> (fs,   ss,           (cN,hN,d):ds)

    rev (fs, ss, ds) = (reverse fs, reverse ss, reverse ds)

-- | Create the within-declaration names of a declaration whose top-level
-- Haskell name, the second argument, has already been chosen in step 1a.
createNamesWithin ::
     Macro.HasTypes l
  => CreateEnv
  -> Hs.SomeName
  -> C.Decl l ResolveBindingSpecs
  -> CreateNamesResult ([ScopedNamePair], C.Decl l CreateNames)
createNamesWithin env hsName decl =
    case runCreate env emptyCreateSt (createDeclKind hsName.text decl.ann decl.kind) of
      (Left err, _)   -> CnFailure $ toFailure decl (MangleNamesCreationError err)
      (Right kind, st) -> CnMangled decl.id hsName (
          st.scopedNames
        , C.coercePassDeclWith kind decl.ann decl
        )

createDeclKind ::
     Macro.HasTypes l
  => Text
  -> PrescriptiveDeclSpec
  -> C.DeclKind l ResolveBindingSpecs
  -> CreateE (C.DeclKind l CreateNames)
createDeclKind hsName pdSpec = \case
    C.DeclStruct               x -> C.DeclStruct               <$> createStruct  hsName pdSpec x
    C.DeclUnion                x -> C.DeclUnion                <$> createUnion   hsName pdSpec x
    C.DeclEnum                 x -> C.DeclEnum                 <$> createEnum    hsName pdSpec x
    C.DeclUntaggedEnumConstant x -> C.DeclUntaggedEnumConstant <$> createUntaggedEnumConstant  x
    C.DeclTypedef              x -> C.DeclTypedef              <$> createTypedef hsName pdSpec x
    C.DeclFunction             x -> C.DeclFunction             <$> createFunction              x
    C.DeclMacro                x -> C.DeclMacro                <$> createMacro   hsName pdSpec x
    C.DeclGlobal               x -> C.DeclGlobal               <$> createGlobal                x
    C.DeclOpaque               x -> C.DeclOpaque               <$> pure (coercePass x)

{-------------------------------------------------------------------------------
  Traversal 1b: name-bundle constructors
-------------------------------------------------------------------------------}

createStructNames :: Text -> PrescriptiveDeclSpec -> CreateE StructNames
createStructNames name pdSpec = do
    let mRecordRep  = getRecordRep pdSpec
        mConstrSpec = (.constructor) =<< mRecordRep
    constr <- maybe (mkName Proxy name) return mConstrSpec
    pure StructNames{
        constr = constr
      }

-- | Create names for the flexible array member (FLAM), if present
--
-- The auxiliary type-constructor name is created exactly when there is a FLAM
-- and carried inside the 'C.Flam' constructor alongside the field, so that name
-- creation cannot diverge from code generation
-- (<https://github.com/well-typed/hs-bindgen/issues/1925>).
createFlam ::
     Text
  -> Maybe (Hs.Name Hs.NsVar)
  -> C.Flam ResolveBindingSpecs
  -> CreateE (C.Flam CreateNames)
createFlam _      _          C.NoFlam        = pure C.NoFlam
createFlam hsName mNameSpec (C.Flam field _) = do
    field'  <- createRegularField hsName mNameSpec field
    auxName <- mkName (Proxy @Hs.NsTypeConstr) (hsName <> "_Aux")
    pure $ C.Flam field' FlamNames{ aux = auxName }

-- | Generic construction of newtype names
createNewtypeNames ::
     FieldNamingStrategy
  -> Text
  -> Maybe (Hs.Name Hs.NsConstr)
  -> Maybe (Hs.Name Hs.NsVar)
  -> CreateE NewtypeNames
createNewtypeNames strategy name mConstrSpec mFieldSpec = do
    dataConstr <- maybe (mkName Proxy name) return mConstrSpec
    field      <- case mFieldSpec of
      Just fieldSpec -> return fieldSpec
      Nothing        -> mkName Proxy $ case strategy of
        AddFieldPrefixes  -> "unwrap" <> name
        OmitFieldPrefixes -> "unwrap"
    pure NewtypeNames{
        dataConstr = dataConstr
      , field      = field
      }

-- | Names of the auxiliary newtype of a typedef, given the typedef name
--
-- TODO <https://github.com/well-typed/hs-bindgen/issues/1379>
-- The name of this auxiliary type should be configurable.
createAuxNames :: FieldNamingStrategy -> Text -> CreateE AuxNames
createAuxNames strategy name = do
    typeConstr   <- mkName (Proxy @Hs.NsTypeConstr) $ name <> "_Aux"
    newtypeNames <- createNewtypeNames strategy typeConstr.text Nothing Nothing
    pure AuxNames{
        typeConstr   = typeConstr
      , newtypeNames = newtypeNames
      }

{-------------------------------------------------------------------------------
  Traversal 1b: scoped names
-------------------------------------------------------------------------------}

createFieldName ::
     Text
  -> Maybe (Hs.Name Hs.NsVar)
  -> C.ScopedName
  -> CreateE ScopedNamePair
createFieldName hsName mNameSpec fieldCName = do
    fieldHsName <- case mNameSpec of
      Just name -> return name
      Nothing   -> do
        strategy <- asks (.fieldNamingStrategy)
        mkName Proxy $ case strategy of
          AddFieldPrefixes  -> hsName <> "_" <> fieldCName.text
          OmitFieldPrefixes -> fieldCName.text
    let scopedNamePair = ScopedNamePair{
        cName  = fieldCName
      , hsName = Hs.demoteNs fieldHsName
      }
    modify $ #scopedNames %~ (scopedNamePair:)
    pure scopedNamePair

-- | Create an enum constant name
--
-- Since these live in the global namespace, we do not prepend the name of the
-- enclosing enum.
createEnumConstantName :: C.ScopedName -> CreateE ScopedNamePair
createEnumConstantName cName = do
    name <- mkName (Proxy @Hs.NsConstr) cName.text
    let scopedNamePair = ScopedNamePair{
        cName  = cName
      , hsName = Hs.demoteNs name
      }
    modify $ #scopedNames %~ (scopedNamePair:)
    pure scopedNamePair

-- | Create function argument name
--
-- Function argument names are not really used when generating Haskell code.
-- They are more relevant for documentation purposes so we don't do any
-- mangling.
createArgumentName :: C.ScopedName -> CreateE ScopedNamePair
createArgumentName argName = do
    name <- mkName (Proxy @Hs.NsVar) argName.text
    let scopedNamePair = ScopedNamePair{
        cName  = argName
      , hsName = Hs.demoteNs name
      }
    modify $ #scopedNames %~ (scopedNamePair:)
    pure scopedNamePair

{-------------------------------------------------------------------------------
  Traversal 1b: per-construct creators
-------------------------------------------------------------------------------}

createStruct ::
     Text
  -> PrescriptiveDeclSpec
  -> C.Struct ResolveBindingSpecs
  -> CreateE (C.Struct CreateNames)
createStruct hsName pdSpec struct = do
    let mRecordRep = getRecordRep pdSpec
        (fieldSpecs, flamSpec) = case struct.flam of
          C.NoFlam -> (, Nothing) . maybe (repeat Nothing) (map Just) $
            (.fields) =<< mRecordRep
          C.Flam{} -> maybe (repeat Nothing, Nothing) (bimap (map Just) Just) $
            unsnoc =<< (.fields) =<< mRecordRep
    fields <- mapM (createField hsName) (zip fieldSpecs struct.fields)
    flam   <- createFlam hsName flamSpec struct.flam
    names  <- createStructNames hsName pdSpec
    pure C.Struct{
        fields    = fields
      , flam      = flam
      , instances = InstancesNotResolved
      , ann       = names
      , sizeof    = struct.sizeof
      , alignment = struct.alignment
      }

createUnion ::
     Text
  -> PrescriptiveDeclSpec
  -> C.Union ResolveBindingSpecs
  -> CreateE (C.Union CreateNames)
createUnion hsName pdSpec union = do
    let mRecordRep  = getRecordRep pdSpec
        mConstrSpec = (.constructor) =<< mRecordRep
        fieldSpecs  = maybe (repeat Nothing) (map Just) $
          (.fields) =<< mRecordRep
    strategy <- asks (.fieldNamingStrategy)
    names    <- createNewtypeNames strategy hsName mConstrSpec Nothing
    fields   <- mapM (createField hsName) (zip fieldSpecs union.fields)
    pure C.Union{
        fields    = fields
      , instances = InstancesNotResolved
      , ann       = names
      , sizeof    = union.sizeof
      , alignment = union.alignment
      }

createField ::
     Text
  -> (Maybe (Hs.Name Hs.NsVar), C.Field ResolveBindingSpecs)
  -> CreateE (C.Field CreateNames)
createField hsName (mNameSpec, field) =
    C.mapMField
      (createRegularField  hsName mNameSpec)
      (createImplicitField hsName mNameSpec)
      field

createRegularField ::
     Text
  -> Maybe (Hs.Name Hs.NsVar)
  -> C.RegularField ResolveBindingSpecs
  -> CreateE (C.RegularField CreateNames)
createRegularField hsName mNameSpec field = do
    name' <- createFieldName hsName mNameSpec field.info.name
    pure C.RegularField{
        info   = C.FieldInfo{
                     loc     = field.info.loc
                   , name    = name'.cName
                   , comment = fmap coercePass field.info.comment
                   }
      , typ       = coercePass field.typ
      , offset    = field.offset
      , width     = field.width
      , accessors = InstancesNotResolved
      , ann       = field.ann
      }

createImplicitField ::
     Text
  -> Maybe (Hs.Name Hs.NsVar)
  -> C.ImplicitField ResolveBindingSpecs
  -> CreateE (C.ImplicitField CreateNames)
createImplicitField hsName mNameSpec field = do
    name'     <- createFieldName hsName mNameSpec field.info.name
    indirect' <- mapM (createIndirectField hsName) field.indirect
    pure C.ImplicitField{
        info = C.FieldInfo{
                   loc     = field.info.loc
                 , name    = name'.cName
                 , comment = fmap coercePass field.info.comment
                 }
      , typRef    = coercePass field.typRef
      , offset    = field.offset
      , indirect  = indirect'
      , accessors = InstancesNotResolved
      , ann       = NoAnn
      }

createIndirectField ::
     Text
  -> C.IndirectField ResolveBindingSpecs
  -> CreateE (C.IndirectField CreateNames)
createIndirectField hsName field = do
    name' <- createFieldName hsName Nothing field.info.name
    pure C.IndirectField{
        info = C.FieldInfo{
                   loc     = field.info.loc
                 , name    = name'.cName
                 , comment = fmap coercePass field.info.comment
                 }
      , typ       = coercePass field.typ
      , offset    = field.offset
      , width     = field.width
      , path      = map coercePass field.path
      , accessors = InstancesNotResolved
      , ann       = NoAnn
      }

createEnum ::
     Text
  -> PrescriptiveDeclSpec
  -> C.Enum ResolveBindingSpecs
  -> CreateE (C.Enum CreateNames)
createEnum hsName pdSpec enum = do
    let mNewtypeRep = getNewtypeRep pdSpec
        mConstrSpec = (.constructor) =<< mNewtypeRep
        mFieldSpec  = (.field) =<< mNewtypeRep
    strategy  <- asks (.fieldNamingStrategy)
    names     <- createNewtypeNames strategy hsName mConstrSpec mFieldSpec
    constants <- mapM createEnumConstant enum.constants
    pure C.Enum{
        typ       = coercePass enum.typ
      , constants = constants
      , instances = InstancesNotResolved
      , ann       = names
      , sizeof    = enum.sizeof
      , alignment = enum.alignment
      }

createEnumConstant ::
     C.EnumConstant ResolveBindingSpecs
  -> CreateE (C.EnumConstant CreateNames)
createEnumConstant constant = do
    name' <- createEnumConstantName constant.info.name
    pure C.EnumConstant{
        info  = C.FieldInfo{
                    loc     = constant.info.loc
                  , name    = name'.cName
                  , comment = fmap coercePass constant.info.comment
                  }
      , value = constant.value
      }

createUntaggedEnumConstant ::
     C.UntaggedEnumConstant ResolveBindingSpecs
  -> CreateE (C.UntaggedEnumConstant CreateNames)
createUntaggedEnumConstant enumConst = do
    constant' <- createEnumConstant enumConst.constant
    pure C.UntaggedEnumConstant{
        typ      = coercePass enumConst.typ
      , constant = constant'
      }

createTypedef ::
     Text
  -> PrescriptiveDeclSpec
  -> C.Typedef ResolveBindingSpecs
  -> CreateE (C.Typedef CreateNames)
createTypedef hsName pdSpec typedef = do
    let mNewtypeRep = getNewtypeRep pdSpec
        mConstrSpec = (.constructor) =<< mNewtypeRep
        mFieldSpec  = (.field) =<< mNewtypeRep
    strategy <- asks (.fieldNamingStrategy)
    names    <- createNewtypeNames strategy hsName mConstrSpec mFieldSpec
    typ'     <- case typedef.typ of
      C.TypedefFun sig NoAnn ->
        pure $ C.TypedefFun (C.coerceTypeFunSig sig) NoAnn
      C.TypedefFunIndirect indirections sig InstancesNotResolved NoAnn ->
        C.TypedefFunIndirect
            indirections
            (C.coerceTypeFunSig sig)
            InstancesNotResolved
          <$> createAuxNames strategy hsName
      C.TypedefOther typ ->
        pure $ C.TypedefOther (coercePass typ)
    pure C.Typedef{
        typ = typ'
      , alignment = typedef.alignment
      , instances = InstancesNotResolved
      , ann = names
      }

createFunction ::
     C.Function ResolveBindingSpecs -> CreateE (C.Function CreateNames)
createFunction function = do
    sig <- bitraverse createFunctionArg createFunctionRes function.sig
    pure C.Function{
        sig   = sig
      , attrs = function.attrs
      , ann   = function.ann
      }
  where
    createFunctionArg ::
         C.FunctionArg ResolveBindingSpecs
      -> CreateE (C.FunctionArg CreateNames)
    createFunctionArg arg = do
      name' <- traverse createArgumentName arg.name
      pure C.FunctionArg{
          name = fmap (.cName) name'
        , typ  = coercePass arg.typ
        , ann  = arg.ann
        }

    createFunctionRes ::
         C.FunctionRes ResolveBindingSpecs
      -> CreateE (C.FunctionRes CreateNames)
    createFunctionRes res = do
      pure C.FunctionRes{
          typ  = coercePass res.typ
        , ann  = res.ann
        }

createGlobal ::
     C.Global ResolveBindingSpecs
  -> CreateE (C.Global CreateNames)
createGlobal global = pure C.Global{
      typ = coercePass global.typ
    , instances = InstancesNotResolved
    , ann = global.ann
    }

createMacro ::
     Macro.HasTypes l
  => Text
  -> PrescriptiveDeclSpec
  -> TypecheckedMacro ResolveBindingSpecs l
  -> CreateE (TypecheckedMacro CreateNames l)
createMacro hsName pdSpec = \case
    MacroType  typ -> MacroType <$> createMacroType hsName pdSpec typ
    MacroValue val -> pure $ MacroValue (coercePass val)
    MacroRaw   raw -> pure $ MacroRaw raw

createMacroType ::
     Macro.HasTypes l
  => Text
  -> PrescriptiveDeclSpec
  -> TypecheckedMacroType l ResolveBindingSpecs
  -> CreateE (TypecheckedMacroType l CreateNames)
createMacroType hsName pdSpec macroType = do
    let mNewtypeRep = getNewtypeRep pdSpec
        mConstrSpec = (.constructor) =<< mNewtypeRep
        mFieldSpec  = (.field) =<< mNewtypeRep
    strategy <- asks (.fieldNamingStrategy)
    names    <- createNewtypeNames strategy hsName mConstrSpec mFieldSpec
    pure TypecheckedMacroType{
        body = macroType.body
      , deps = macroType.deps
      , ann  = names
      }

getRecordRep :: PrescriptiveDeclSpec -> Maybe BindingSpec.HsRecordRep
getRecordRep pdSpec = case (.hsRep) =<< pdSpec.hsSpec of
    Just (BindingSpec.HsTypeRepRecord rep) -> Just rep
    _otherwise                             -> Nothing

getNewtypeRep :: PrescriptiveDeclSpec -> Maybe BindingSpec.HsNewtypeRep
getNewtypeRep pdSpec = case (.hsRep) =<< pdSpec.hsSpec of
    Just (BindingSpec.HsTypeRepNewtype rep) -> Just rep
    _otherwise                              -> Nothing
