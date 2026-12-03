-- | Resolve the instances of the generated Haskell types
--
-- For every active declaration, this pass computes the instances of the
-- Haskell types generated for it, and records them in the @instances@ fields
-- of the declaration (@'Instances' 'ResolveInstances' = 'Set'
-- 'Inst.TypeClass'@):
--
-- * struct, union, enum, typedef, macro type, opaque type: the instances of
--   the generated type (for a struct with a flexible array member, of the
--   auxiliary type @S_Aux@);
-- * typedef of a function type behind indirections (@typedef int (*F)(char)@):
--   also the instances of the auxiliary newtype @F_Aux@;
-- * union field, including an indirect field (a field of an anonymous struct
--   or union nested in the union): @Storable@, if the field type has it (the
--   @HasField@ instances of the field need it); struct field: none;
-- * global: @Storable@, if its type has it (the getter of a @const@ global
--   needs it).
--
-- The instances of a generated type are
--
-- * the candidate instances (the 'Inst.Dependent' classes with a default
--   strategy) that every type it contains by value has as well (see
--   "HsBindgen.Frontend.Pass.ResolveInstances.Resolve"),
-- * the instances known from the kind and shape of the declaration,
-- * without @HasFFIType@, if the wrapped type of a newtype has no FFI type.
--
-- The @ToFunPtr@ and @FromFunPtr@ instances are not resolved here: see
-- "HsBindgen.Frontend.Pass.FunPtrInstances".
--
-- = Order and knowledge
--
-- A type looks up the instances of the types it contains by value, i.e., of
-- its 'NeedsShape' dependencies; a global looks up its type, along a
-- dependency of either label. Nothing looks up a function or a global. The
-- pass therefore visits the declarations in dependency order over the
-- 'NeedsShape' edges, the functions and globals last, and records, per
-- 'C.DeclId', the instances users of the declaration see. For a struct with a
-- flexible array member, these differ from the instances of the generated
-- type: users see a synonym for @WithFlam@, which has no instances.
--
-- = References
--
-- A Haskell type refers to a type by its Haskell name only ('Hs.TypRef'). The
-- pass maps the Haskell names of the dependencies of a declaration to their
-- 'C.DeclId's, following a squashed typedef to its squash target, by whose
-- name users refer to it. The entry of an inactive dependency records no
-- Haskell name; the pass takes it from the references of the declaration
-- ('DeclIdPair'). A reference to an inactive dependency has no instances:
-- "HsBindgen.Frontend.Pass.Select" deselects the declaration. Any other
-- reference that the pass cannot resolve is a bug: a name that is not among
-- the dependencies, a name of several dependencies, or a dependency whose
-- instances are not known yet. The pass emits a 'Bug' message, and drops the
-- instances that depend on the reference.
module HsBindgen.Frontend.Pass.ResolveInstances (
    resolveInstances
  ) where

import Control.Monad.State.Strict (State, gets, modify', runState)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import HsBindgen.Frontend.Analysis.DeclUseGraph (Dependency (..), UseDeclGraph)
import HsBindgen.Frontend.Analysis.DeclUseGraph qualified as DeclUseGraph
import HsBindgen.Frontend.Analysis.Deps (depsOfDeclWith)
import HsBindgen.Frontend.DeclDB (DeclDB)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.DelayedMsg
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg
import HsBindgen.Frontend.Pass.ResolveInstances.Resolve qualified as Resolve
import HsBindgen.Frontend.Pass.TranslateTypes.FFIType qualified as FFIType
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass (AuxTypes (..),
                                                      TranslateTypes)
import HsBindgen.Frontend.Pass.TranslateTypes.SugarInfo (SugarInfos)
import HsBindgen.Frontend.Pass.TranslateTypes.TranslatedMacro
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass
import HsBindgen.IR.Translation

{-------------------------------------------------------------------------------
  Top-level
-------------------------------------------------------------------------------}

type In  = TranslateTypes
type Out = ResolveInstances

-- | Resolve the instances of the active declarations
resolveInstances :: forall l.
     SugarInfos
  -> C.TranslationUnit l In
  -> C.TranslationUnit l Out
resolveInstances sugars unit = unit{C.db = db'}
  where
    db' :: DeclDB l Out
    db' =
        DeclDB.addDelayedMsgs
          (map (second DelayedResolveInstances) (reverse st.messages))
          db

    db :: DeclDB l Out
    st :: St
    (db, st) =
      flip runState initSt $
        DeclDB.traverseActive
          (DeclDB.DependencyOrder DeclDB.ShapeEdges isFunctionOrGlobal)
          (fmap DeclDB.Advanced . processDecl env)
          unit.db

    env :: Env l
    env = Env{
        sugars             = sugars
      , supportedInstances = def
      , db                 = unit.db
      , useDeclGraph       = DeclUseGraph.fromDeclUseGraph unit.db.declUseGraph
      }

-- | Functions and globals sort last: nothing looks them up
isFunctionOrGlobal :: C.Decl l p -> Bool
isFunctionOrGlobal decl = case decl.kind of
    C.DeclFunction{} -> True
    C.DeclGlobal{}   -> True
    _otherwise       -> False

{-------------------------------------------------------------------------------
  Monad
-------------------------------------------------------------------------------}

data Env l = Env{
      sugars             :: SugarInfos
    , supportedInstances :: Inst.SupportedInstances
    , db                 :: DeclDB l In
    , useDeclGraph       :: UseDeclGraph
    }

data St = St{
      -- | Per declaration, the instances its users see
      knowledge :: Map C.DeclId (Set Inst.TypeClass)
      -- | Delayed messages, in reverse order
    , messages  :: [(C.DeclId, DelayedResolveInstancesMsg)]
    }

initSt :: St
initSt = St{
      knowledge = Map.empty
    , messages  = []
    }

type M = State St

-- | Record the instances users of a declaration see
know :: C.DeclId -> Set Inst.TypeClass -> M ()
know declId insts = modify' $ \st -> st{
      knowledge = Map.insert declId insts st.knowledge
    }

addMessage :: C.DeclId -> DelayedResolveInstancesMsg -> M ()
addMessage declId msg = modify' $ \st -> st{
      messages = (declId, msg) : st.messages
    }

{-------------------------------------------------------------------------------
  References
-------------------------------------------------------------------------------}

-- | The dependencies the Haskell types of a declaration may refer to
data Refs = Refs{
      -- | The declaration
      user     :: C.DeclId
      -- | The dependencies, by the Haskell name the declaration refers to them
    , byName   :: Map Hs.Identifier (Set C.DeclId)
      -- | The inactive dependencies
      --
      -- "HsBindgen.Frontend.Pass.Select" deselects the users of an inactive
      -- declaration, so their instances do not matter.
    , inactive :: Set C.DeclId
    }

-- | The references of a declaration, along the edges with the given labels
getRefs :: forall l. Env l -> (Dependency -> Bool) -> C.Decl l In -> Refs
getRefs env followEdge decl = Refs{
      user     = user
    , byName   = Map.fromListWith (<>) [
                     (name, Set.singleton declId)
                   | (name, declId) <- refs
                   ]
    , inactive = Set.fromList $ filter (isInactive env) $ map snd refs
    }
  where
    user :: C.DeclId
    user = decl.id.cName

    refs :: [(Hs.Identifier, C.DeclId)]
    refs = catMaybes [
        ref dep
      | (dep, edge) <- DeclUseGraph.getDeps env.useDeclGraph user
      , followEdge edge
      ]

    ref :: C.DeclId -> Maybe (Hs.Identifier, C.DeclId)
    ref dep = case DeclDB.lookupEntry dep env.db of
      Just (DeclDB.Active decl') ->
        Just (decl'.id.hsIdent, dep)
      -- Users refer to a squashed typedef by the name of its target; the
      -- references of the declaration record the base module
      Just (DeclDB.Squashed _ target) ->
        (, target.c) <$> Map.lookup dep names
      -- Users refer to an external binding by 'Hs.ExtBinding'
      Just DeclDB.External{} ->
        Nothing
      -- The entry of an inactive dependency records no Haskell name, the
      -- references of the declaration do
      _inactive ->
        (, dep) <$> Map.lookup dep names

    -- The Haskell identifiers of the declarations the declaration refers to
    names :: Map C.DeclId Hs.Identifier
    names = Map.fromList [
        (pair.cName, pair.hsIdent)
      | pair <- refsOfDecl decl.kind
      ]

-- | The declarations a declaration refers to, with their Haskell names
refsOfDecl :: C.DeclKind l In -> [DeclIdPair]
refsOfDecl = \case
    C.DeclMacro (TMacroType macroType) -> macroType.refs
    kind                               -> map fst $ depsOfDeclWith (const []) kind

-- | Is the entry of a declaration inactive?
isInactive :: Env l -> C.DeclId -> Bool
isInactive env declId = case DeclDB.lookupEntry declId env.db of
    Just DeclDB.NotSelected{} -> True
    Just DeclDB.Unusable{}    -> True
    _otherwise                -> False

-- | The instances users of a referenced type see
--
-- A reference that we cannot resolve is a bug: we emit a 'Bug' message and
-- drop the instances that depend on the reference.
lookupRef :: Refs -> Hs.Identifier -> M (Set Inst.TypeClass)
lookupRef refs name =
    case Set.toList <$> Map.lookup name refs.byName of
      Nothing ->
        bug $ ResolveInstancesUnknownReference name
      Just declIds
        | any (`Set.member` refs.inactive) declIds ->
            pure Set.empty
      Just [declId] -> do
        mInsts <- gets $ Map.lookup declId . (.knowledge)
        case mInsts of
          Just insts -> pure insts
          Nothing    -> bug $ ResolveInstancesUnresolvedReference name declId
      Just declIds ->
        bug $ ResolveInstancesAmbiguousReference name declIds
  where
    bug :: DelayedResolveInstancesMsg -> M (Set Inst.TypeClass)
    bug msg = Set.empty <$ addMessage refs.user msg

-- | Restrict the candidate instances to those every given type has
resolve :: Refs -> Set Inst.TypeClass -> [Hs.Type] -> M (Set Inst.TypeClass)
resolve refs = Resolve.getInstances (lookupRef refs)

{-------------------------------------------------------------------------------
  Declarations
-------------------------------------------------------------------------------}

processDecl :: Env l -> C.Decl l In -> M (C.Decl l Out)
processDecl env decl = do
    kind' <- processDeclKind env refs declId decl.kind
    pure $ C.coercePassDeclWith kind' decl.ann decl
  where
    declId :: C.DeclId
    declId = decl.id.cName

    refs :: Refs
    refs
      | isFunctionOrGlobal decl = getRefs env (const True)    decl
      | otherwise               = getRefs env (== NeedsShape) decl

processDeclKind ::
     Env l
  -> Refs
  -> C.DeclId
  -> C.DeclKind l In
  -> M (C.DeclKind l Out)
processDeclKind env refs declId = \case
    C.DeclStruct               struct   -> C.DeclStruct   <$> processStruct  env refs declId struct
    C.DeclUnion                union    -> C.DeclUnion    <$> processUnion   refs declId union
    C.DeclTypedef              typedef  -> C.DeclTypedef  <$> processTypedef env refs declId typedef
    C.DeclEnum                 enum     -> C.DeclEnum     <$> processEnum    env refs declId enum
    C.DeclUntaggedEnumConstant cnst     -> pure $ C.DeclUntaggedEnumConstant $ coercePass cnst
    C.DeclOpaque               opaque   -> C.DeclOpaque   <$> processOpaque  declId opaque
    C.DeclMacro                macro    -> C.DeclMacro    <$> processMacro   env refs declId macro
    C.DeclFunction             function -> pure $ C.DeclFunction $ coercePass function
    C.DeclGlobal               global   -> C.DeclGlobal   <$> processGlobal  refs global

{-------------------------------------------------------------------------------
  Structs
-------------------------------------------------------------------------------}

processStruct ::
     Env l
  -> Refs
  -> C.DeclId
  -> C.Struct In
  -> M (C.Struct Out)
processStruct env refs declId struct = do
    resolved <-
      resolve refs
        (Resolve.getCandidateInsts env.supportedInstances.struct)
        (map (.typ.hs) struct.fields)
    let insts :: Set Inst.TypeClass
        insts = Set.insert Inst.Generic resolved <> flamInsts

        insts' :: Set Inst.TypeClass
        insts' = insts <> knownInsts insts
    know declId $ case struct.flam of
      C.NoFlam -> insts'
      -- TODO <https://github.com/well-typed/hs-bindgen/issues/1572>
      -- Users see the synonym for 'WithFlam', which has no instances.
      C.Flam{} -> Set.empty
    -- The accessors of a struct field need no instances
    fields' <- mapM (processField noFieldInsts) struct.fields
    flam'   <- C.traverseFlamField (processRegularField noFieldInsts) struct.flam
    pure C.Struct{
        sizeof    = struct.sizeof
      , alignment = struct.alignment
      , fields    = fields'
      , flam      = flam'
      , instances = insts'
      , ann       = struct.ann
      }
  where
    flamInsts :: Set Inst.TypeClass
    flamInsts = case struct.flam of
      C.NoFlam -> Set.empty
      C.Flam{} -> Set.singleton Inst.Flam_Offset

    knownInsts :: Set Inst.TypeClass -> Set Inst.TypeClass
    knownInsts insts = Set.fromList $ catMaybes [
        -- A struct with only non-bit-fields trivially satisfies
        -- 'Inst.HasCBitfield', but we omit such trivial instances as not to
        -- confuse the user.
        if any (isJust . (.width)) struct.fields
          then Just Inst.HasCBitfield
          else Nothing
        -- A struct with only bit-fields trivially satisfies 'Inst.HasCField',
        -- but we omit such trivial instances as not to confuse the user.
      , if any (isNothing . (.width)) struct.fields
          then Just Inst.HasCField
          else Nothing
      , if null struct.fields then Nothing else Just Inst.HasField
      , if null struct.fields then Nothing else Just Inst.HasFieldPtr
      , if null struct.fields then Nothing else Just Inst.HasFieldCompat
        -- TODO <https://github.com/well-typed/hs-bindgen/issues/648>: this is
        -- actually not a "known" instance: it is derived via
        -- @IsStructViaReadRaw@, whose instance requires 'Inst.ReadRaw' and
        -- 'Inst.StaticSize', and instance resolution does not handle such
        -- constraints yet
      , if Inst.ReadRaw `elem` insts && Inst.StaticSize `elem` insts
          then Just Inst.IsStruct else Nothing
      ]

{-------------------------------------------------------------------------------
  Unions
-------------------------------------------------------------------------------}

processUnion ::
     Refs
  -> C.DeclId
  -> C.Union In
  -> M (C.Union Out)
processUnion refs declId union = do
    -- A union has no candidate instances: all its instances are known
    insts <- newtypeInsts refs Nothing Set.empty knownInsts Hs.ByteArray
    know declId insts
    fields' <- mapM (processField fieldStorable) union.fields
    pure C.Union{
        sizeof    = union.sizeof
      , alignment = union.alignment
      , fields    = fields'
      , instances = insts
      , ann       = union.ann
      }
  where
    -- The @HasField@ instances of a union field need 'Inst.Storable'
    fieldStorable :: FieldInsts
    fieldStorable typ = resolve refs (Set.singleton Inst.Storable) [typ]

    knownInsts :: Set Inst.TypeClass
    knownInsts = Set.fromList $ catMaybes [
        Just Inst.Generic
        -- A union with only non-bit-fields trivially satisfies
        -- 'Inst.HasCBitfield', but we omit such trivial instances as not to
        -- confuse the user.
      , if any (isJust . (.width)) union.fields
          then Just Inst.HasCBitfield
          else Nothing
        -- A union with only bit-fields trivially satisfies 'Inst.HasCField',
        -- but we omit such trivial instances as not to confuse the user.
      , if any (isNothing . (.width)) union.fields
          then Just Inst.HasCField
          else Nothing
      , if null union.fields then Nothing else Just Inst.HasField
      , if null union.fields then Nothing else Just Inst.HasFieldCompat
      , if null union.fields then Nothing else Just Inst.HasFieldPtr
      , Just Inst.IsUnion
      , Just Inst.ReadRaw
      , Just Inst.StaticSize
      , Just Inst.Storable
      , Just Inst.WriteRaw
      ]

{-------------------------------------------------------------------------------
  Fields
-------------------------------------------------------------------------------}

-- | The instances the accessors of a field need, given the field type
type FieldInsts = Hs.Type -> M (Set Inst.TypeClass)

noFieldInsts :: FieldInsts
noFieldInsts _typ = pure Set.empty

processField :: FieldInsts -> C.Field In -> M (C.Field Out)
processField fieldInsts =
    C.mapMField
      (processRegularField fieldInsts)
      (processImplicitField fieldInsts)

processRegularField :: FieldInsts -> C.RegularField In -> M (C.RegularField Out)
processRegularField fieldInsts field = do
    insts <- fieldInsts field.typ.hs
    pure C.RegularField{
        info      = coercePass field.info
      , typ       = coercePass field.typ
      , offset    = field.offset
      , width     = field.width
      , instances = insts
      , ann       = field.ann
      }

processImplicitField ::
     FieldInsts
  -> C.ImplicitField In
  -> M (C.ImplicitField Out)
processImplicitField fieldInsts field = do
    insts     <- fieldInsts field.typ.hs
    indirect' <- mapM (processIndirectField fieldInsts) field.indirect
    pure C.ImplicitField{
        info      = coercePass field.info
      , typRef    = coercePass field.typRef
      , offset    = field.offset
      , indirect  = indirect'
      , instances = insts
      , ann       = field.ann
      }

processIndirectField ::
     FieldInsts
  -> C.IndirectField In
  -> M (C.IndirectField Out)
processIndirectField fieldInsts field = do
    insts <- fieldInsts field.typ.hs
    pure C.IndirectField{
        info      = coercePass field.info
      , typ       = coercePass field.typ
      , offset    = field.offset
      , width     = field.width
      , path      = map coercePass field.path
      , instances = insts
      , ann       = coercePassAnn (Proxy @'("IndirectField", In, Out)) field.ann
      }

{-------------------------------------------------------------------------------
  Typedefs
-------------------------------------------------------------------------------}

processTypedef ::
     Env l
  -> Refs
  -> C.DeclId
  -> C.Typedef In
  -> M (C.Typedef Out)
processTypedef env refs declId typedef = do
    (typ', insts) <- case typedef.typ of
      C.TypedefFun sig hsType -> do
        insts <- typedefInsts hsType
        pure (C.TypedefFun (C.coerceTypeFunSig sig) hsType, insts)
      C.TypedefFunIndirect indirections sig _insts ann@(_auxNames, auxTypes) -> do
        auxInsts <- typedefInsts auxTypes.funType
        insts    <- typedefInsts auxTypes.mainType
        pure (
            C.TypedefFunIndirect
              indirections
              (C.coerceTypeFunSig sig)
              auxInsts
              ann
          , insts
          )
      C.TypedefOther typ -> do
        insts <- typedefInsts typ.hs
        pure (C.TypedefOther (coercePass typ), insts)
    know declId insts
    pure C.Typedef{
        typ       = typ'
      , instances = insts
      , ann       = typedef.ann
      }
  where
    typedefInsts :: Hs.Type -> M (Set Inst.TypeClass)
    typedefInsts hsType =
        newtypeInsts refs
          (FFIType.toFFIType env.sugars hsType)
          (Resolve.getCandidateInsts env.supportedInstances.typedef)
          knownTypedefInsts
          hsType

-- | Instances known for the newtype of a typedef or a macro type
--
-- Without @ToFunPtr@ and @FromFunPtr@: see
-- "HsBindgen.Frontend.Pass.FunPtrInstances".
knownTypedefInsts :: Set Inst.TypeClass
knownTypedefInsts = Set.fromList [
      Inst.Generic
    , Inst.HasCField
    , Inst.HasField
    , Inst.HasFieldCompat
    , Inst.HasFieldPtr
    ]

{-------------------------------------------------------------------------------
  Enums
-------------------------------------------------------------------------------}

processEnum ::
     Env l
  -> Refs
  -> C.DeclId
  -> C.Enum In
  -> M (C.Enum Out)
processEnum env refs declId enum = do
    insts <-
      newtypeInsts refs
        (FFIType.toFFIType env.sugars enum.typ.hs)
        (Resolve.getCandidateInsts env.supportedInstances.enum)
        knownInsts
        enum.typ.hs
    know declId insts
    pure C.Enum{
        typ       = coercePass enum.typ
      , sizeof    = enum.sizeof
      , alignment = enum.alignment
      , constants = map coercePass enum.constants
      , instances = insts
      , ann       = enum.ann
      }
  where
    knownInsts :: Set Inst.TypeClass
    knownInsts = Set.fromList $ catMaybes [
        Just Inst.CEnum
      , Just Inst.Generic
      , Just Inst.HasCField
      , Just Inst.HasField
      , Just Inst.HasFieldCompat
      , Just Inst.HasFieldPtr
      , Just Inst.Prim
      , Just Inst.Read
      , Just Inst.ReadRaw
      , Inst.SequentialCEnum <$ guard isSequential
      , Just Inst.Show
      , Just Inst.StaticSize
      , Just Inst.Storable
      , Just Inst.WriteRaw
      ]

    -- The values of the constants are contiguous
    isSequential :: Bool
    isSequential = case (Set.lookupMin values, Set.lookupMax values) of
      (Just minV, Just maxV) -> maxV - minV + 1 == fromIntegral (Set.size values)
      _otherwise             -> False

    values :: Set Integer
    values = Set.fromList $ map (.value) enum.constants

{-------------------------------------------------------------------------------
  Opaque types
-------------------------------------------------------------------------------}

processOpaque :: C.DeclId -> C.Opaque In -> M (C.Opaque Out)
processOpaque declId opaque = do
    know declId insts
    pure C.Opaque{
        size      = opaque.size
      , instances = insts
      }
  where
    -- TODO <https://github.com/well-typed/hs-bindgen/issues/1528>
    -- Do not generate a 'StaticSize' instance if it is omitted in a
    -- prescriptive binding specification.
    insts :: Set Inst.TypeClass
    insts = case opaque.size of
      Just _size -> Set.singleton Inst.StaticSize
      Nothing    -> Set.empty

{-------------------------------------------------------------------------------
  Macros
-------------------------------------------------------------------------------}

processMacro ::
     Env l
  -> Refs
  -> C.DeclId
  -> TranslatedMacro In l
  -> M (TranslatedMacro Out l)
processMacro env refs declId = \case
    TMacroType macroType -> do
      insts <-
        newtypeInsts refs
          macroType.ffiType
          (Resolve.getCandidateInsts env.supportedInstances.typedef)
          knownTypedefInsts
          macroType.typ
      know declId insts
      pure $ TMacroType TranslatedMacroType{
          typ       = macroType.typ
        , refs      = macroType.refs
        , ffiType   = macroType.ffiType
        , instances = insts
        , ann       = macroType.ann
        }
    TMacroValue val -> pure $ TMacroValue $ coercePass val
    TMacroRaw   raw -> pure $ TMacroRaw raw

{-------------------------------------------------------------------------------
  Globals
-------------------------------------------------------------------------------}

-- | The getter of a @const@ global needs 'Inst.Storable'
--
-- TODO <https://github.com/well-typed/hs-bindgen/issues/993>
-- We should check that the Storable instance has no superclass constraints.
processGlobal :: Refs -> C.Global In -> M (C.Global Out)
processGlobal refs global = do
    insts <- resolve refs (Set.singleton Inst.Storable) [global.typ.hs]
    pure C.Global{
        typ       = coercePass global.typ
      , instances = insts
      , ann       = global.ann
      }

{-------------------------------------------------------------------------------
  Internal auxiliary
-------------------------------------------------------------------------------}

-- | Instances of a generated newtype
--
-- Keeps @HasFFIType@ only if the wrapped type has an FFI type.
newtypeInsts ::
     Refs
  -> Maybe Hs.FFIType   -- ^ FFI type of the wrapped type
  -> Set Inst.TypeClass -- ^ Candidate instances
  -> Set Inst.TypeClass -- ^ Known instances
  -> Hs.Type            -- ^ The wrapped type
  -> M (Set Inst.TypeClass)
newtypeInsts refs ffiType candidateInsts knownInsts hsType = do
    resolved <- resolve refs candidateInsts [hsType]
    let insts = knownInsts <> resolved
    pure $
      if Inst.HasFFIType `elem` insts && isJust ffiType
        then insts
        else Inst.HasFFIType `Set.delete` insts
