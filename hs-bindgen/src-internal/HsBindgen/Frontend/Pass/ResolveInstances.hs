-- | Resolve the instances of the generated Haskell types
--
-- For each active declaration, we record the instances of the Haskell types we
-- generate for it. We do not decide on @ToFunPtr@ and @FromFunPtr@ here (see
-- "HsBindgen.Frontend.Pass.FunPtrInstances").
--
-- For a struct, union, enum, typedef, macro type or opaque type, we record the
-- instances of the generated type, and of its auxiliary types (e.g., @S_Aux@
-- for a struct with a flexible array member). The backend does not generate
-- instances for a union field or a global. However, the accessors of a union
-- field and the getter of a @const@ global need @Storable@, and so, we record
-- whether the type has it.
--
-- Some instances follow from the kind and shape of the declaration (e.g.,
-- @HasField@ for a struct with fields). Other instances are "transitive": a
-- type gets them only if the types it contains by value have them as well
-- (e.g., @Eq@ or @Storable@). For these instances, we start with all classes
-- that have a default strategy, and keep those instances that every contained
-- type has. That is, we need the instances of the 'NeedsShape' dependencies
-- first, and so, we visit the declarations in dependency order.
--
-- A Haskell type refers to another type by its Haskell name only, and so, we
-- map the names back to the dependencies of the declaration. We resolve every
-- 'NeedsShape' dependency before the walk, so that whether we fail does not
-- depend on the candidates. We fail a declaration with a reference that we
-- cannot resolve, like "HsBindgen.Frontend.Pass.MangleNames" fails a
-- declaration with a dangling reference; "HsBindgen.Frontend.Pass.Select"
-- computes the consequences. A reference to a dependency that is not selected
-- or unusable is expected (e.g., a dependency that an earlier pass failed); any
-- other is a bug. We fail only declarations whose instances depend on
-- references: functions, value macros, untagged enum constants and opaque types
-- resolve nothing.
module HsBindgen.Frontend.Pass.ResolveInstances (
    resolveInstances
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import HsBindgen.Frontend.Analysis.DeclUseGraph (Dependency (..))
import HsBindgen.Frontend.Analysis.Deps (depsOfDeclWith)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.ResolveInstances.Error
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass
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
resolveInstances sugars unit = unit{
      C.db = runIdentity $
        DeclDB.traverseActiveWithDeps
          (DeclDB.DependencyOrder DeclDB.ShapeEdges (const ()))
          (\lookupUse -> pure . step lookupUse)
          unit.db
    }
  where
    step :: LookupUse l -> C.Decl l In -> DeclDB.PassResult l Out
    step lookupUse decl = case processDecl sugars lookupUse decl of
      Left  err   -> DeclDB.Fail $ DeclDB.ResolveInstancesFailed err
      Right decl' -> DeclDB.Advanced decl'

{-------------------------------------------------------------------------------
  Monad
-------------------------------------------------------------------------------}

type M = Either ResolveInstancesError

{-------------------------------------------------------------------------------
  References
-------------------------------------------------------------------------------}

-- | What users of a declaration refer to, over the entries resolved so far (see
-- 'DeclDB.traverseActiveWithDeps')
type LookupUse l = C.DeclId -> Maybe (DeclDB.UseSoFar l Out)

-- | The instances users of the dependencies of a declaration see, by the
-- Haskell name the declaration refers to them
type Refs = Map Hs.Identifier (Set Inst.TypeClass)

-- | A resolved dependency
data Resolved = Resolved{
      -- | The dependency
      dep    :: C.DeclId
      -- | The declaration users refer to: the dependency, or its squash target
    , target :: C.DeclId
    , insts  :: Set Inst.TypeClass
    }

-- | Resolve the references of a declaration along its 'NeedsShape' edges
--
-- The Haskell types of a declaration contain these by value; the walk of
-- "HsBindgen.Frontend.Pass.ResolveInstances.Resolve" looks up no others.
getRefs :: forall l. LookupUse l -> C.DeclKind l In -> M Refs
getRefs lookupUse kind = do
    resolved <- catMaybes <$> mapM resolveDep [
        pair
      | (pair, NeedsShape) <- depsOfDeclWith macroDeps kind
      ]
    Map.traverseWithKey (\name -> fmap (.insts) . unique name) $
      Map.fromListWith (flip (<>)) [
          (name, r :| [])
        | (name, r) <- resolved
        ]
  where
    resolveDep :: DeclIdPair -> M (Maybe (Hs.Identifier, Resolved))
    resolveDep pair = fmap (pair.hsIdent,) <$> case lookupUse dep of
      Just (DeclDB.UseVisited (DeclDB.UseActive target)) ->
        case usersSee target of
          Just insts -> pure $ Just Resolved{
              dep    = dep
            , target = target.id.cName
            , insts  = insts
            }
          Nothing    -> failWith $ RefNotAType dep
      -- Users refer to an external binding by 'Hs.ExtBinding'
      Just (DeclDB.UseVisited DeclDB.UseExternal{}) -> pure Nothing
      Just (DeclDB.UseVisited (DeclDB.UseUnavailable unavailable)) ->
        failWith $ RefUnavailable unavailable
      Just DeclDB.UseNotVisited -> failWith $ RefNotVisited dep
      Nothing                   -> failWith $ RefNoEntry dep
      where
        dep :: C.DeclId
        dep = pair.cName

        failWith :: RefError -> M a
        failWith = Left . ResolveInstancesError pair.hsIdent

    -- Dependencies with the same Haskell name must have the same target
    unique :: Hs.Identifier -> NonEmpty Resolved -> M Resolved
    unique name (r :| rs) = case filter ((/= r.target) . (.target)) rs of
      []     -> pure r
      r' : _ -> Left $ ResolveInstancesError name $ RefAmbiguous r.dep r'.dep

    -- Value macros have no instances
    macroDeps :: TranslatedMacro In l -> [(DeclIdPair, Dependency)]
    macroDeps = \case
      TMacroType macroType -> macroType.refs
      _otherwise           -> []

-- | The instances users of a referenced type see
--
-- 'getRefs' resolves every dependency the walk looks up, so a name that is not
-- in the map is not a dependency.
lookupRef :: Refs -> Hs.Identifier -> M (Set Inst.TypeClass)
lookupRef refs name = case Map.lookup name refs of
    Just insts -> pure insts
    Nothing    -> Left $ ResolveInstancesError name RefUnknown

-- | The instances users of a resolved declaration see
--
-- Usually, these are the instances of the generated type. However, users of a
-- struct with a flexible array member see a synonym for @WithFlam@, which has
-- no instances. 'Nothing' for a declaration that is not a type.
usersSee :: C.Decl l Out -> Maybe (Set Inst.TypeClass)
usersSee decl = case decl.kind of
    C.DeclStruct struct -> Just $ case struct.flam of
      C.NoFlam -> struct.instances
      -- TODO <https://github.com/well-typed/hs-bindgen/issues/1572>
      -- Users see the synonym for 'WithFlam', which has no instances.
      C.Flam{} -> Set.empty
    C.DeclUnion   union                  -> Just union.instances
    C.DeclTypedef typedef                -> Just typedef.instances
    C.DeclEnum    enum                   -> Just enum.instances
    C.DeclOpaque  opaque                 -> Just opaque.instances
    C.DeclMacro   (TMacroType macroType) -> Just macroType.instances
    C.DeclMacro   _value                 -> Nothing
    C.DeclUntaggedEnumConstant{}         -> Nothing
    C.DeclFunction{}                     -> Nothing
    C.DeclGlobal{}                       -> Nothing

-- | Restrict the candidate instances to those every given type has
resolve :: Refs -> Set Inst.TypeClass -> [Hs.Type] -> M (Set Inst.TypeClass)
resolve refs = Resolve.getInstances (lookupRef refs)

{-------------------------------------------------------------------------------
  Declarations
-------------------------------------------------------------------------------}

processDecl ::
     SugarInfos
  -> LookupUse l
  -> C.Decl l In
  -> M (C.Decl l Out)
processDecl sugars lookupUse decl = do
    kind' <- processDeclKind sugars (getRefs lookupUse decl.kind) decl.kind
    pure $ C.coercePassDeclWith kind' decl.ann decl

-- | Only the declarations whose instances depend on references resolve them
processDeclKind ::
     SugarInfos
  -> M Refs
  -> C.DeclKind l In
  -> M (C.DeclKind l Out)
processDeclKind sugars getRefs' = \case
    C.DeclStruct               struct   -> C.DeclStruct   <$> withRefs processStruct            struct
    C.DeclUnion                union    -> C.DeclUnion    <$> withRefs processUnion             union
    C.DeclTypedef              typedef  -> C.DeclTypedef  <$> withRefs (processTypedef sugars) typedef
    C.DeclEnum                 enum     -> C.DeclEnum     <$> withRefs (processEnum    sugars) enum
    C.DeclUntaggedEnumConstant cnst     -> pure $ C.DeclUntaggedEnumConstant $ coercePass cnst
    C.DeclOpaque               opaque   -> pure $ C.DeclOpaque $ processOpaque opaque
    C.DeclMacro                macro    -> C.DeclMacro    <$> processMacro getRefs' macro
    C.DeclFunction             function -> pure $ C.DeclFunction $ coercePass function
    C.DeclGlobal               global   -> C.DeclGlobal   <$> withRefs processGlobal            global
  where
    withRefs :: (Refs -> a -> M b) -> a -> M b
    withRefs f x = getRefs' >>= \refs -> f refs x

{-------------------------------------------------------------------------------
  Structs
-------------------------------------------------------------------------------}

processStruct ::
     Refs
  -> C.Struct In
  -> M (C.Struct Out)
processStruct refs struct = do
    resolved <-
      resolve refs
        (Resolve.getCandidateInsts Inst.supportedInstances.struct)
        (map (.typ.hs) struct.fields)
    let insts :: Set Inst.TypeClass
        insts = Set.insert Inst.Generic resolved <> flamInsts

        insts' :: Set Inst.TypeClass
        insts' = insts <> knownInsts insts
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
        -- 'Inst.HasCBitfield', but we do not generate such trivial instances,
        -- so as not to confuse the user.
        if any (isJust . (.width)) struct.fields
          then Just Inst.HasCBitfield
          else Nothing
        -- A struct with only bit-fields trivially satisfies 'Inst.HasCField',
        -- but we do not generate such trivial instances, so as not to confuse
        -- the user.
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
  -> C.Union In
  -> M (C.Union Out)
processUnion refs union = do
    -- A union has no candidate instances: all its instances are known
    insts <- newtypeInsts refs Nothing Set.empty knownInsts Hs.ByteArray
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
        -- 'Inst.HasCBitfield', but we do not generate such trivial instances,
        -- so as not to confuse the user.
      , if any (isJust . (.width)) union.fields
          then Just Inst.HasCBitfield
          else Nothing
        -- A union with only bit-fields trivially satisfies 'Inst.HasCField',
        -- but we do not generate such trivial instances, so as not to confuse
        -- the user.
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
     SugarInfos
  -> Refs
  -> C.Typedef In
  -> M (C.Typedef Out)
processTypedef sugars refs typedef = do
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
    pure C.Typedef{
        typ       = typ'
      , instances = insts
      , ann       = typedef.ann
      }
  where
    typedefInsts :: Hs.Type -> M (Set Inst.TypeClass)
    typedefInsts hsType =
        newtypeInsts refs
          (FFIType.toFFIType sugars hsType)
          (Resolve.getCandidateInsts Inst.supportedInstances.typedef)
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
     SugarInfos
  -> Refs
  -> C.Enum In
  -> M (C.Enum Out)
processEnum sugars refs enum = do
    insts <-
      newtypeInsts refs
        (FFIType.toFFIType sugars enum.typ.hs)
        (Resolve.getCandidateInsts Inst.supportedInstances.enum)
        knownInsts
        enum.typ.hs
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

processOpaque :: C.Opaque In -> C.Opaque Out
processOpaque opaque = C.Opaque{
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

-- | Only a macro type resolves its references
processMacro ::
     M Refs
  -> TranslatedMacro In l
  -> M (TranslatedMacro Out l)
processMacro getRefs' = \case
    TMacroType macroType -> do
      refs  <- getRefs'
      insts <-
        newtypeInsts refs
          macroType.ffiType
          (Resolve.getCandidateInsts Inst.supportedInstances.typedef)
          knownTypedefInsts
          macroType.typ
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
