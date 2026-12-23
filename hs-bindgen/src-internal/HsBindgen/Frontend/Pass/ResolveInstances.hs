-- | Resolve the instances of the generated Haskell types
--
-- For each active declaration, we record the instances of the Haskell types we
-- generate for it, including its auxiliary types (e.g., @S_Aux@ for a struct
-- with a flexible array member). We do not decide on @ToFunPtr@ and
-- @FromFunPtr@ here (see "HsBindgen.Frontend.Pass.FunPtrInstances"). A global
-- has no instances, but the getter of a @const@ global needs @Storable@, and
-- so, we record whether its type has it.
--
-- For each field of a struct or union, we record whether we generate its value
-- accessors, @HasField@ and @HasFieldCompat@ ('ValueAccessors'). Those of a
-- struct field need no instances (it is a record field); those of a union
-- field need @Storable@ of its type, or @Bitfield@ for a bit-field. The
-- marshalling instances of a struct need @Bitfield@ of the types of its
-- bit-fields. When the type of a field lacks an instance we need of it in this
-- way, we do not generate what needs it, and issue a warning; when it lacks
-- one that a transitive instance needs (below), we do not issue a warning.
--
-- Some instances follow from the kind and shape of the declaration (e.g.,
-- @HasField@ for a struct with fields). Others are transitive (e.g., @Eq@; see
-- "HsBindgen.Frontend.Pass.ResolveInstances.Resolve"), and so, we visit the
-- declarations in dependency order.
--
-- Some instances need other classes than their own (e.g., the @CEnum@ instance
-- of an enum needs @Integral@ of its underlying type; see 'Inst.DependentOn').
-- Without them, we do not generate the @CEnum@ instance and issue a warning;
-- without the classes that pattern synonyms need, we do not bind the constants
-- either. We fail an untagged enum constant whose type lacks them.
--
-- We fail a declaration with a reference that we cannot resolve, like
-- "HsBindgen.Frontend.Pass.MangleNames" fails a declaration with a dangling
-- reference; "HsBindgen.Frontend.Pass.Select" computes the consequences. A
-- reference to a declaration that is not selected or unusable is expected
-- (e.g., a declaration that an earlier pass failed); any other is a bug.
--
-- A function has no instances, but its binding serialises the arguments and the
-- result it passes by value (see "HsBindgen.IR.PassingMethod"), and the
-- serialisation needs instances of their types. We fail a function whose
-- serialised types lack them. A function needs the names of its types only
-- ('HsBindgen.Frontend.Analysis.DeclUseGraph.NeedsNameOnly'), so the
-- dependency order does not put these types first; we visit the functions last
-- instead.
module HsBindgen.Frontend.Pass.ResolveInstances (
    resolveInstances
  ) where

import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Errors (panicPure)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.DelayedMsg (DelayedMsg (DelayedResolveInstances))
import HsBindgen.Frontend.Pass.MangleNames.IsPass (IndirectFieldNames (..))
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Pass.ResolveInstances.Error
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg
import HsBindgen.Frontend.Pass.ResolveInstances.Resolve qualified as Resolve
import HsBindgen.Frontend.Pass.TranslateTypes.FFIType qualified as FFIType
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass (AuxTypes (..),
                                                      TranslateTypes)
import HsBindgen.Frontend.Pass.TranslateTypes.PassingMethod (renderCType)
import HsBindgen.Frontend.Pass.TranslateTypes.Position
import HsBindgen.Frontend.Pass.TranslateTypes.SugarInfo (SugarInfos)
import HsBindgen.Frontend.Pass.TranslateTypes.TranslatedMacro
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.FunSig (FunSig (..))
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass
import HsBindgen.IR.PassingMethod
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
          -- 'NeedsShape' edges do not form cycles (a C type cannot contain
          -- itself by value), and no declaration needs the shape of a
          -- function. 'NeedsNameOnly' edges can form cycles; ignoring them is
          -- sound only while functions alone read instances along them.
          (DeclDB.DependencyOrder DeclDB.ShapeEdges isFunction)
          (\lookupUse -> Identity . step lookupUse)
          unit.db
    }
  where
    isFunction :: C.Decl l In -> Bool
    isFunction decl = case decl.kind of
      C.DeclFunction{} -> True
      _otherwise       -> False

    step :: LookupUse l -> C.Decl l In -> DeclDB.Step l Out
    step lookupUse decl = case processDecl sugars lookupUse decl of
      Left err -> DeclDB.Step{
          result = DeclDB.Fail $ DeclDB.ResolveInstancesFailed err
        , msgs   = []
        }
      Right (decl', msgs) -> DeclDB.Step{
          result = DeclDB.Advanced decl'
        , msgs   = map DelayedResolveInstances msgs
        }

{-------------------------------------------------------------------------------
  Monad
-------------------------------------------------------------------------------}

type M = Either ResolveInstancesError

-- | A result, with the delayed messages about the declaration
type WithMsgs a = (a, [DelayedResolveInstancesMsg])

noMsgs :: Functor f => f a -> f (WithMsgs a)
noMsgs = fmap (, [])

{-------------------------------------------------------------------------------
  References
-------------------------------------------------------------------------------}

-- | What users of a declaration refer to, over the entries resolved so far (see
-- 'DeclDB.traverseActiveWithDeps')
type LookupUse l = C.DeclId -> Maybe (DeclDB.UseSoFar l Out)

-- | The instances users of a referenced type see
type LookupRef = Hs.TypeRef -> M (Set Inst.TypeClass)

-- | Look up a reference among the entries resolved so far
--
-- The frontend generates a reference to an auxiliary type only under
-- 'Hs.FunPtr' or 'Hs.Block', where the declaration needs the name only.
lookupRef :: LookupUse l -> LookupRef
lookupRef lookupUse = \case
    Hs.TypeRefDecl ref   -> do
      target <- lookupActive lookupUse ref
      case usersSee target of
        Just insts -> pure insts
        Nothing    -> refError ref $ RefNotAType ref.declId
    Hs.TypeRefAux  ident -> Left $ ResolveInstancesUnresolvedRef $ UnresolvedRef ident RefAux

-- | Look up the resolved declaration users of a declaration refer to
lookupActive :: LookupUse l -> DeclIdPair -> M (C.Decl l Out)
lookupActive lookupUse ref = case lookupUse ref.declId of
    Just (DeclDB.UseVisited (DeclDB.UseActive target)) -> pure target
    -- Users refer to an external binding by 'Hs.ExtBinding'
    Just (DeclDB.UseVisited DeclDB.UseExternal{}) ->
      refError ref $ RefExternal ref.declId
    Just (DeclDB.UseVisited (DeclDB.UseUnavailable unavailable)) ->
      refError ref $ RefUnavailable unavailable
    Just DeclDB.UseNotVisited -> refError ref $ RefNotVisited ref.declId
    Nothing                   -> refError ref $ RefNoEntry ref.declId

refError :: DeclIdPair -> RefError -> M a
refError ref = Left . ResolveInstancesUnresolvedRef . UnresolvedRef ref.hsIdent

-- | The value accessors of the fields of an anonymous declaration, by the C
-- name of the field
type LookupAnonFields = C.AnonRef In -> M (Map C.ScopedName ValueAccessors)

-- | The anonymous declaration is a 'NeedsShape' dependency, and so, the visit
-- order resolves it first
lookupAnonFields :: LookupUse l -> LookupAnonFields
lookupAnonFields lookupUse (C.AnonRef anonRef) = case anonRef of
    -- "HsBindgen.Frontend.Pass.ResolveBindingSpecs" drops the indirect fields
    -- that go via an external binding, so we look up none of its fields
    RefExt _ext -> pure Map.empty
    RefLocal ref -> do
      decl <- lookupActive lookupUse ref
      pure $ case decl.kind of
        C.DeclStruct struct -> fieldsAccessors
          (map C.FieldRegular (toList $ C.flamStructField struct.flam)
            ++ struct.fields)
        C.DeclUnion union -> fieldsAccessors union.fields
        _otherwise -> panicPure "implicit field of a type other than struct or union"

-- | Whether we generate the value accessors of each field, the indirect fields
-- included, by C name
fieldsAccessors :: [C.Field Out] -> Map C.ScopedName ValueAccessors
fieldsAccessors = Map.fromList . concatMap (C.elimField regular implicit)
  where
    regular :: C.RegularField Out -> [(C.ScopedName, ValueAccessors)]
    regular field = [(field.info.name.cName, field.accessors)]

    implicit :: C.ImplicitField Out -> [(C.ScopedName, ValueAccessors)]
    implicit field =
          (field.info.name.cName, field.accessors)
        : [ (indirect.info.name.cName, indirect.accessors)
          | indirect <- field.indirect
          ]

-- | The instances users of a resolved declaration see; 'Nothing' if it is not
-- a type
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
resolve :: LookupRef -> Set Inst.TypeClass -> [Hs.Type] -> M (Set Inst.TypeClass)
resolve = Resolve.getInstances

{-------------------------------------------------------------------------------
  Declarations
-------------------------------------------------------------------------------}

processDecl ::
     SugarInfos
  -> LookupUse l
  -> C.Decl l In
  -> M (WithMsgs (C.Decl l Out))
processDecl sugars lookupUse decl = do
    let mSpecInstanceMap = (.instances) <$> decl.ann.hsSpec
    (kind', msgs) <- processDeclKind sugars lookupUse mSpecInstanceMap decl.kind
    pure (C.coercePassDeclWith kind' decl.ann decl, msgs)

type SpecInstanceMap =
  Map Inst.TypeClass (BindingSpec.Omittable BindingSpec.InstanceSpec)

-- | Only the declarations whose instances depend on references, the functions,
-- whose serialised types need instances, and the untagged enum constants,
-- whose pattern synonyms need instances, resolve them
processDeclKind ::
     SugarInfos
  -> LookupUse l
  -> Maybe SpecInstanceMap
  -> C.DeclKind l In
  -> M (WithMsgs (C.DeclKind l Out))
processDeclKind sugars lookupUse mSpecInstanceMap = \case
    C.DeclStruct struct ->
      first C.DeclStruct <$> processStruct lookupAnonFields' lookupRef' mSpecInstanceMap struct
    C.DeclUnion union ->
      first C.DeclUnion <$> processUnion lookupAnonFields' lookupRef' mSpecInstanceMap union
    C.DeclTypedef typedef ->
      first C.DeclTypedef <$> processTypedef sugars lookupRef' mSpecInstanceMap typedef
    C.DeclEnum enum ->
      first C.DeclEnum <$> processEnum sugars lookupRef' mSpecInstanceMap enum
    C.DeclUntaggedEnumConstant cnst ->
      noMsgs $ C.DeclUntaggedEnumConstant <$> processEnumConstant lookupRef' cnst
    C.DeclOpaque opaque ->
      first C.DeclOpaque <$> processOpaque mSpecInstanceMap opaque
    C.DeclMacro macro ->
      first C.DeclMacro <$> processMacro lookupRef' mSpecInstanceMap macro
    C.DeclFunction function ->
      noMsgs $ C.DeclFunction <$> processFunction lookupRef' function
    C.DeclGlobal global ->
      noMsgs $ C.DeclGlobal <$> processGlobal lookupRef' global
  where
    lookupRef' :: LookupRef
    lookupRef' = lookupRef lookupUse

    lookupAnonFields' :: LookupAnonFields
    lookupAnonFields' = lookupAnonFields lookupUse

{-------------------------------------------------------------------------------
  Structs
-------------------------------------------------------------------------------}

processStruct ::
     LookupAnonFields
  -> LookupRef
  -> Maybe SpecInstanceMap
  -> C.Struct In
  -> M (WithMsgs (C.Struct Out))
processStruct lookupAnonFields' lookupRef' mSpecInstanceMap struct = do
    resolved <-
      Resolve.resolveCandidates lookupRef'
        (Resolve.getCandidateInsts Inst.supportedInstances.struct)
        (map (.typ.hs) struct.fields)
    lacks <- catMaybes <$> mapM lacksBitfield bitfields
    fields' <-
      map fst <$> mapM (processField lookupAnonFields' lookupRef' recordField) struct.fields
    flam'   <-
      C.traverseFlamField
        (fmap fst . processRegularField lookupRef' recordField)
        struct.flam
    let withResolved :: Set Inst.TypeClass -> Set Inst.TypeClass
        withResolved resolved' = insts <> knownInsts fields' insts
          where
            insts = Set.insert Inst.Generic resolved' <> flamInsts

        full, insts' :: Set Inst.TypeClass
        full   = withResolved resolved
        insts' = withResolved $
          if null lacks then resolved else resolved `Set.difference` marshalInsts

        msgs :: [DelayedResolveInstancesMsg]
        msgs = toList $ do
          dropped <- nonEmpty $ Set.toList $ full `Set.difference` insts'
          fieldsLack (StructInstances dropped) lacks
    pure (
        C.Struct{
            sizeof    = struct.sizeof
          , alignment = struct.alignment
          , fields    = fields'
          , flam      = flam'
          , instances = insts'
          , ann       = struct.ann
          }
      , msgs ++ checkSpec Inst.supportedInstances.struct insts' mSpecInstanceMap
      )
  where
    -- The bit-fields of the struct itself; those of an anonymous member are
    -- the anonymous declaration's
    bitfields :: [C.RegularField In]
    bitfields = [
          field
        | C.FieldRegular field <- struct.fields
        , isJust field.width
        ]

    lacksBitfield :: C.RegularField In -> M (Maybe FieldLacks)
    lacksBitfield field =
        checkField lookupRef' field.info.name.cName [] field.typ.hs
          (Just Inst.Bitfield)

    -- The instances of the struct that marshal its bit-fields (with
    -- @HasCBitfield@ @peek@ and @poke@)
    marshalInsts :: Set Inst.TypeClass
    marshalInsts = Set.fromList [Inst.ReadRaw, Inst.WriteRaw, Inst.Storable]
    flamInsts :: Set Inst.TypeClass
    flamInsts = case struct.flam of
      C.NoFlam -> Set.empty
      C.Flam{} -> Set.singleton Inst.Flam_Offset

    knownInsts :: [C.Field Out] -> Set Inst.TypeClass -> Set Inst.TypeClass
    -- We do not generate the trivial 'Inst.HasCBitfield' instance of a struct
    -- without bit-fields, or the trivial 'Inst.HasCField' instance of a struct
    -- with only bit-fields, so as not to confuse the user.
    knownInsts fields' insts = valueAccessorInsts fields' <> Set.fromList (catMaybes [
        if any isJust (fieldWidths struct.fields)
          then Just Inst.HasCBitfield
          else Nothing
      , if any isNothing (fieldWidths struct.fields)
          then Just Inst.HasCField
          else Nothing
      , if null struct.fields then Nothing else Just Inst.HasFieldPtr
        -- TODO <https://github.com/well-typed/hs-bindgen/issues/648>: not a
        -- known instance; derived via @IsStructViaReadRaw@, whose constraints
        -- instance resolution does not handle yet
      , if Inst.ReadRaw `elem` insts && Inst.StaticSize `elem` insts
          then Just Inst.IsStruct else Nothing
      ])

{-------------------------------------------------------------------------------
  Unions
-------------------------------------------------------------------------------}

processUnion ::
     LookupAnonFields
  -> LookupRef
  -> Maybe SpecInstanceMap
  -> C.Union In
  -> M (WithMsgs (C.Union Out))
processUnion lookupAnonFields' lookupRef' mSpecInstanceMap union = do
    (fields', lacks) <-
      unzip <$> mapM (processField lookupAnonFields' lookupRef' unionField) union.fields
    insts <-
      newtypeInsts lookupRef' Nothing Map.empty (knownInsts fields') Hs.ByteArray
    let msgs :: [DelayedResolveInstancesMsg]
        msgs = toList $ fieldsLack UnionValueAccessors (catMaybes lacks)
    pure (
        C.Union{
            sizeof    = union.sizeof
          , alignment = union.alignment
          , fields    = fields'
          , instances = insts
          , ann       = union.ann
          }
      , msgs ++ checkSpec Inst.supportedInstances.union insts mSpecInstanceMap
      )
  where
    knownInsts :: [C.Field Out] -> Set Inst.TypeClass
    -- No trivial bit-field instances (see 'processStruct')
    knownInsts fields' = valueAccessorInsts fields' <> Set.fromList (catMaybes [
        Just Inst.Generic
      , if any isJust (fieldWidths union.fields)
          then Just Inst.HasCBitfield
          else Nothing
      , if any isNothing (fieldWidths union.fields)
          then Just Inst.HasCField
          else Nothing
      , if null union.fields then Nothing else Just Inst.HasFieldPtr
      , Just Inst.IsUnion
      , Just Inst.ReadRaw
      , Just Inst.StaticSize
      , Just Inst.Storable
      , Just Inst.WriteRaw
      ])

{-------------------------------------------------------------------------------
  Fields
-------------------------------------------------------------------------------}

-- | @HasField@ and @HasFieldCompat@ of a struct or union: whether we generate
-- the value accessors of some field
valueAccessorInsts :: [C.Field Out] -> Set Inst.TypeClass
valueAccessorInsts fields
  | HasValueAccessors `elem` fieldsAccessors fields
  = Set.fromList [Inst.HasField, Inst.HasFieldCompat]
  | otherwise
  = Set.empty

-- | The widths of the fields that get @HasCField@ or @HasCBitfield@ instances,
-- indirect fields included (see @flattenField@ in the backend)
fieldWidths :: [C.Field p] -> [Maybe Int]
fieldWidths = concatMap $ \case
    C.FieldRegular  field -> [field.width]
    C.FieldImplicit field -> field.width : map (.width) field.indirect

-- | The instance the value accessors of a regular or implicit field need of its
-- type, if any, given its width (if a bit-field)
type AccessorsNeed = Maybe Int -> Maybe Inst.TypeClass

-- | The value accessors of a record field need no instances
recordField :: AccessorsNeed
recordField _width = Nothing

-- | The value accessors of a union field read and write the field
unionField :: AccessorsNeed
unionField = Just . \case
    Just _bits -> Inst.Bitfield
    Nothing    -> Inst.Storable

-- | Check that the type of a field has the instance we need of it, if any
checkField ::
     LookupRef
  -> C.ScopedName         -- ^ Field
  -> [C.ScopedName]       -- ^ Indirect fields through the field
  -> Hs.Type              -- ^ Type of the field
  -> Maybe Inst.TypeClass -- ^ Instance we need of the type
  -> M (Maybe FieldLacks)
checkField lookupRef' name through typ = \case
    Nothing   -> pure Nothing
    Just clss -> do
      has' <- has lookupRef' clss typ
      pure $
        if has'
          then Nothing
          else Just FieldLacks{field = name, missing = clss, through = through}

-- | The message about the fields whose types lack instances, if any
fieldsLack :: NotGenerated -> [FieldLacks] -> Maybe DelayedResolveInstancesMsg
fieldsLack notGenerated lacks = do
    fields <- nonEmpty lacks
    pure $ ResolveInstancesFieldsLackInstances FieldsLackInstances{
        fields       = fields
      , notGenerated = notGenerated
      }

-- | The value accessors of a field, unless its type lacks the instance they need
accessorsUnless :: Maybe FieldLacks -> ValueAccessors
accessorsUnless = \case
    Nothing     -> HasValueAccessors
    Just _lacks -> NoValueAccessors

processField ::
     LookupAnonFields
  -> LookupRef
  -> AccessorsNeed
  -> C.Field In
  -> M (C.Field Out, Maybe FieldLacks)
processField lookupAnonFields' lookupRef' need = \case
    C.FieldRegular field ->
      first C.FieldRegular <$> processRegularField lookupRef' need field
    C.FieldImplicit field ->
      first C.FieldImplicit <$>
        processImplicitField lookupAnonFields' lookupRef' need field

processRegularField ::
     LookupRef
  -> AccessorsNeed
  -> C.RegularField In
  -> M (C.RegularField Out, Maybe FieldLacks)
processRegularField lookupRef' need field = do
    lacks <-
      checkField lookupRef' field.info.name.cName [] field.typ.hs
        (need field.width)
    pure (
        C.RegularField{
            info      = coercePass field.info
          , typ       = coercePass field.typ
          , offset    = field.offset
          , width     = field.width
          , size      = field.size
          , availability = field.availability
          , accessors = accessorsUnless lacks
          , ann       = field.ann
          }
      , lacks
      )

processImplicitField ::
     LookupAnonFields
  -> LookupRef
  -> AccessorsNeed
  -> C.ImplicitField In
  -> M (C.ImplicitField Out, Maybe FieldLacks)
processImplicitField lookupAnonFields' lookupRef' need field = do
    lacks <-
      checkField lookupRef' field.info.name.cName
        (map (.info.name.cName) field.indirect)
        field.typ.hs
        (need field.width)
    inAnon <- lookupAnonFields' field.typRef.c
    let accessors :: ValueAccessors
        accessors = accessorsUnless lacks
    pure (
        C.ImplicitField{
            info      = coercePass field.info
          , typRef    = coercePass field.typRef
          , offset    = field.offset
          , indirect  = map (processIndirectField inAnon accessors) field.indirect
          , accessors = accessors
          , ann       = field.ann
          }
      , lacks
      )

-- | The value accessors of an indirect field compose those of its implicit
-- field with those of the field of the anonymous declaration
processIndirectField ::
     Map C.ScopedName ValueAccessors -- ^ Fields of the anonymous declaration
  -> ValueAccessors                  -- ^ Implicit field
  -> C.IndirectField In
  -> C.IndirectField Out
processIndirectField anonFields implicitAccessors field = C.IndirectField{
        info      = coercePass field.info
      , typ       = coercePass field.typ
      , offset    = field.offset
      , width     = field.width
      , size      = field.size
      , availability = field.availability
      , path      = map coercePass field.path
      , accessors = case (implicitAccessors, inAnon) of
          (HasValueAccessors, HasValueAccessors) -> HasValueAccessors
          _otherwise                             -> NoValueAccessors
      , ann       = coercePassAnn (Proxy @'("IndirectField", In, Out)) field.ann
      }
  where
    name :: C.ScopedName
    name = field.ann.fieldNameInAnon.cName

    inAnon :: ValueAccessors
    inAnon = case Map.lookup name anonFields of
      Just accessors -> accessors
      Nothing        ->
        panicPure $ "unknown field of anonymous declaration: " ++ show name

{-------------------------------------------------------------------------------
  Typedefs
-------------------------------------------------------------------------------}

processTypedef ::
     SugarInfos
  -> LookupRef
  -> Maybe SpecInstanceMap
  -> C.Typedef In
  -> M (WithMsgs (C.Typedef Out))
processTypedef sugars lookupRef' mSpecInstanceMap typedef = do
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
    pure (
        C.Typedef{
            typ       = typ'
          , alignment = typedef.alignment
          , instances = insts
          , ann       = typedef.ann
          }
      , checkSpec Inst.supportedInstances.typedef insts mSpecInstanceMap
      )
  where
    typedefInsts :: Hs.Type -> M (Set Inst.TypeClass)
    typedefInsts hsType =
        newtypeInsts lookupRef'
          (FFIType.toFFIType sugars hsType)
          (Resolve.getCandidateInsts Inst.supportedInstances.typedef)
          knownNewtypeInsts
          hsType

-- | Instances known for the newtype of a typedef, a macro type or an enum
--
-- Without @ToFunPtr@ and @FromFunPtr@: see
-- "HsBindgen.Frontend.Pass.FunPtrInstances".
knownNewtypeInsts :: Set Inst.TypeClass
knownNewtypeInsts = Set.fromList [
      Inst.Generic
    , Inst.HasCField
    , Inst.HasField
    , Inst.HasFieldCompat
    , Inst.HasFieldPtr
    ]

{-------------------------------------------------------------------------------
  Enums
-------------------------------------------------------------------------------}

-- | Resolve the instances of an enum, and decide whether we bind its constants
processEnum ::
     SugarInfos
  -> LookupRef
  -> Maybe SpecInstanceMap
  -> C.Enum In
  -> M (WithMsgs (C.Enum Out))
processEnum sugars lookupRef' mSpecInstanceMap enum = do
    resolved <-
      newtypeInsts lookupRef'
        (FFIType.toFFIType sugars enum.typ.hs)
        (Resolve.getCandidateInsts Inst.supportedInstances.enum)
        (Set.insert Inst.StaticSize knownNewtypeInsts)
        enum.typ.hs
    -- 'Inst.enumCEnumNeeds' includes 'Inst.enumConstantNeeds'
    underlying <- resolve lookupRef' (toSet Inst.enumCEnumNeeds) [enum.typ.hs]
    let patSyns :: EnumConstants
        patSyns
          | null enum.constants                                 = PatternSynonyms
          | isNothing (lacking underlying Inst.enumConstantNeeds) = PatternSynonyms
          | otherwise                                           = NoPatternSynonyms

        msgs :: [DelayedResolveInstancesMsg]
        msgs = case lacking underlying Inst.enumCEnumNeeds of
          Nothing      -> []
          Just missing -> [
              ResolveInstancesEnumUnderlying EnumUnderlyingMissing{
                  missing   = missing
                , instances =
                    Inst.CEnum :| [Inst.SequentialCEnum | isSequential]
                , constants = patSyns
                }
            ]
        insts =
          if isSequential
            then resolved
            else Set.delete Inst.SequentialCEnum resolved
    pure (
        C.Enum{
            typ       = coercePass enum.typ
          , sizeof    = enum.sizeof
          , alignment = enum.alignment
          , constants = case patSyns of
              PatternSynonyms   -> map coercePass enum.constants
              NoPatternSynonyms -> []
          , instances = insts
          , ann       = enum.ann
          }
      , msgs ++ checkSpec Inst.supportedInstances.enum insts mSpecInstanceMap
      )
  where
    -- The values of the constants are contiguous
    isSequential :: Bool
    isSequential = case (Set.lookupMin values, Set.lookupMax values) of
      (Just minV, Just maxV) -> maxV - minV + 1 == fromIntegral (Set.size values)
      _otherwise             -> False

    values :: Set Integer
    values = Set.fromList $ map (.value) enum.constants

processEnumConstant ::
     LookupRef
  -> C.UntaggedEnumConstant In
  -> M (C.UntaggedEnumConstant Out)
processEnumConstant lookupRef' cnst = do
    insts <- resolve lookupRef' (toSet Inst.enumConstantNeeds) [cnst.typ.hs]
    case lacking insts Inst.enumConstantNeeds of
      Nothing      -> pure $ coercePass cnst
      Just missing -> Left $ ResolveInstancesEnumConstant missing

{-------------------------------------------------------------------------------
  Opaque types
-------------------------------------------------------------------------------}

processOpaque ::
     Maybe SpecInstanceMap
  -> C.Opaque In
  -> M (WithMsgs (C.Opaque Out))
processOpaque mSpecInstanceMap opaque =
    pure (
        C.Opaque{
            size      = opaque.size
          , instances = insts
          }
      , checkSpec Inst.supportedInstances.emptydata insts mSpecInstanceMap
      )
  where
    insts :: Set Inst.TypeClass
    insts = case opaque.size of
      Nothing -> Set.empty
      Just{}  -> case Map.lookup Inst.StaticSize =<< mSpecInstanceMap of
        Just BindingSpec.Omit -> Set.empty
        _otherwise            -> Set.singleton Inst.StaticSize

{-------------------------------------------------------------------------------
  Macros
-------------------------------------------------------------------------------}

processMacro ::
     LookupRef
  -> Maybe SpecInstanceMap
  -> TranslatedMacro In l
  -> M (WithMsgs (TranslatedMacro Out l))
processMacro lookupRef' mSpecInstanceMap = \case
    TMacroType macroType -> do
      insts <-
        newtypeInsts lookupRef'
          macroType.ffiType
          (Resolve.getCandidateInsts Inst.supportedInstances.typedef)
          knownNewtypeInsts
          macroType.typ
      pure (
          TMacroType TranslatedMacroType{
              typ       = macroType.typ
            , ffiType   = macroType.ffiType
            , instances = insts
            , ann       = macroType.ann
            }
        , checkSpec Inst.supportedInstances.typedef insts mSpecInstanceMap
        )
    TMacroValue val -> pure (TMacroValue (coercePass val), [])
    TMacroRaw   raw -> pure (TMacroRaw raw, [])

{-------------------------------------------------------------------------------
  Functions
-------------------------------------------------------------------------------}

-- | A function argument or result passed by value
data Serialized = Serialized{
      position :: FunPosition
    , cType    :: C.Type In
    , hsType   :: Hs.Type
      -- | The instances its serialisation needs
    , needs    :: Set Inst.TypeClass
    }

processFunction :: LookupRef -> C.Function In -> M (C.Function Out)
processFunction lookupRef' function = do
    errs <- catMaybes <$> mapM check serialized
    case nonEmpty errs of
      Nothing    -> pure $ coercePass function
      Just errs' -> Left $ ResolveInstancesNotSerializable errs'
  where
    serialized :: [Serialized]
    serialized = catMaybes $
         zipWith serializedArg (declArgPositions function.sig.args) function.sig.args
      ++ [serializedRes function.sig.res]

    serializedArg :: FunPosition -> C.FunctionArg In -> Maybe Serialized
    serializedArg pos arg = case arg.ann of
      PassDirect{}     -> Nothing
      PassSerialized{} -> Just Serialized{
          position = pos
        , cType    = arg.typ.c.typ
        , hsType   = arg.typ.hs
        , needs    = serializedArgInstances
        }

    serializedRes :: C.FunctionRes In -> Maybe Serialized
    serializedRes res = case res.ann of
      PassResNonVoid PassSerialized{} -> Just Serialized{
          position = FunPositionRes
        , cType    = res.typ.c
        , hsType   = res.typ.hs
        , needs    = serializedResInstances
        }
      _direct -> Nothing

    check :: Serialized -> M (Maybe NotSerializable)
    check x = do
      insts <- resolve lookupRef' x.needs [x.hsType]
      pure $ do
        missing <- nonEmpty $ Set.toList $ x.needs `Set.difference` insts
        pure NotSerializable{
            position = x.position
          , cType    = renderCType x.cType
          , missing  = missing
          }

{-------------------------------------------------------------------------------
  Globals
-------------------------------------------------------------------------------}

-- TODO <https://github.com/well-typed/hs-bindgen/issues/993>
-- We should check that the Storable instance has no superclass constraints.
processGlobal :: LookupRef -> C.Global In -> M (C.Global Out)
processGlobal lookupRef' global = do
    insts <- resolve lookupRef' (Set.singleton Inst.Storable) [global.typ.hs]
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
     LookupRef
  -> Maybe Hs.FFIType   -- ^ FFI type of the wrapped type
  -> Resolve.Candidates -- ^ Candidate instances
  -> Set Inst.TypeClass -- ^ Known instances
  -> Hs.Type            -- ^ The wrapped type
  -> M (Set Inst.TypeClass)
newtypeInsts lookupRef' ffiType candidateInsts knownInsts hsType = do
    resolved <- Resolve.resolveCandidates lookupRef' candidateInsts [hsType]
    let insts = knownInsts <> resolved
    pure $
      if Inst.HasFFIType `elem` insts && isJust ffiType
        then insts
        else Inst.HasFFIType `Set.delete` insts

-- | Whether the type has an instance of the class
has :: LookupRef -> Inst.TypeClass -> Hs.Type -> M Bool
has lookupRef' clss typ =
    Set.member clss <$> resolve lookupRef' (Set.singleton clss) [typ]

toSet :: NonEmpty Inst.TypeClass -> Set Inst.TypeClass
toSet = Set.fromList . toList

-- | The given classes that are not among the instances
lacking ::
     Set Inst.TypeClass
  -> NonEmpty Inst.TypeClass
  -> Maybe (NonEmpty Inst.TypeClass)
lacking insts = nonEmpty . filter (`Set.notMember` insts) . toList

checkSpec ::
     Map Inst.TypeClass Inst.SupportedStrategies
  -> Set Inst.TypeClass
  -> Maybe SpecInstanceMap
  -> [DelayedResolveInstancesMsg]
checkSpec supStratsMap insts = \case
    Nothing -> []
    Just instanceMap ->
      flip concatMap (Map.toAscList instanceMap) $ \(typeClass, oInstSpec) ->
        case Map.lookup typeClass supStratsMap of
          Nothing ->
            [ResolveInstancesTypeClassNotSupported typeClass]
          Just supStrats -> case oInstSpec of
            BindingSpec.Omit
              | Set.member typeClass insts ->
                  -- TODO <https://github.com/well-typed/hs-bindgen/issues/1528>
                  -- Implement prescriptive binding spec omit instance
                  [ResolveInstancesOmitNotImplemented typeClass]
              | otherwise -> []
            BindingSpec.Require instSpec
              -- These type classes are handled in @FunPtrInstances@, so they
              -- need to be ignored here.
              | typeClass `elem` [Inst.FromFunPtr, Inst.ToFunPtr] -> []
              | otherwise -> catMaybes [
                    case instSpec.strategy of
                      Just strat | Set.notMember strat supStrats.strategies -> Just $
                        ResolveInstancesStrategyNotSupported typeClass strat
                      Just strat | supStrats.defStrategy /= Just strat -> Just $
                        -- TODO <https://github.com/well-typed/hs-bindgen/issues/1766>
                        -- Implement prescriptive binding spec strategies
                        ResolveInstancesStrategyNotImplemented typeClass strat
                      _otherwise | Set.notMember typeClass insts -> Just $
                        -- TODO <https://github.com/well-typed/hs-bindgen/issues/1528>
                        -- Implement prescriptive binding spec require instance
                        ResolveInstancesRequireNotImplemented typeClass
                      _otherwise -> Nothing
                  , if null instSpec.constraints
                      then Nothing
                      -- TODO <https://github.com/well-typed/hs-bindgen/issues/648>
                      -- Generate instances with constraints
                      else Just $ ResolveInstancesConstraintsNotImplemented typeClass
                  ]
