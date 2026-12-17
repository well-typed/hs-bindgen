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
-- type gets them only if the types it needs the shape of have them as well
-- (e.g., @Eq@ or @Storable@; see
-- "HsBindgen.Frontend.Pass.ResolveInstances.Resolve"). For these instances, we
-- start with all classes that have a default strategy, and keep those
-- instances that every such type has. That is, we need the instances of the
-- 'HsBindgen.Frontend.Analysis.DeclUseGraph.NeedsShape' dependencies first,
-- and so, we visit the declarations in dependency order.
--
-- Some instances need other classes than their own (e.g., the @CEnum@ instance
-- of an enum needs @Integral@ of its underlying type; see
-- 'Inst.DependentOn'). Without them, we generate no @CEnum@ instance with a
-- warning; without the classes that pattern synonyms need, not even pattern
-- synonyms for the constants. We fail an untagged enum constant whose type
-- lacks them.
--
-- A Haskell type refers to another type by its t'C.DeclId', and we look up
-- what users of that declaration see. The walk looks up every 'NeedsShape'
-- dependency, also once no candidate remains, so that whether we fail does not
-- depend on the candidates. We fail a declaration with a reference that we
-- cannot resolve, like "HsBindgen.Frontend.Pass.MangleNames" fails a
-- declaration with a dangling reference; "HsBindgen.Frontend.Pass.Select"
-- computes the consequences. A reference to a declaration that is not selected
-- or unusable is expected (e.g., a declaration that an earlier pass failed);
-- any other is a bug. Value macros and opaque types resolve nothing.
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

import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.DelayedMsg (DelayedMsg (DelayedResolveInstances))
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
          -- A C type cannot contain itself by value, so the 'NeedsShape'
          -- edges form no cycle. No declaration needs the shape of a
          -- function, so the key puts the functions last. The order ignores
          -- 'NeedsNameOnly' edges, which can close cycles; it holds only while
          -- functions are the only declarations that read instances along them.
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
-- The walk of "HsBindgen.Frontend.Pass.ResolveInstances.Resolve" looks up the
-- 'NeedsShape' dependencies of the declaration, and so, the visit order
-- resolves them first. For a function, it looks up 'NeedsNameOnly'
-- dependencies, resolved only because we visit the functions last (see the
-- module header).
--
-- The frontend generates a reference to an auxiliary type only under
-- 'Hs.FunPtr' or 'Hs.Block' (in a typedef of a pointer to a function type),
-- that is, where the declaration needs the name only.
lookupRef :: LookupUse l -> LookupRef
lookupRef lookupUse = \case
    Hs.TypeRefDecl ref   -> lookupDecl ref
    Hs.TypeRefAux  ident -> Left $ ResolveInstancesUnresolvedRef $ UnresolvedRef ident RefAux
  where
    lookupDecl :: DeclIdPair -> M (Set Inst.TypeClass)
    lookupDecl ref = case lookupUse ref.declId of
        Just (DeclDB.UseVisited (DeclDB.UseActive target)) ->
          case usersSee target of
            Just insts -> pure insts
            Nothing    -> failWith $ RefNotAType ref.declId
        -- Users refer to an external binding by 'Hs.ExtBinding'
        Just (DeclDB.UseVisited DeclDB.UseExternal{}) ->
          failWith $ RefExternal ref.declId
        Just (DeclDB.UseVisited (DeclDB.UseUnavailable unavailable)) ->
          failWith $ RefUnavailable unavailable
        Just DeclDB.UseNotVisited -> failWith $ RefNotVisited ref.declId
        Nothing                   -> failWith $ RefNoEntry ref.declId
      where
        failWith :: RefError -> M a
        failWith = Left . ResolveInstancesUnresolvedRef . UnresolvedRef ref.hsIdent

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
    (kind', msgs) <- processDeclKind sugars (lookupRef lookupUse) decl.kind
    pure (C.coercePassDeclWith kind' decl.ann decl, msgs)

-- | Only the declarations whose instances depend on references, the functions,
-- whose serialised types need instances, and the untagged enum constants,
-- whose pattern synonyms need instances, resolve them
processDeclKind ::
     SugarInfos
  -> LookupRef
  -> C.DeclKind l In
  -> M (WithMsgs (C.DeclKind l Out))
processDeclKind sugars lookupRef' = \case
    C.DeclStruct               struct   -> noMsgs $ C.DeclStruct   <$> processStruct           lookupRef' struct
    C.DeclUnion                union    -> noMsgs $ C.DeclUnion    <$> processUnion            lookupRef' union
    C.DeclTypedef              typedef  -> noMsgs $ C.DeclTypedef  <$> processTypedef sugars   lookupRef' typedef
    C.DeclEnum                 enum     -> first C.DeclEnum        <$> processEnum    sugars   lookupRef' enum
    C.DeclUntaggedEnumConstant cnst     -> noMsgs $ C.DeclUntaggedEnumConstant <$> processEnumConstant     lookupRef' cnst
    C.DeclOpaque               opaque   -> noMsgs $ pure $ C.DeclOpaque $ processOpaque opaque
    C.DeclMacro                macro    -> noMsgs $ C.DeclMacro    <$> processMacro            lookupRef' macro
    C.DeclFunction             function -> noMsgs $ C.DeclFunction <$> processFunction         lookupRef' function
    C.DeclGlobal               global   -> noMsgs $ C.DeclGlobal   <$> processGlobal           lookupRef' global

{-------------------------------------------------------------------------------
  Structs
-------------------------------------------------------------------------------}

processStruct ::
     LookupRef
  -> C.Struct In
  -> M (C.Struct Out)
processStruct lookupRef' struct = do
    resolved <-
      Resolve.resolveCandidates lookupRef'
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
     LookupRef
  -> C.Union In
  -> M (C.Union Out)
processUnion lookupRef' union = do
    -- A union has no candidate instances: all its instances are known
    insts <- newtypeInsts lookupRef' Nothing Map.empty knownInsts Hs.ByteArray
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
    fieldStorable typ = resolve lookupRef' (Set.singleton Inst.Storable) [typ]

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
  -> LookupRef
  -> C.Typedef In
  -> M (C.Typedef Out)
processTypedef sugars lookupRef' typedef = do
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
  -> C.Enum In
  -> M (WithMsgs (C.Enum Out))
processEnum sugars lookupRef' enum = do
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
    pure (
        C.Enum{
            typ       = coercePass enum.typ
          , sizeof    = enum.sizeof
          , alignment = enum.alignment
          , constants = case patSyns of
              PatternSynonyms   -> map coercePass enum.constants
              NoPatternSynonyms -> []
          , instances =
              if isSequential
                then resolved
                else Set.delete Inst.SequentialCEnum resolved
          , ann       = enum.ann
          }
      , msgs
      )
  where
    -- The values of the constants are contiguous
    isSequential :: Bool
    isSequential = case (Set.lookupMin values, Set.lookupMax values) of
      (Just minV, Just maxV) -> maxV - minV + 1 == fromIntegral (Set.size values)
      _otherwise             -> False

    values :: Set Integer
    values = Set.fromList $ map (.value) enum.constants

-- | Fail an untagged enum constant whose type lacks the instances its pattern
-- synonym needs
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
     LookupRef
  -> TranslatedMacro In l
  -> M (TranslatedMacro Out l)
processMacro lookupRef' = \case
    TMacroType macroType -> do
      insts <-
        newtypeInsts lookupRef'
          macroType.ffiType
          (Resolve.getCandidateInsts Inst.supportedInstances.typedef)
          knownNewtypeInsts
          macroType.typ
      pure $ TMacroType TranslatedMacroType{
          typ       = macroType.typ
        , ffiType   = macroType.ffiType
        , instances = insts
        , ann       = macroType.ann
        }
    TMacroValue val -> pure $ TMacroValue $ coercePass val
    TMacroRaw   raw -> pure $ TMacroRaw raw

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

-- | Fail a function with an argument or result we cannot serialise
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

-- | The getter of a @const@ global needs 'Inst.Storable'
--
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

toSet :: NonEmpty Inst.TypeClass -> Set Inst.TypeClass
toSet = Set.fromList . toList

-- | The given classes that are not among the instances
lacking ::
     Set Inst.TypeClass
  -> NonEmpty Inst.TypeClass
  -> Maybe (NonEmpty Inst.TypeClass)
lacking insts = nonEmpty . filter (`Set.notMember` insts) . toList
