{-# LANGUAGE MagicHash #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE UnboxedTuples #-}

-- | Simplified HS translation (from high level HS)
module HsBindgen.Backend.SHs.Translation (
    translateDecls,
    translateType,
    translateTypeLocal,
) where

import Data.ByteString qualified as BS
import Data.Char qualified
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import DeBruijn.Idx

import HsBindgen.Backend.Category
import HsBindgen.Backend.Global
import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Backend.Hs.CallConv
import HsBindgen.Backend.Hs.Haddock.Documentation qualified as HsDoc
import HsBindgen.Backend.Hs.Name qualified as Hs
import HsBindgen.Backend.Level
import HsBindgen.Backend.SHs.AST
import HsBindgen.Backend.SHs.AST.Expr (FBind (FBind))
import HsBindgen.Backend.SHs.Translation.Common
import HsBindgen.Backend.SHs.Translation.RawMacro
import HsBindgen.Config.Prelims (BaseModuleName)
import HsBindgen.Errors
import HsBindgen.Frontend.Pass.Final
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.FunSig
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass
import HsBindgen.IR.Translation
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Macro.Interface qualified as Macro
import HsBindgen.Macro.Type qualified as Macro
import HsBindgen.NameHint

{-------------------------------------------------------------------------------
  Declarations
-------------------------------------------------------------------------------}

-- | Translate the declarations of one base module
--
-- The base module decides which references print qualified (see
-- 'translateType').
translateDecls ::
     forall l. Macro.HasTypes l
  => Macro.Lang l
  -> BaseModuleName
     -- ^ The base module whose modules hold the declarations
  -> ByCategory_ [Hs.Decl l]
  -> ByCategory_ ([CWrapper], [SDecl])
translateDecls macroLang currentBase = fmap go
  where
    go :: [Hs.Decl l] -> ([CWrapper], [SDecl])
    go decls = (wrappers, map (translateDecl currentBase macroLang) decls)
      where
        wrappers = getCWrappers decls

-- Find and assemble C sources required by foreign imports.
getCWrappers :: [Hs.Decl l] -> [CWrapper]
getCWrappers decls = mapMaybe getCWrapper decls
  where
    getCWrapper :: Hs.Decl l -> Maybe CWrapper
    getCWrapper = \case
      Hs.DeclForeignImport importDecl ->
        case importDecl.callConv of
          CallConvUserlandCapi w -> Just w
          _otherCallConv         -> Nothing
      _otherDecl -> Nothing

translateDecl ::
     Macro.HasTypes l
  => BaseModuleName
  -> Macro.Lang l
  -> Hs.Decl l
  -> SDecl
translateDecl currentBase macroLang = \case
  Hs.DeclTypSyn               x -> translateDeclTypSyn            currentBase x
  Hs.DeclData                 x -> translateDeclData              currentBase x
  Hs.DeclEmpty                x -> translateDeclEmpty                         x
  Hs.DeclNewtype              x -> translateNewtype               currentBase x
  Hs.DeclDefineInstance       x -> translateDefineInstanceDecl    currentBase x
  Hs.DeclDeriveInstance       x -> translateDeriveInstance        currentBase x
  Hs.DeclMacroValue           x -> translateMacroValue' currentBase macroLang x
  Hs.DeclForeignImport        x -> translateForeignImportDecl                 x
  Hs.DeclForeignImportWrapper x -> translateForeignImportWrapper              x
  Hs.DeclForeignImportDynamic x -> translateForeignImportDynamic              x
  Hs.DeclFunction             x -> translateFunctionDecl          currentBase x
  Hs.DeclPatSyn               x -> translatePatSyn                currentBase x
  Hs.DeclCompletePragma       x -> translateCompletePragma                    x
  Hs.DeclVar                  x -> translateDeclVar                           x

translateDeclTypSyn :: BaseModuleName -> Hs.TypSyn -> SDecl
translateDeclTypSyn currentBase d = DTypSyn $ TypeSynonym {
      name    = d.name
    , typ     = translateType currentBase d.typ
    , origin  = d.origin
    , comment = d.comment
    }

translateDefineInstanceDecl :: BaseModuleName -> Hs.DefineInstance -> SDecl
translateDefineInstanceDecl currentBase defInst =
    case defInst.instanceDecl of
      Hs.InstanceStaticSize name i ->
        DInst $ translateStaticSizeInstance name i defInst.comment
      Hs.InstanceReadRaw struct i ->
        DInst $ translateReadRawInstance currentBase struct i defInst.comment
      Hs.InstanceWriteRaw struct i ->
        DInst $ translateWriteRawInstance currentBase struct i defInst.comment
      Hs.InstanceStorable struct i ->
        DInst $ translateStorableInstance currentBase struct i defInst.comment
      Hs.InstanceHasCField i ->
        DInst $ translateHasCFieldInstance currentBase i defInst.comment
      Hs.InstanceHasCBitfield i ->
        DInst $ translateHasCBitfieldInstance currentBase i defInst.comment
      Hs.InstanceHasField i ->
        DInst $ translateHasFieldInstance currentBase i defInst.comment
      Hs.InstanceHasFieldCompat i ->
        DInst $ translateHasFieldCompatInstance currentBase i defInst.comment
      Hs.InstanceHasFieldPtr i ->
        DInst $ translateHasFieldPtrInstance currentBase i defInst.comment
      Hs.InstanceHasFlam struct i ->
        DInst Instance{
            clss    = Inst.Flam_Offset
          , args    = [ translateType currentBase i.typ, TCon struct.name ]
          , super   = []
          , types   = []
          , comment = defInst.comment
          , decs    = [ ( bindgenGlobalTerm Flam_Offset_offset
                        , ELam (NameHint "_proxy") $
                            EIntegral (toInteger i.offset) Nothing)
                      ]
          }
      Hs.InstanceCEnum struct i ->
        DInst $
          translateCEnumInstance currentBase
            struct
            i.fieldType
            i.valueNames
            i.isSequential
            defInst.comment
      Hs.InstanceSequentialCEnum struct i ->
        DInst $
          translateSequentialCEnum struct i.minName i.maxName defInst.comment
      Hs.InstanceCEnumShow struct ->
        DInst $ translateCEnumInstanceShow struct defInst.comment
      Hs.InstanceCEnumRead struct ->
        DInst $ translateCEnumInstanceRead struct defInst.comment
      Hs.InstanceWrappedShow struct ->
        DInst $ translateWrappedInstanceShow currentBase struct defInst.comment
      Hs.InstanceWrappedRead struct ->
        DInst $ translateWrappedInstanceRead struct defInst.comment
      Hs.InstanceToFunPtr inst ->
        DInst Instance{
            clss    = Inst.ToFunPtr
          , args    = [translateType currentBase inst.typ]
          , super   = []
          , types   = []
          , comment = defInst.comment
          , decs    = [ ( bindgenGlobalTerm ToFunPtr_toFunPtr
                        , EFree $ Hs.InternalName inst.body
                        )
                      ]
          }
      Hs.InstanceFromFunPtr inst ->
        DInst Instance{
            clss    = Inst.FromFunPtr
          , args    = [translateType currentBase inst.typ]
          , super   = []
          , types   = []
          , comment = defInst.comment
          , decs    = [ ( bindgenGlobalTerm FromFunPtr_fromFunPtr
                        , EFree $ Hs.InternalName inst.body
                        )
                      ]
          }

translateDeclData :: BaseModuleName -> Hs.Struct -> SDecl
translateDeclData currentBase struct = DRecord Record{
      typ     = struct.name
    , con     = struct.constr
    , deriv   = []
    , comment = struct.comment
    , origin  = case struct.origin of
                  Just origin -> origin
                  Nothing     -> panicPure "Missing structOrigin"
    , fields  = [
          Field{
              name    = f.name
            , typ     = translateType currentBase f.typ
            , origin  = f.origin
            , comment = f.comment
            }
        | f <- struct.fields
        ]
    }

translateDeclEmpty :: Hs.EmptyData -> SDecl
translateDeclEmpty d = DEmptyData EmptyData{
      name    = d.name
    , origin  = d.origin
    , comment = d.comment
    }

translateNewtype :: BaseModuleName -> Hs.Newtype -> SDecl
translateNewtype currentBase n = DNewtype Newtype{
      name    = n.name
    , con     = n.constr
    , origin  = n.origin
    , deriv   = []
    , comment = n.comment
    , field   = Field {
          name    = n.field.name
        , typ     = translateType currentBase n.field.typ
        , origin  = n.field.origin
        , comment = n.field.comment
        }
    }

translateDeriveInstance :: BaseModuleName -> Hs.DeriveInstance -> SDecl
translateDeriveInstance currentBase deriv = DDerivingInstance DerivingInstance {
      strategy = fmap (translateType currentBase) deriv.strategy
    , typ      = TApp (TClass deriv.clss) (TCon deriv.name)
    , comment  = deriv.comment
    }

translateMacroValue' ::
     Macro.HasTypes l
  => BaseModuleName
  -> Macro.Lang l
  -> Hs.MacroBinding l
  -> SDecl
translateMacroValue' currentBase macroLang macro =
  DBinding $ case macro.value of
    Hs.MacroValueTranslated value ->
      withCLiteralComment $
      macroLang.translateValue
        macro.name
        (fmap macroIdToExpr value.body)
        macro.comment
    Hs.MacroValueRaw raw ->
      rawMacroBinding macro.name raw macro.comment
  where
    -- | The expression that refers to another macro
    --
    -- The rule is the one of 'translateType'. A macro of the base module being
    -- generated is in scope unqualified ('EFree'). A macro of another base
    -- module prints qualified ('ERef' with 'RefLocal').
    --
    -- Issue #423 would add @'ERef' ('RefExt' extRef)@, for a variable that an
    -- external binding replaces.
    macroIdToExpr :: Id Final -> ClosedExpr
    macroIdToExpr declIdPair
        | ident.baseModule /= currentBase
        = ERef (RefLocal ident)
        | otherwise
        = EFree $ Hs.ExportedName $ Hs.assertNs (Proxy @Hs.NsVar) ident.name
      where
        ident :: Hs.Identifier
        ident = declIdPair.hsIdent

-- | Augment a macro binding's Haddock comment with the C literal representation
-- when the binding body is a character or string literal.
withCLiteralComment :: Binding -> Binding
withCLiteralComment binding =
    case cLiteralText binding.body of
      Nothing  -> binding
      Just lit -> binding
        & #comment .~ Just ((fromMaybe mempty binding.comment) & #literal .~ Just lit)

cLiteralText :: ClosedExpr -> Maybe Text
cLiteralText = \case
    ECChar c    -> Just $ Text.pack $ show (Data.Char.chr (fromIntegral c))
    ECString bs -> Just $ Text.pack $ show (map (Data.Char.chr . fromIntegral) (BS.unpack bs))
    _           -> Nothing

translateForeignImportDecl :: Hs.ForeignImportDecl -> SDecl
translateForeignImportDecl importDecl = DForeignImport ForeignImport{
      parameters = map translateFFIParam importDecl.parameters
    , result     = Result (translateFFIResType importDecl.result) Nothing
      -- The rest of the fields are copied over as-is
    , name       = importDecl.name
    , origName   = importDecl.origName
    , callConv   = importDecl.callConv
    , origin     = importDecl.origin
    , comment    = importDecl.comment
    , safety     = importDecl.safety
    }

translateFFIParam :: Hs.FunctionParameter Hs.FFIType -> Parameter
translateFFIParam param = Parameter {
      typ     = translateFFIType param.typ
    , comment = param.comment
    }

translateForeignImportWrapper :: Hs.ForeignImportWrapper -> SDecl
translateForeignImportWrapper importWrapper = DForeignImport ForeignImport{
      parameters = [
            Parameter {
                typ = translateFFIFunType importWrapper.funType
              , comment = Nothing
              }
          ]
    , result     = flip Result Nothing $
          tBindgenGlobal IO_type `TApp`
          (tBindgenGlobal Foreign_FunPtr_type `TApp`
          translateFFIFunType importWrapper.funType)
    , name       = Hs.InternalName importWrapper.name
    , origName   = C.DeclName "wrapper" C.NameKindOrdinary
    , callConv   = CallConvGhcCCall ImportAsValue
    , origin     = importWrapper.origin
    , comment    = importWrapper.comment
    , safety     = Safe
    }

translateForeignImportDynamic :: Hs.ForeignImportDynamic -> SDecl
translateForeignImportDynamic importDyn = DForeignImport ForeignImport{
      parameters = [
            Parameter {
                typ =
                    tBindgenGlobal Foreign_FunPtr_type `TApp`
                    translateFFIFunType importDyn.funType
              , comment = Nothing
              }
          ]
    , result     = Result (translateFFIFunType importDyn.funType) Nothing
    , name       = Hs.InternalName importDyn.name
    , origName   = C.DeclName "dynamic" C.NameKindOrdinary
    , callConv   = CallConvGhcCCall ImportAsValue
    , origin     = importDyn.origin
    , comment    = importDyn.comment
    , safety     = Safe
    }

translateFunctionDecl :: BaseModuleName -> Hs.FunctionDecl -> SDecl
translateFunctionDecl currentBase functionDecl = DBinding Binding{
      parameters = map (translateFunctionParam currentBase) functionDecl.parameters
    , result     = Result (translateType currentBase functionDecl.result) Nothing
      -- The other fields are copied as-is
    , name       = functionDecl.name
    , body       = functionDecl.body
    , pragmas    = functionDecl.pragmas
    , comment    = functionDecl.comment
    }

translateFunctionParam :: BaseModuleName -> Hs.FunctionParameter Hs.Type -> Parameter
translateFunctionParam currentBase param = Parameter {
      typ     = translateType currentBase param.typ
    , comment = param.comment
    }

translatePatSyn :: BaseModuleName -> Hs.PatSyn -> SDecl
translatePatSyn currentBase patSyn = DPatternSynonym PatternSynonym{
      typ     = translateType currentBase patSyn.typ
    , rhs     =
      case patSyn.constr of
        Just c -> PEApps c [PELit patSyn.value]
        Nothing -> PELit patSyn.value
      -- The other fields are copied as-is
    , name    = patSyn.name
    , origin  = patSyn.origin
    , comment = patSyn.comment
    }

translateCompletePragma :: Hs.CompletePragma -> SDecl
translateCompletePragma = DCompletePragma

{-------------------------------------------------------------------------------
  Types
-------------------------------------------------------------------------------}

translateHsPrimType :: Hs.PrimType -> SType ctx
translateHsPrimType = \case
    Hs.PrimVoid    -> tBindgenGlobal Void_type
    Hs.PrimUnit    -> TUnit
    Hs.PrimInt     -> tBindgenGlobal Int_type
    Hs.PrimCChar   -> tBindgenGlobal CChar_type
    Hs.PrimCSChar  -> tBindgenGlobal CSChar_type
    Hs.PrimCUChar  -> tBindgenGlobal CUChar_type
    Hs.PrimCShort  -> tBindgenGlobal CShort_type
    Hs.PrimCUShort -> tBindgenGlobal CUShort_type
    Hs.PrimCInt    -> tBindgenGlobal CInt_type
    Hs.PrimCUInt   -> tBindgenGlobal CUInt_type
    Hs.PrimCLong   -> tBindgenGlobal CLong_type
    Hs.PrimCULong  -> tBindgenGlobal CULong_type
    Hs.PrimCLLong  -> tBindgenGlobal CLLong_type
    Hs.PrimCULLong -> tBindgenGlobal CULLong_type
    Hs.PrimCBool   -> tBindgenGlobal CBool_type
    Hs.PrimCFloat  -> tBindgenGlobal CFloat_type
    Hs.PrimCDouble -> tBindgenGlobal CDouble_type

-- | Translate a type for a module of the given base module
--
-- Every module of a base module sees the types of that base module without
-- qualification: the types module defines them, and the other modules import
-- the types module whole. So a type of the same base module becomes a bare
-- 'TCon'. A type of another base module becomes a 'TRef' that holds its
-- identifier ('RefLocal'). It prints qualified with that base module's types
-- module ('refModule'), and the module that uses it imports that module.
translateType :: BaseModuleName -> Hs.Type -> ClosedType
translateType currentBase = translateType' (Just currentBase)

-- | Like 'translateType', but renders every type reference as a bare name,
-- whatever module defines it
--
-- Use it for text that is never compiled, such as a type signature in a
-- Haddock comment.
translateTypeLocal :: Hs.Type -> ClosedType
translateTypeLocal = translateType' Nothing

translateType' :: Maybe BaseModuleName -> Hs.Type -> ClosedType
translateType' mCurrentBase = go
  where
    go :: Hs.Type -> ClosedType
    go = \case
      Hs.PrimType t           -> translateHsPrimType t
      Hs.TypRef r              -> ref (Hs.typeRefIdent r)
      Hs.ConstArray n t        -> tBindgenGlobal ConstantArray_type `TApp` TLit n `TApp` go t
      Hs.IncompleteArray t     -> tBindgenGlobal IncompleteArray_type `TApp` go t
      Hs.PtrArrayElem t        -> tBindgenGlobal Foreign_Ptr_type `TApp` (tBindgenGlobal IsArray_Elem `TApp` go t)
      Hs.PtrConstArrayElem t   -> tBindgenGlobal PtrConst_type `TApp` (tBindgenGlobal IsArray_Elem `TApp` go t)
      Hs.Ptr t                 -> TApp (tBindgenGlobal Foreign_Ptr_type) (go t)
      Hs.FunPtr t              -> TApp (tBindgenGlobal Foreign_FunPtr_type) (go t)
      Hs.PtrConst t            -> TApp (tBindgenGlobal PtrConst_type) (go t)
      Hs.IO t                  -> TApp (tBindgenGlobal IO_type) (go t)
      Hs.Fun a b               -> TFun (go a) (go b)
      Hs.ExtBinding r _c _hs   -> TRef (RefExt r)
      Hs.ByteArray             -> tBindgenGlobal ByteArray_type
      Hs.SizedByteArray n m    -> tBindgenGlobal SizedByteArray_type `TApp` TLit n `TApp` TLit m
      Hs.Block t               -> tBindgenGlobal Block_type `TApp` go t
      Hs.ComplexType t         -> TApp (tBindgenGlobal Complex_type) (go (Hs.PrimType t))
      Hs.StrLit s              -> TStrLit s
      Hs.WithFlam x aux        ->
        TApp (TApp (tBindgenGlobal Flam_WithFlam_type) (go x)) (ref aux)
      Hs.EquivStorable t       -> TApp (tBindgenGlobal EquivStorable_type) (go t)
      Hs.IsStructViaReadRaw t  -> TApp (tBindgenGlobal IsStructViaReadRaw_type) (go t)

    ref :: Hs.Identifier -> ClosedType
    ref ident
      | Just currentBase <- mCurrentBase
      , ident.baseModule /= currentBase = TRef (RefLocal ident)
      | otherwise = TCon (Hs.assertNs (Proxy @Hs.NsTypeConstr) ident.name)

{-------------------------------------------------------------------------------
  FFI types
-------------------------------------------------------------------------------}

translateFFIFunType :: Hs.FFIFunType -> ClosedType
translateFFIFunType ty =
    foldr (TFun . translateFFIType) (translateFFIResType ty.res) ty.args

translateFFIResType :: Hs.FFIResType -> ClosedType
translateFFIResType = \case
    Hs.FFIResUnit -> TUnit
    Hs.FFIResIOUnit -> TApp (tBindgenGlobal IO_type) TUnit
    Hs.FFIResIO ty -> TApp (tBindgenGlobal IO_type) (translateFFIType ty)
    Hs.FFIRes ty -> translateFFIType ty

translateFFIType :: Hs.FFIType -> ClosedType
translateFFIType = \case
    Hs.FFIExternal r -> TRef (RefExt r)
    Hs.FFIPtrVoid -> TApp (tBindgenGlobal Foreign_Ptr_type) (tBindgenGlobal Void_type)
    Hs.FFIFunPtrVoid -> TApp (tBindgenGlobal Foreign_FunPtr_type) (tBindgenGlobal Void_type)
    Hs.FFIPrimUnit -> TUnit
    Hs.FFIPrimCChar -> tBindgenGlobal CChar_type
    Hs.FFIPrimCSChar -> tBindgenGlobal CSChar_type
    Hs.FFIPrimCUChar -> tBindgenGlobal CUChar_type
    Hs.FFIPrimCShort -> tBindgenGlobal CShort_type
    Hs.FFIPrimCUShort -> tBindgenGlobal CUShort_type
    Hs.FFIPrimCInt -> tBindgenGlobal CInt_type
    Hs.FFIPrimCUInt -> tBindgenGlobal CUInt_type
    Hs.FFIPrimCLong -> tBindgenGlobal CLong_type
    Hs.FFIPrimCULong -> tBindgenGlobal CULong_type
    Hs.FFIPrimCLLong -> tBindgenGlobal CLLong_type
    Hs.FFIPrimCULLong -> tBindgenGlobal CULLong_type
    Hs.FFIPrimCBool -> tBindgenGlobal CBool_type
    Hs.FFIPrimCFloat -> tBindgenGlobal CFloat_type
    Hs.FFIPrimCDouble  -> tBindgenGlobal CDouble_type

{-------------------------------------------------------------------------------
  @StaticSize@, @ReadRaw@, @WriteRaw@
-------------------------------------------------------------------------------}

translateStaticSizeInstance ::
     Hs.Name Hs.NsTypeConstr
  -> Hs.StaticSizeInstance
  -> Maybe HsDoc.Comment
  -> Instance
translateStaticSizeInstance name inst mbComment = Instance{
      clss    = Inst.StaticSize
    , args    = [TCon name]
    , super   = []
    , types   = []
    , comment = mbComment
    , decs    = [
          (bindgenGlobalTerm StaticSize_staticSizeOf    , EUnusedLam $ eInt inst.staticSizeOf)
        , (bindgenGlobalTerm StaticSize_staticAlignment , EUnusedLam $ eInt inst.staticAlignment)
        ]
    }

translateReadRawInstance ::
     BaseModuleName
  -> Hs.Struct
  -> Hs.ReadRawInstance
  -> Maybe HsDoc.Comment
  -> Instance
translateReadRawInstance currentBase struct inst mbComment = Instance{
      clss    = Inst.ReadRaw
    , args    = [TCon struct.name]
    , super   = []
    , types   = []
    , comment = mbComment
    , decs    = [(bindgenGlobalTerm ReadRaw_readRaw, readRaw)]
    }
  where
    readRaw = lambda (idiom structCon (translateReadRawCField currentBase)) inst.readRaw

translateWriteRawInstance ::
     BaseModuleName
  -> Hs.Struct
  -> Hs.WriteRawInstance
  -> Maybe HsDoc.Comment
  -> Instance
translateWriteRawInstance currentBase struct inst mbComment = Instance{
      clss    = Inst.WriteRaw
    , args    = [TCon struct.name]
    , super   = []
    , types   = []
    , comment = mbComment
    , decs    = [(bindgenGlobalTerm WriteRaw_writeRaw, writeRaw)]
    }
  where
    writeRaw =
      lambda
        (lambda (translateElimStruct (doAll (translateWriteRawCField currentBase))))
        inst.writeRaw

translateReadRawCField :: BaseModuleName -> Hs.ReadRawCField ctx -> SExpr ctx
translateReadRawCField currentBase = \case
    Hs.ReadRawCField field ptr ->
      appMany HasCField_readRaw [
          eBindgenGlobal Proxy_constructor `ETypeApp` translateType currentBase field
        , EBound ptr
        ]
    Hs.ReadRawCBitfield field ptr ->
      appMany HasCBitfield_peek [
          eBindgenGlobal Proxy_constructor `ETypeApp` translateType currentBase field
        , EBound ptr
        ]
    Hs.ReadRawByteOff ptr i ->
      appMany ReadRaw_readRawByteOff [EBound ptr, eInt i]

translateWriteRawCField :: BaseModuleName -> Hs.WriteRawCField ctx -> SExpr ctx
translateWriteRawCField currentBase = \case
    Hs.WriteRawCField field ptr x ->
      appMany HasCField_writeRaw [
          eBindgenGlobal Proxy_constructor `ETypeApp` translateType currentBase field
        , EBound ptr
        , EBound x
        ]
    Hs.WriteRawCBitfield field ptr x ->
      appMany HasCBitfield_poke [
          eBindgenGlobal Proxy_constructor `ETypeApp` translateType currentBase field
        , EBound ptr
        , EBound x
        ]
    Hs.WriteRawByteOff ptr i x ->
      appMany WriteRaw_writeRawByteOff [EBound ptr, eInt i, EBound x]

{-------------------------------------------------------------------------------
  'Storable'
-------------------------------------------------------------------------------}

translateStorableInstance ::
     BaseModuleName
  -> Hs.Struct
  -> Hs.StorableInstance
  -> Maybe HsDoc.Comment
  -> Instance
translateStorableInstance currentBase struct inst mbComment = Instance{
      clss    = Inst.Storable
    , args    = [TCon struct.name]
    , super   = []
    , types   = []
    , comment = mbComment
    , decs    = map (first bindgenGlobalTerm) [
          (Storable_sizeOf    , EUnusedLam $ eInt inst.sizeOf)
        , (Storable_alignment , EUnusedLam $ eInt inst.alignment)
        , (Storable_peek      , peek)
        , (Storable_poke      , poke)
        ]
    }
  where
    peek = lambda (idiom structCon (translatePeekCField currentBase)) inst.peek
    poke = lambda (lambda (translateElimStruct (doAll (translatePokeCField currentBase)))) inst.poke

translatePeekCField :: BaseModuleName -> Hs.PeekCField ctx -> SExpr ctx
translatePeekCField currentBase (Hs.PeekCField field ptr) =
    appMany HasCField_peek [
        eBindgenGlobal Proxy_constructor `ETypeApp` translateType currentBase field
      , EBound ptr
      ]
translatePeekCField currentBase (Hs.PeekCBitfield field ptr) =
    appMany HasCBitfield_peek [
        eBindgenGlobal Proxy_constructor `ETypeApp` translateType currentBase field
      , EBound ptr
      ]
translatePeekCField _currentBase (Hs.PeekByteOff ptr i) =
    appMany Storable_peekByteOff [EBound ptr, eInt i]

translatePokeCField :: BaseModuleName -> Hs.PokeCField ctx -> SExpr ctx
translatePokeCField currentBase (Hs.PokeCField field ptr x) =
    appMany HasCField_poke [
        eBindgenGlobal Proxy_constructor `ETypeApp` translateType currentBase field
      , EBound ptr
      , EBound x
      ]
translatePokeCField currentBase (Hs.PokeCBitfield field ptr x) =
    appMany HasCBitfield_poke [
        eBindgenGlobal Proxy_constructor `ETypeApp` translateType currentBase field
      , EBound ptr
      , EBound x
      ]
translatePokeCField _currentBase (Hs.PokeByteOff ptr i x) =
    appMany Storable_pokeByteOff [EBound ptr, eInt i, EBound x]

{-------------------------------------------------------------------------------
  'HasCField'
-------------------------------------------------------------------------------}

translateHasCFieldInstance ::
     BaseModuleName
  -> Hs.HasCFieldInstance
  -> Maybe HsDoc.Comment
  -> Instance
translateHasCFieldInstance currentBase inst mbComment = Instance {
      clss    = Inst.HasCField
    , args    = [parent, fieldLit]
    , super   = []
    , comment = mbComment
    , types   = [ ( bindgenGlobalType HasCField_CFieldType
                  , [parent, fieldLit], fieldType)
                ]
    , decs    = [ ( bindgenGlobalTerm HasCField_offset#
                  , EUnusedLam $ EUnusedLam $ EIntegral o Nothing
                  )
                ]
    }
  where
    parent    = translateType currentBase inst.parentType
    fieldLit  = translateType currentBase $ Hs.StrLit $ Hs.nameToStr inst.fieldName
    fieldType = translateType currentBase inst.cFieldType
    o         = fromIntegral inst.fieldOffset

{-------------------------------------------------------------------------------
  'HasCBitfield'
-------------------------------------------------------------------------------}

translateHasCBitfieldInstance ::
     BaseModuleName
  -> Hs.HasCBitfieldInstance
  -> Maybe HsDoc.Comment
  -> Instance
translateHasCBitfieldInstance currentBase inst mbComment = Instance{
      clss    = Inst.HasCBitfield
    , args    = [parent, fieldLit]
    , super   = []
    , comment = mbComment
    , types   = [ (bindgenGlobalType HasCBitfield_CBitfieldType
                  , [parent, fieldLit], fieldType
                  )
                ]
    , decs    = [ ( bindgenGlobalTerm HasCBitfield_bitfieldOffset#
                  , EUnusedLam $ EUnusedLam $ EIntegral o Nothing
                  )
                , ( bindgenGlobalTerm HasCBitfield_bitfieldWidth#
                  , EUnusedLam $ EUnusedLam $ EIntegral w Nothing
                  )
                ]
    }
  where
    parent    = translateType currentBase inst.parentType
    fieldLit  = translateType currentBase $ Hs.StrLit $ Hs.nameToStr inst.fieldName
    fieldType = translateType currentBase inst.cBitfieldType
    o         = fromIntegral inst.bitOffset
    w         = fromIntegral inst.bitWidth

{-------------------------------------------------------------------------------
  'GHC.Records.HasField'
-------------------------------------------------------------------------------}

translateHasFieldInstance ::
     BaseModuleName
  -> Hs.HasFieldInstance
  -> Maybe HsDoc.Comment
  -> Instance
translateHasFieldInstance currentBase inst mbComment = Instance{
      clss   = Inst.HasField
    , args    = [fieldLit, parent, tyTypeVar]
    , types   = []
    , comment = mbComment
    , super   = [ TApp (TApp TEq tyTypeVar) field ]
    , decs    = [ ( bindgenGlobalTerm HasField_getField
                  , exprGetter
                  )
                ]
    }
  where
    parent    = translateType currentBase inst.parentType
    field     = translateType currentBase inst.fieldType
    fieldLit  = translateType currentBase $ Hs.StrLit $ Hs.nameToStr inst.fieldName

    -- This is not actually a free type variable.
    tyTypeVar = TFree $ Hs.UnsafeName "ty"

    exprGetter :: SExpr Z
    exprGetter = case inst.impl of
      Hs.HasFieldImplUnion -> eBindgenGlobal ByteArray_getUnionPayload
      Hs.HasFieldImplUnionBits {bitOffset, bitWidth} ->
                 eBindgenGlobal ByteArray_getUnionPayloadBits
          `EApp` EIntegral (fromIntegral bitOffset) Nothing
          `EApp` EIntegral (fromIntegral bitWidth) Nothing
      Hs.HasFieldImplIndirect {nameTopToAnon, nameAnonToTarget} ->
        let strLitTopToAnon    = translateType currentBase (Hs.StrLit (Hs.nameToStr nameTopToAnon))
            strLitAnonToTarget = translateType currentBase (Hs.StrLit (Hs.nameToStr nameAnonToTarget)) in
        ELam (NameHint "x") $
          EApp (eBindgenGlobal HasField_getField `ETypeApp` strLitAnonToTarget)
               (eBindgenGlobal HasField_getField `ETypeApp` strLitTopToAnon `EApp` EBound IZ)

{-------------------------------------------------------------------------------
  'GHC.Records.Compat.HasField'
-------------------------------------------------------------------------------}

translateHasFieldCompatInstance ::
     BaseModuleName
  -> Hs.HasFieldCompatInstance
  -> Maybe HsDoc.Comment
  -> Instance
translateHasFieldCompatInstance currentBase inst mbComment = Instance{
      clss   = Inst.HasFieldCompat
    , args    = [fieldLit, parent, tyTypeVar]
    , types   = []
    , comment = mbComment
    , super   = [ TApp (TApp TEq tyTypeVar) field ]
    , decs    = [ ( bindgenGlobalTerm HasFieldCompat_hasField
                  , ELam (NameHint "x") $ appManyExpr (EBoxedTup $ Plus2 0) [
                        exprSetter
                      , exprGetter
                      ]
                  )
                ]
    }
  where
    parent    = translateType currentBase inst.parentType
    field     = translateType currentBase inst.fieldType
    fieldLit  = translateType currentBase $ Hs.StrLit $ Hs.nameToStr inst.fieldName

    -- TODO <https://github.com/well-typed/hs-bindgen/issues/1287>
    -- This is not actually a free type variable.
    tyTypeVar = TFree $ Hs.UnsafeName "ty"

    exprGetter :: SExpr (S Z)
    exprGetter = eBindgenGlobal HasField_getField `ETypeApp` fieldLit `EApp` EBound IZ

    -- For the setter we use total record construction. The advantage with
    -- record fields is that they can be used in any order regardless of the
    -- order in which the fields were defined the datatype. This leads to a
    -- simpler implementation compared to non-record construction. However,
    -- because we use record fields we need total record construction instead of
    -- a partial record update because the latter can cause warnings about
    -- ambiguous field names. The implementation cost for record construction
    -- compared to record update is low.
    exprSetter :: SExpr (S Z)
    exprSetter =
        case inst.impl of
          Hs.HasFieldCompatImplRecord {constr, otherFields} ->
            ELam (NameHint "y") $
              ERecCon constr $ concat [
                  [ FBind (Hs.nameToStr inst.fieldName) (EBound IZ) ]
                , map mkFBindIdentity otherFields
                ]
          Hs.HasFieldCompatImplUnion ->
              ELam (NameHint "y")
                (      eBindgenGlobal ByteArray_setUnionPayload
                `EApp` (EBound IZ)
                `EApp` (EBound (IS IZ))
                )
          Hs.HasFieldCompatImplUnionBits {bitOffset, bitWidth} ->
            ELam (NameHint "y")
              (      eBindgenGlobal ByteArray_setUnionPayloadBits
              `EApp` EIntegral (fromIntegral bitOffset) Nothing
              `EApp` EIntegral (fromIntegral bitWidth) Nothing
              `EApp` (EBound IZ)
              `EApp` (EBound (IS IZ))
              )
          Hs.HasFieldCompatImplIndirect {nameTopToAnon, nameAnonToTarget} ->
            let strLitTopToAnon = translateType currentBase (Hs.StrLit (Hs.nameToStr nameTopToAnon))
                strLitAnonToTarget = translateType currentBase (Hs.StrLit (Hs.nameToStr nameAnonToTarget)) in
            ELam (NameHint "y")
              (
                     (          eBindgenGlobal HasFieldCompat_modifyField
                     `ETypeApp` strLitTopToAnon
                     )
              `EApp` (EBound (IS IZ))
              `EApp` (ELam (NameHint "z")
                        (
                                   eBindgenGlobal HasFieldCompat_setField
                        `ETypeApp` strLitAnonToTarget
                        `EApp`     EBound IZ
                        `EApp`     EBound (IS IZ)
                        )
                      )
              )
      where
        -- An 'FBind' that leaves the original field unchanged
        mkFBindIdentity :: Hs.Name Hs.NsVar -> FBind (S (S n))
        mkFBindIdentity fieldName = FBind (Hs.nameToStr fieldName) $
                      eBindgenGlobal HasField_getField
            `ETypeApp` (translateType currentBase (Hs.StrLit (Hs.nameToStr fieldName)))
            `EApp`      EBound (IS IZ)

{-------------------------------------------------------------------------------
  'GHC.Records.HasField' for the pointer manipulation API
-------------------------------------------------------------------------------}

translateHasFieldPtrInstance ::
     BaseModuleName
  -> Hs.HasFieldPtrInstance
  -> Maybe HsDoc.Comment
  -> Instance
translateHasFieldPtrInstance currentBase inst mbComment = Instance{
      clss   = Inst.HasField
    , args    = [fieldLit, parentPtr, tyPtr]
    , types   = []
    , comment = mbComment
    , super   = [ TApp (TApp TEq tyTypeVar) field ]
    , decs    = [ ( bindgenGlobalTerm HasField_getField
                  , eBindgenGlobal ptrToFieldGlobal `EApp`
                      (eBindgenGlobal Proxy_constructor `ETypeApp` fieldLit)
                  )
                ]
    }
  where
    (ptrToFieldGlobal, tyPtr) =
      case inst.deriveVia of
        Hs.ViaHasCField -> (
            HasCField_fromPtr
          , tBindgenGlobal Foreign_Ptr_type `TApp` tyTypeVar
          )
        Hs.ViaHasCBitfield -> (
            HasCBitfield_toPtr
          , tBindgenGlobal HasCBitfield_BitfieldPtr_type `TApp` tyTypeVar
          )

    parent    = translateType currentBase inst.parentType
    parentPtr = tBindgenGlobal Foreign_Ptr_type `TApp` parent
    field     = translateType currentBase inst.fieldType
    fieldLit  = translateType currentBase $ Hs.StrLit $ Hs.nameToStr inst.fieldName

    -- TODO <https://github.com/well-typed/hs-bindgen/issues/1287>
    -- This is not actually a free type variable.
    tyTypeVar = TFree $ Hs.UnsafeName "ty"

{-------------------------------------------------------------------------------
  Variables
-------------------------------------------------------------------------------}

translateDeclVar :: Hs.Var -> SDecl
translateDeclVar var = DBinding Binding{
      name      = var.name
    , parameters= []
    , result    = Result var.typ Nothing
    , body      = var.expr
    , pragmas   = var.pragmas
    , comment   = var.comment
    }

{-------------------------------------------------------------------------------
  Enums
-------------------------------------------------------------------------------}

translateCEnumInstance ::
     BaseModuleName
  -> Hs.Struct
  -> Hs.Type
  -> Map Integer (NonEmpty String)
  -> Bool
  -> Maybe HsDoc.Comment
  -> Instance
translateCEnumInstance currentBase struct fTyp vMap isSequential mbComment = Instance {
      clss    = Inst.CEnum
    , args    = [tcon]
    , super   = []
    , types   = [(bindgenGlobalType CEnumZ_type, [tcon], translateType currentBase fTyp)]
    , comment = mbComment
    , decs    = map (first bindgenGlobalTerm) [
          (CEnum_toCEnum            , ECon struct.constr)
        , (CEnum_fromCEnum          , unwrapEnumE currentBase struct)
        , (CEnum_declaredValues     , EUnusedLam declaredValuesE)
        , (CEnum_showsUndeclared    , EApp (eBindgenGlobal CEnum_showsWrappedUndeclared) dconStrE)
        , (CEnum_readPrecUndeclared , EApp (eBindgenGlobal CEnum_readPrecWrappedUndeclared) dconStrE)
        ] ++ seqDecs
    }
  where
    tcon :: ClosedType
    tcon = TCon struct.name

    dconStrE :: SExpr ctx
    dconStrE = enumConstrStrE struct

    declaredValuesE :: SExpr ctx
    declaredValuesE = EApp (eBindgenGlobal CEnum_declaredValuesFromList) $ EList [
        appManyExpr (EBoxedTup $ Plus2 0) [
            EIntegral v Nothing
          , if null names
              then EApp (eBindgenGlobal NonEmpty_singleton) (EString name)
              else
                EInfix
                  InfixNonEmpty_constructor
                  (EString name)
                  (EList (EString <$> names))
          ]
      | (v, name :| names) <- Map.toList vMap
      ]

    seqDecs :: [(Global LvlTerm, ClosedExpr)]
    seqDecs
      | isSequential = [
            (bindgenGlobalTerm CEnum_isDeclared, eBindgenGlobal CEnum_seqIsDeclared)
          , (bindgenGlobalTerm CEnum_mkDeclared, eBindgenGlobal CEnum_seqMkDeclared)
          ]
      | otherwise = []

translateSequentialCEnum ::
     Hs.Struct
  -> Hs.Name Hs.NsConstr
  -> Hs.Name Hs.NsConstr
  -> Maybe HsDoc.Comment
  -> Instance
translateSequentialCEnum struct nameMin nameMax mbComment = Instance {
      clss    = Inst.SequentialCEnum
    , args    = [tcon]
    , super   = []
    , types   = []
    , comment = mbComment
    , decs    = [
          (bindgenGlobalTerm SequentialCEnum_minDeclaredValue, ECon nameMin)
        , (bindgenGlobalTerm SequentialCEnum_maxDeclaredValue, ECon nameMax)
        ]
    }
  where
    tcon :: ClosedType
    tcon = TCon struct.name

-- | The name of the constructor of the newtype of an enum, as a string
enumConstrStrE :: Hs.Struct -> SExpr ctx
enumConstrStrE struct = EString $ Hs.nameToStr struct.constr

-- | The accessor of the field of the newtype of an enum
unwrapEnumE :: BaseModuleName -> Hs.Struct -> ClosedExpr
unwrapEnumE currentBase struct =
    eBindgenGlobal HasField_getField
      `ETypeApp` translateType currentBase (Hs.StrLit $ Hs.nameToStr fname)
  where
    fname :: Hs.Name Hs.NsVar
    fname = case struct.fields of
        (f : _) -> f.name
        []      -> panicPure "unwrapEnumE: empty fields"

translateWrappedInstanceShow ::
     BaseModuleName
  -> Hs.Struct
  -> Maybe HsDoc.Comment
  -> Instance
translateWrappedInstanceShow currentBase struct mbComment = Instance {
      clss    = Inst.Show
    , args    = [TCon struct.name]
    , super   = []
    , types   = []
    , comment = mbComment
    , decs    = [
          ( bindgenGlobalTerm Show_showsPrec
          , appManyExpr (eBindgenGlobal CEnum_showsWrapped) [
                enumConstrStrE struct
              , unwrapEnumE currentBase struct
              ]
          )
        ]
    }

translateWrappedInstanceRead ::
     Hs.Struct
  -> Maybe HsDoc.Comment
  -> Instance
translateWrappedInstanceRead struct mbComment = Instance {
      clss    = Inst.Read
    , args    = [TCon struct.name]
    , super   = []
    , types   = []
    , comment = mbComment
    , decs    = (bindgenGlobalTerm Read_readPrec, readPrecE)
        : map (bimap bindgenGlobalTerm eBindgenGlobal) [
              (Read_readList     , Read_readListDefault)
            , (Read_readListPrec , Read_readListPrecDefault)
            ]
    }
  where
    readPrecE :: ClosedExpr
    readPrecE = appManyExpr (eBindgenGlobal CEnum_readPrecWrapped) [
          enumConstrStrE struct
        , ECon struct.constr
        ]

translateCEnumInstanceShow ::
     Hs.Struct
  -> Maybe HsDoc.Comment
  -> Instance
translateCEnumInstanceShow struct mbComment = Instance {
      clss    = Inst.Show
    , args    = [tcon]
    , super   = []
    , types   = []
    , comment = mbComment
    , decs    = [(bindgenGlobalTerm Show_showsPrec, eBindgenGlobal CEnum_showsCEnum)]
    }
  where
    tcon :: ClosedType
    tcon = TCon struct.name

translateCEnumInstanceRead ::
     Hs.Struct
  -> Maybe HsDoc.Comment
  -> Instance
translateCEnumInstanceRead struct mbComment = Instance {
      clss    = Inst.Read
    , args    = [tcon]
    , super   = []
    , types   = []
    , comment = mbComment
    , decs    = map (bimap bindgenGlobalTerm eBindgenGlobal) [
          (Read_readPrec     , CEnum_readPrecCEnum)
        , (Read_readList     , Read_readListDefault)
        , (Read_readListPrec , Read_readListPrecDefault)
        ]
    }
  where
    tcon :: ClosedType
    tcon = TCon struct.name
