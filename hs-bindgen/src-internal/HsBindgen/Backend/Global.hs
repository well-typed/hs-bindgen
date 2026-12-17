{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TemplateHaskellQuotes #-}

-- | Intended for unqualified import.
module HsBindgen.Backend.Global (
    -- * Global symbols
    Global(..)
  , GlobalCat(..)

  , globalCatNamespace

    -- ** Specific to @hs-bindgen@
  , BindgenGlobalType(..)
  , bindgenGlobalType
  , typeClassGlobal
  , BindgenGlobalTerm(..)
  , bindgenGlobalTerm
  , preludeNames
  ) where

import Data.ByteString qualified as BS
import Data.Text qualified as Text
import Language.Haskell.TH qualified as TH

import HsBindgen.Runtime.BitfieldPtr qualified as BitfieldPtr
import HsBindgen.Runtime.Block qualified as Block
import HsBindgen.Runtime.CEnum qualified as CEnum
import HsBindgen.Runtime.ConstantArray qualified as CA
import HsBindgen.Runtime.FLAM qualified as FLAM
import HsBindgen.Runtime.HasCBitfield qualified as HasCBitfield
import HsBindgen.Runtime.HasCField qualified as HasCField
import HsBindgen.Runtime.IncompleteArray qualified as IA
import HsBindgen.Runtime.IsArray qualified as IsA
import HsBindgen.Runtime.Macro qualified as Runtime.Macro
import HsBindgen.Runtime.Marshal qualified as Marshal
import HsBindgen.Runtime.PtrConst qualified as PtrConst
import HsBindgen.Runtime.Struct qualified as Struct
import HsBindgen.Runtime.Support qualified as BG
import HsBindgen.Runtime.Support.CompatHasField qualified as BG.CompatHasField
import HsBindgen.Runtime.Union qualified as Union

import HsBindgen.Backend.Level
import HsBindgen.Backend.Runtime (RuntimeModule)
import HsBindgen.Backend.Runtime qualified as Runtime
import HsBindgen.Instances qualified as Inst
import HsBindgen.Language.Haskell qualified as Hs

{-------------------------------------------------------------------------------
  Globals
-------------------------------------------------------------------------------}

-- | We distinguish between globals on the type (@Global LvlType@) and term
--   (@Global LvlTerm@) level.
data GlobalCat (lvl :: Level) where
  GVar :: GlobalCat LvlTerm
  GCon :: GlobalCat LvlTerm
  GTyp :: GlobalCat LvlType

deriving stock instance Eq   (GlobalCat lvl)
deriving stock instance Ord  (GlobalCat lvl)
deriving stock instance Show (GlobalCat lvl)

globalCatNamespace :: GlobalCat lvl -> Hs.Namespace
globalCatNamespace = \case
    GVar -> Hs.NsVar
    GCon -> Hs.NsConstr
    GTyp -> Hs.NsTypeConstr

-- | Global symbol
--
-- We use the 'Level' to distinguish between globals on the type and the term
-- level, see 'GlobalCat'.
--
-- The constructor name 'CustomGlobal' highlights that users can create custom
-- globals. However, we provide a predefined set of globals specific to
-- @hs-bindgen@ and the standard C expression language @c-expr-runtime@.
data Global (lvl :: Level) = CustomGlobal {
    name  :: TH.Name
  , cat   :: GlobalCat lvl
  , imprt :: Hs.Import
  }
  deriving stock (Eq, Ord, Show)

{-------------------------------------------------------------------------------
  Globals specific to @hs-bindgen@
-------------------------------------------------------------------------------}

-- | Import specific to @hs-bindgen@
--
-- Internal!
data BindgenImport =
    -- | Unqualified import from "Prelude"; see 'preludeNames'.
    IHaskellPrelude
    -- | Qualified import from a module in @hs-bindgen-runtime@; the module path
    --   and alias come from 'RN.RuntimeModule'.
  | IRuntime RuntimeModule
  deriving stock (Eq, Ord, Show)

bindgenToHsImport :: BindgenImport -> Hs.Import
bindgenToHsImport = \case
    IHaskellPrelude -> Hs.UnqualifiedImport "Prelude"
    IRuntime rm     -> Runtime.qualifiedImport rm

globalExpr :: (BindgenImport, GlobalCat LvlTerm, TH.Name) -> Global LvlTerm
globalExpr (i, c, n) = CustomGlobal n c (bindgenToHsImport i)

globalType :: (BindgenImport, TH.Name) -> Global LvlType
globalType (i, n) = CustomGlobal n GTyp (bindgenToHsImport i)

data BindgenGlobalType =
    -- Foreign function interface
    Foreign_Ptr_type
  | Foreign_FunPtr_type
  | IO_type

    -- Type equality
  | TypeEquality_type

      -- Arrays
  | ConstantArray_type
  | IncompleteArray_type
  | IsArray_Elem

    -- EquivStorable
  | EquivStorable_type

    -- Flexible array members
  | Flam_WithFlam_type

    -- HasCField
  | HasCField_CFieldType

    -- BitfieldPtr
  | HasCBitfield_BitfieldPtr_type

    -- HasCBitfield
  | HasCBitfield_CBitfieldType

    -- PtrConst
  | PtrConst_type

    -- C enumerations
  | CEnumZ_type

    -- Arrays
  | ByteArray_type
  | SizedByteArray_type
  | Block_type

    -- Structs
  | IsStructViaReadRaw_type

    -- Complex numbers
  | Complex_type

    -- C types
  | Void_type
  | Int_type
  | Bool_type
  | CChar_type
  | CSChar_type
  | CUChar_type
  | CShort_type
  | CUShort_type
  | CInt_type
  | CUInt_type
  | CLong_type
  | CULong_type
  | CLLong_type
  | CULLong_type
  | CBool_type
  | CFloat_type
  | CDouble_type
  | CPtrdiff_type

    -- ByteString
  | ByteString_type

    -- String
  | String_type

    -- Raw macros
  | Macro_Raw_type
  deriving stock (Bounded, Enum, Eq, Ord, Show)

data BindgenGlobalTerm =
    Applicative_pure
  | Applicative_seq
  | Monad_seq

    -- Function pointers
  | ToFunPtr_toFunPtr
  | FromFunPtr_fromFunPtr

  | Foreign_castFunPtr

    -- Foreign function interface
  | ByteArray_setUnionPayload
  | ByteArray_getUnionPayload
  | ByteArray_getUnionPayloadBits
  | ByteArray_setUnionPayloadBits
  | Marshal_with
  | Capi_allocaAndReadRaw

    -- StaticSize
  | StaticSize_staticSizeOf
  | StaticSize_staticAlignment

    -- ReadRaw
  | ReadRaw_readRaw
  | ReadRaw_readRawByteOff

    -- WriteRaw
  | WriteRaw_writeRaw
  | WriteRaw_writeRawByteOff

    -- Storable
  | Storable_sizeOf
  | Storable_alignment
  | Storable_peekByteOff
  | Storable_pokeByteOff
  | Storable_peek
  | Storable_poke

    -- Flexible array members
  | Flam_Offset_offset

    -- HasCField
  | HasCField_offset#
  | HasCField_fromPtr
  | HasCField_peek
  | HasCField_poke
  | HasCField_readRaw
  | HasCField_writeRaw

    -- HasCBitfield
  | HasCBitfield_bitfieldOffset#
  | HasCBitfield_bitfieldWidth#
  | HasCBitfield_toPtr
  | HasCBitfield_peek
  | HasCBitfield_poke

    -- HasField
  | HasField_getField

    -- Compat.HasField
  | HasFieldCompat_hasField
  | HasFieldCompat_setField
  | HasFieldCompat_modifyField

    -- Proxy
  | Proxy_constructor

    -- HasFFIType
  | HasFFIType_fromFFIType
  | HasFFIType_toFFIType

    -- Functor
  | Functor_fmap

    -- Unsafe
  | IO_unsafePerformIO

    -- PtrConst
  | PtrConst_unsafeFromPtr
  | PtrConst_peek

    -- Other type classes
  | Read_readPrec
  | Read_readList
  | Read_readListPrec
  | Read_readListDefault
  | Read_readListPrecDefault
  | Show_showsPrec

    -- Floating point numbers
  | CFloat_constructor
  | CDouble_constructor
  | GHC_Float_castWord32ToFloat
  | GHC_Float_castWord64ToDouble

    -- Non-empty lists
  | NonEmpty_constructor
  | NonEmpty_singleton

    -- C enumerations
  | CEnum_toCEnum
  | CEnum_fromCEnum
  | CEnum_declaredValues
  | CEnum_showsUndeclared
  | CEnum_readPrecUndeclared
  | CEnum_isDeclared
  | CEnum_mkDeclared
  | SequentialCEnum_minDeclaredValue
  | SequentialCEnum_maxDeclaredValue
  | CEnum_declaredValuesFromList
  | CEnum_showsCEnum
  | CEnum_showsWrappedUndeclared
  | CEnum_readPrecCEnum
  | CEnum_readPrecWrappedUndeclared
  | CEnum_seqIsDeclared
  | CEnum_seqMkDeclared
  | CEnum_showsWrapped
  | CEnum_readPrecWrapped

    -- ByteString
  | ByteString_pack

    -- Raw macros
  | Macro_objectLike
  | Macro_functionLike
  | Macro_variadicFunctionLike
  | Macro_namedVariadicFunctionLike
  deriving stock (Bounded, Enum, Eq, Ord, Show)

bindgenGlobalType :: BindgenGlobalType -> Global LvlType
bindgenGlobalType = globalType . \case
    -- Foreign function interface
    Foreign_Ptr_type       -> (IRuntime Runtime.Support, ''BG.Ptr)
    Foreign_FunPtr_type    -> (IRuntime Runtime.Support, ''BG.FunPtr)
    IO_type                -> (IHaskellPrelude,          ''IO)

    -- Type equality
    TypeEquality_type -> (IHaskellPrelude, ''(~))

      -- Arrays
    ConstantArray_type     -> (IRuntime Runtime.ConstantArray,   ''CA.ConstantArray)
    IncompleteArray_type   -> (IRuntime Runtime.IncompleteArray, ''IA.IncompleteArray)
    IsArray_Elem           -> (IRuntime Runtime.IsArray,         ''IsA.Elem)

    -- EquivStorable
    EquivStorable_type -> (IRuntime Runtime.Marshal, ''Marshal.EquivStorable)

    -- Flexible array members
    Flam_WithFlam_type -> (IRuntime Runtime.Flam, ''FLAM.WithFlam)

    -- HasCField
    HasCField_CFieldType -> (IRuntime Runtime.HasCField, ''HasCField.CFieldType)

    -- BitfieldPtr
    HasCBitfield_BitfieldPtr_type -> (IRuntime Runtime.BitfieldPtr, ''BitfieldPtr.BitfieldPtr)

    -- HasCBitfield
    HasCBitfield_CBitfieldType -> (IRuntime Runtime.HasCBitfield, ''HasCBitfield.CBitfieldType)

    -- PtrConst
    PtrConst_type -> (IRuntime Runtime.PtrConst, ''PtrConst.PtrConst)

    -- C enumerations
    CEnumZ_type            -> (IRuntime Runtime.CEnum, ''CEnum.CEnumZ)

    -- Arrays
    ByteArray_type      -> (IRuntime Runtime.Support, ''BG.ByteArray)
    SizedByteArray_type -> (IRuntime Runtime.Support, ''BG.SizedByteArray)
    Block_type          -> (IRuntime Runtime.Block,   ''Block.Block)

    -- Structs
    IsStructViaReadRaw_type -> (IRuntime Runtime.Struct, ''Struct.IsStructViaReadRaw)

    -- Complex numbers
    Complex_type -> (IRuntime Runtime.Support, ''BG.Complex)

    -- C types
    Void_type       -> (IRuntime Runtime.Support, ''BG.Void)
    Int_type        -> (IHaskellPrelude,          ''Int)
    Bool_type       -> (IHaskellPrelude,          ''Bool)
    CChar_type      -> (IRuntime Runtime.Support, ''BG.CChar)
    CSChar_type     -> (IRuntime Runtime.Support, ''BG.CSChar)
    CUChar_type     -> (IRuntime Runtime.Support, ''BG.CUChar)
    CShort_type     -> (IRuntime Runtime.Support, ''BG.CShort)
    CUShort_type    -> (IRuntime Runtime.Support, ''BG.CUShort)
    CInt_type       -> (IRuntime Runtime.Support, ''BG.CInt)
    CUInt_type      -> (IRuntime Runtime.Support, ''BG.CUInt)
    CLong_type      -> (IRuntime Runtime.Support, ''BG.CLong)
    CULong_type     -> (IRuntime Runtime.Support, ''BG.CULong)
    CLLong_type     -> (IRuntime Runtime.Support, ''BG.CLLong)
    CULLong_type    -> (IRuntime Runtime.Support, ''BG.CULLong)
    CBool_type      -> (IRuntime Runtime.Support, ''BG.CBool)
    CFloat_type     -> (IRuntime Runtime.Support, ''BG.CFloat)
    CDouble_type    -> (IRuntime Runtime.Support, ''BG.CDouble)
    CPtrdiff_type   -> (IRuntime Runtime.Support, ''BG.CPtrdiff)

    -- ByteString
    ByteString_type -> (IRuntime Runtime.Support, ''BG.ByteString)

    -- String
    String_type     -> (IHaskellPrelude, ''String)

    -- Raw macros
    Macro_Raw_type  -> (IRuntime Runtime.Macro, ''Runtime.Macro.Raw)


typeClassGlobal :: Inst.TypeClass -> Global LvlType
typeClassGlobal = globalType . \case
    Inst.Bitfield        -> (IRuntime Runtime.Support,        ''BG.Bitfield)
    Inst.Bits            -> (IRuntime Runtime.Support,        ''BG.Bits)
    Inst.Bounded         -> (IHaskellPrelude,                 ''Bounded)
    Inst.CEnum           -> (IRuntime Runtime.CEnum,          ''CEnum.CEnum)
    Inst.Enum            -> (IHaskellPrelude,                 ''Enum)
    Inst.Eq              -> (IHaskellPrelude,                 ''Eq)
    Inst.FiniteBits      -> (IRuntime Runtime.Support,        ''BG.FiniteBits)
    Inst.Floating        -> (IHaskellPrelude,                 ''Floating)
    Inst.Fractional      -> (IHaskellPrelude,                 ''Fractional)
    Inst.FromFunPtr      -> (IRuntime Runtime.Support,        ''BG.FromFunPtr)
    Inst.Generic         -> (IRuntime Runtime.Support,        ''BG.Generic)
    Inst.HasCBitfield    -> (IRuntime Runtime.HasCBitfield,   ''HasCBitfield.HasCBitfield)
    Inst.HasCField       -> (IRuntime Runtime.HasCField,      ''HasCField.HasCField)
    Inst.HasFFIType      -> (IRuntime Runtime.Support,        ''BG.HasFFIType)
    Inst.HasField        -> (IRuntime Runtime.Support,        ''BG.HasField)
    Inst.HasFieldCompat  -> (IRuntime Runtime.CompatHasField, ''BG.CompatHasField.HasField)
    Inst.HasFieldPtr     -> (IRuntime Runtime.Support,        ''BG.HasField)
    Inst.Flam_Offset     -> (IRuntime Runtime.Flam,           ''FLAM.Offset)
    Inst.Integral        -> (IHaskellPrelude,                 ''Integral)
    Inst.IsArray         -> (IRuntime Runtime.IsArray,        ''IsA.IsArray)
    Inst.IsStruct        -> (IRuntime Runtime.Struct,         ''Struct.IsStruct)
    Inst.IsUnion         -> (IRuntime Runtime.Union,          ''Union.IsUnion)
    Inst.Ix              -> (IRuntime Runtime.Support,        ''BG.Ix)
    Inst.Num             -> (IHaskellPrelude,                 ''Num)
    Inst.Ord             -> (IHaskellPrelude,                 ''Ord)
    Inst.Prim            -> (IRuntime Runtime.Support,        ''BG.Prim)
    Inst.Read            -> (IHaskellPrelude,                 ''Read)
    Inst.ReadRaw         -> (IRuntime Runtime.Marshal,        ''Marshal.ReadRaw)
    Inst.Real            -> (IHaskellPrelude,                 ''Real)
    Inst.RealFloat       -> (IHaskellPrelude,                 ''RealFloat)
    Inst.RealFrac        -> (IHaskellPrelude,                 ''RealFrac)
    Inst.SequentialCEnum -> (IRuntime Runtime.CEnum,          ''CEnum.SequentialCEnum)
    Inst.Show            -> (IHaskellPrelude,                 ''Show)
    Inst.StaticSize      -> (IRuntime Runtime.Marshal,        ''Marshal.StaticSize)
    Inst.Storable        -> (IRuntime Runtime.Support,        ''BG.Storable)
    Inst.ToFunPtr        -> (IRuntime Runtime.Support,        ''BG.ToFunPtr)
    Inst.WriteRaw        -> (IRuntime Runtime.Marshal,        ''Marshal.WriteRaw)

bindgenGlobalTerm :: BindgenGlobalTerm -> Global LvlTerm
bindgenGlobalTerm = globalExpr . \case
    Applicative_pure    -> (IHaskellPrelude, GVar, 'pure)
    Applicative_seq     -> (IHaskellPrelude, GVar, '(<*>))
    Monad_seq           -> (IHaskellPrelude, GVar, '(>>))

    -- Function pointers
    ToFunPtr_toFunPtr     -> (IRuntime Runtime.Support, GVar, 'BG.toFunPtr)
    FromFunPtr_fromFunPtr -> (IRuntime Runtime.Support, GVar, 'BG.fromFunPtr)
    Foreign_castFunPtr    -> (IRuntime Runtime.Support, GVar, 'BG.castFunPtr)

    -- Foreign function interface
    ByteArray_getUnionPayload     -> (IRuntime Runtime.Support, GVar, 'BG.getUnionPayload)
    ByteArray_setUnionPayload     -> (IRuntime Runtime.Support, GVar, 'BG.setUnionPayload)
    ByteArray_getUnionPayloadBits -> (IRuntime Runtime.Support, GVar, 'BG.getUnionPayloadBits)
    ByteArray_setUnionPayloadBits -> (IRuntime Runtime.Support, GVar, 'BG.setUnionPayloadBits)
    Marshal_with                  -> (IRuntime Runtime.Marshal, GVar, 'Marshal.with)
    Capi_allocaAndReadRaw         -> (IRuntime Runtime.Support, GVar, 'BG.allocaAndReadRaw)

    -- StaticSize
    StaticSize_staticSizeOf    -> (IRuntime Runtime.Marshal, GVar, 'Marshal.staticSizeOf)
    StaticSize_staticAlignment -> (IRuntime Runtime.Marshal, GVar, 'Marshal.staticAlignment)

    -- ReadRaw
    ReadRaw_readRaw        -> (IRuntime Runtime.Marshal, GVar, 'Marshal.readRaw)
    ReadRaw_readRawByteOff -> (IRuntime Runtime.Marshal, GVar, 'Marshal.readRawByteOff)

    -- WriteRaw
    WriteRaw_writeRaw        -> (IRuntime Runtime.Marshal, GVar, 'Marshal.writeRaw)
    WriteRaw_writeRawByteOff -> (IRuntime Runtime.Marshal, GVar, 'Marshal.writeRawByteOff)

    -- Storable
    Storable_sizeOf      -> (IRuntime Runtime.Support, GVar, 'BG.sizeOf)
    Storable_alignment   -> (IRuntime Runtime.Support, GVar, 'BG.alignment)
    Storable_peekByteOff -> (IRuntime Runtime.Support, GVar, 'BG.peekByteOff)
    Storable_pokeByteOff -> (IRuntime Runtime.Support, GVar, 'BG.pokeByteOff)
    Storable_peek        -> (IRuntime Runtime.Support, GVar, 'BG.peek)
    Storable_poke        -> (IRuntime Runtime.Support, GVar, 'BG.poke)

    -- Flexible array members
    Flam_Offset_offset        -> (IRuntime Runtime.Flam, GVar, 'FLAM.offset)

    -- HasCField
    HasCField_offset#    -> (IRuntime Runtime.HasCField, GVar, 'HasCField.offset#)
    HasCField_fromPtr    -> (IRuntime Runtime.HasCField, GVar, 'HasCField.fromPtr)
    HasCField_peek       -> (IRuntime Runtime.HasCField, GVar, 'HasCField.peek)
    HasCField_poke       -> (IRuntime Runtime.HasCField, GVar, 'HasCField.poke)
    HasCField_readRaw    -> (IRuntime Runtime.HasCField, GVar, 'HasCField.readRaw)
    HasCField_writeRaw   -> (IRuntime Runtime.HasCField, GVar, 'HasCField.writeRaw)

    -- HasCBitfield
    HasCBitfield_bitfieldOffset# -> (IRuntime Runtime.HasCBitfield, GVar, 'HasCBitfield.bitfieldOffset#)
    HasCBitfield_bitfieldWidth#  -> (IRuntime Runtime.HasCBitfield, GVar, 'HasCBitfield.bitfieldWidth#)
    HasCBitfield_toPtr           -> (IRuntime Runtime.HasCBitfield, GVar, 'HasCBitfield.toPtr)
    HasCBitfield_peek            -> (IRuntime Runtime.HasCBitfield, GVar, 'HasCBitfield.peek)
    HasCBitfield_poke            -> (IRuntime Runtime.HasCBitfield, GVar, 'HasCBitfield.poke)

    -- HasField
    HasField_getField -> (IRuntime Runtime.Support, GVar, 'BG.getField)

    -- Compat.HasField
    HasFieldCompat_hasField    -> (IRuntime Runtime.CompatHasField, GVar, 'BG.CompatHasField.hasField)
    HasFieldCompat_setField    -> (IRuntime Runtime.CompatHasField, GVar, 'BG.CompatHasField.setField)
    HasFieldCompat_modifyField -> (IRuntime Runtime.CompatHasField, GVar, 'BG.CompatHasField.modifyField)

    -- Proxy
    Proxy_constructor -> (IRuntime Runtime.Support, GCon, 'BG.Proxy)

    -- HasFFIType
    HasFFIType_fromFFIType           -> (IRuntime Runtime.Support, GVar, 'BG.fromFFIType)
    HasFFIType_toFFIType             -> (IRuntime Runtime.Support, GVar, 'BG.toFFIType)

    -- Functor
    Functor_fmap -> (IHaskellPrelude, GVar, 'fmap)

    -- Unsafe
    IO_unsafePerformIO -> (IRuntime Runtime.Support, GVar, 'BG.unsafePerformIO)

    -- PtrConst
    PtrConst_unsafeFromPtr -> (IRuntime Runtime.PtrConst, GVar, 'PtrConst.unsafeFromPtr)
    PtrConst_peek          -> (IRuntime Runtime.PtrConst, GVar, 'PtrConst.peek)

    -- Other type classes
    Read_readPrec            -> (IRuntime Runtime.Support, GVar, 'BG.readPrec)
    Read_readList            -> (IRuntime Runtime.Support, GVar, 'BG.readList)
    Read_readListPrec        -> (IRuntime Runtime.Support, GVar, 'BG.readListPrec)
    Read_readListDefault     -> (IRuntime Runtime.Support, GVar, 'BG.readListDefault)
    Read_readListPrecDefault -> (IRuntime Runtime.Support, GVar, 'BG.readListPrecDefault)
    Show_showsPrec           -> (IRuntime Runtime.Support, GVar, 'BG.showsPrec)

    -- Floating point numbers
    CFloat_constructor           -> (IRuntime Runtime.Support, GCon, ''BG.CFloat)
    CDouble_constructor          -> (IRuntime Runtime.Support, GCon, ''BG.CDouble)
    GHC_Float_castWord32ToFloat  -> (IRuntime Runtime.Support, GVar, 'BG.castWord32ToFloat)
    GHC_Float_castWord64ToDouble -> (IRuntime Runtime.Support, GVar, 'BG.castWord64ToDouble)

    -- Non-empty lists
    NonEmpty_constructor     -> (IRuntime Runtime.Support, GCon, '(BG.:|))
    NonEmpty_singleton       -> (IRuntime Runtime.Support, GVar, 'BG.singleton)

    -- C enumerations
    CEnum_toCEnum                    -> (IRuntime Runtime.CEnum, GVar, 'CEnum.toCEnum)
    CEnum_fromCEnum                  -> (IRuntime Runtime.CEnum, GVar, 'CEnum.fromCEnum)
    CEnum_declaredValues             -> (IRuntime Runtime.CEnum, GVar, 'CEnum.declaredValues)
    CEnum_showsUndeclared            -> (IRuntime Runtime.CEnum, GVar, 'CEnum.showsUndeclared)
    CEnum_readPrecUndeclared         -> (IRuntime Runtime.CEnum, GVar, 'CEnum.readPrecUndeclared)
    CEnum_isDeclared                 -> (IRuntime Runtime.CEnum, GVar, 'CEnum.isDeclared)
    CEnum_mkDeclared                 -> (IRuntime Runtime.CEnum, GVar, 'CEnum.mkDeclared)
    SequentialCEnum_minDeclaredValue -> (IRuntime Runtime.CEnum, GVar, 'CEnum.minDeclaredValue)
    SequentialCEnum_maxDeclaredValue -> (IRuntime Runtime.CEnum, GVar, 'CEnum.maxDeclaredValue)
    CEnum_declaredValuesFromList     -> (IRuntime Runtime.CEnum, GVar, 'CEnum.declaredValuesFromList)
    CEnum_showsCEnum                 -> (IRuntime Runtime.CEnum, GVar, 'CEnum.shows)
    CEnum_showsWrappedUndeclared     -> (IRuntime Runtime.CEnum, GVar, 'CEnum.showsWrappedUndeclared)
    CEnum_readPrecCEnum              -> (IRuntime Runtime.CEnum, GVar, 'CEnum.readPrec)
    CEnum_readPrecWrappedUndeclared  -> (IRuntime Runtime.CEnum, GVar, 'CEnum.readPrecWrappedUndeclared)
    CEnum_seqIsDeclared              -> (IRuntime Runtime.CEnum, GVar, 'CEnum.seqIsDeclared)
    CEnum_seqMkDeclared              -> (IRuntime Runtime.CEnum, GVar, 'CEnum.seqMkDeclared)
    CEnum_showsWrapped               -> (IRuntime Runtime.CEnum, GVar, 'CEnum.showsWrapped)
    CEnum_readPrecWrapped            -> (IRuntime Runtime.CEnum, GVar, 'CEnum.readPrecWrapped)

    -- ByteString
    ByteString_pack -> (IRuntime Runtime.Support, GVar, 'BS.pack)

    -- Raw macros
    Macro_objectLike                -> (IRuntime Runtime.Macro, GVar, 'Runtime.Macro.objectLike)
    Macro_functionLike              -> (IRuntime Runtime.Macro, GVar, 'Runtime.Macro.functionLike)
    Macro_variadicFunctionLike      -> (IRuntime Runtime.Macro, GVar, 'Runtime.Macro.variadic)
    Macro_namedVariadicFunctionLike -> (IRuntime Runtime.Macro, GVar, 'Runtime.Macro.variadicNamed)

{-------------------------------------------------------------------------------
  Names imported from the "Prelude"
-------------------------------------------------------------------------------}

-- | Names of the globals imported unqualified from the "Prelude"
--
-- Generated modules import these names unqualified, so the name mangler must
-- reserve them.
preludeNames :: [Hs.SomeName]
preludeNames = concat [
      fromGlobals $ map bindgenGlobalType [minBound .. maxBound]
    , fromGlobals $ map typeClassGlobal   [minBound .. maxBound]
    , fromGlobals $ map bindgenGlobalTerm [minBound .. maxBound]
    ]
  where
    fromGlobals :: [Global lvl] -> [Hs.SomeName]
    fromGlobals globals = [
        Hs.UnsafeSomeName {
            ns   = globalCatNamespace g.cat
          , text = Text.pack $ TH.nameBase g.name
          }
      | g <- globals
      , g.imprt == bindgenToHsImport IHaskellPrelude
      ]
