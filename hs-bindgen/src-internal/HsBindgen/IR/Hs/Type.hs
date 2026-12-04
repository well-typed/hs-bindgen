-- | Haskell types
--
-- This module should only be used within the @HsBindgen.IR@ hierarchy.  From
-- outside the @HsBindgen.IR@ hierarchy, "HsBindgen.IR.Hs" should be used.
--
-- Within @HsBindgen.IR@, all modules aside from "HsBindgen.IR.Hs" should import
-- this module qualified for consistency.
--
-- > import HsBindgen.IR.Hs.Type qualified as Hs
module HsBindgen.IR.Hs.Type (
    PrimType(..)
  , Type (..)
  , TypeRef (..)
  , typeRefIdent
    -- * Nominal equality
  , Nominal
  , nominal
  , nominalType
  , nominalHasTypeFamily
    -- * FFI types
  , FFIFunType
  , FFIResType(..)
  , FFIType(..)
  , ffiExtRef
  ) where

import Data.Functor.Const (Const (..))
import Data.Monoid (Any (..))

import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Imports hiding (ByteArray)
import HsBindgen.IR.DeclIdPair
import HsBindgen.IR.FunSig
import HsBindgen.IR.Hs.Naming qualified as Hs
import HsBindgen.Language.Haskell qualified as Hs

{-------------------------------------------------------------------------------
  Types
-------------------------------------------------------------------------------}

data PrimType =
      -- * Others
      PrimVoid
    | PrimUnit

      -- * Data.Int
    | PrimInt

      -- * Foreign.C.Types
    | PrimCChar
    | PrimCSChar
    | PrimCUChar
    | PrimCShort
    | PrimCUShort
    | PrimCInt
    | PrimCUInt
    | PrimCLong
    | PrimCULong
    | PrimCLLong
    | PrimCULLong
    | PrimCBool
    | PrimCFloat
    | PrimCDouble
  deriving stock (Eq, Generic, Ord, Show)

data Type =
    PrimType PrimType
  | TypRef TypeRef
  | ConstArray Natural Type
  | IncompleteArray Type
  | PtrArrayElem Type
  | PtrConstArrayElem Type
  | Ptr Type
  | FunPtr Type
  | PtrConst Type
  | IO Type
  | Fun Type Type
  | ExtBinding (Hs.ExtRef Hs.NsTypeConstr) BindingSpec.CTypeSpec BindingSpec.HsTypeSpec
  | ByteArray
  | SizedByteArray Natural Natural
  | Block Type
  | ComplexType PrimType
  | StrLit String
    -- | A struct with a flexible array member: the element type, and the
    -- auxiliary type of the struct without its flexible array member (e.g.,
    -- @S_Aux@)
  | WithFlam Type Hs.Identifier
  | EquivStorable Type
    -- | 'HsBindgen.Runtime.Struct.IsStructViaReadRaw'
  | IsStructViaReadRaw Type
  deriving stock (Generic, Show, Eq, Ord)

-- | A reference to a type we generate
data TypeRef =
    -- | The type generated for a declaration, its target
    --
    -- The pair is that of the target:
    -- "HsBindgen.Frontend.Pass.ResolveInstances" looks up its instances by the
    -- t'HsBindgen.IR.C.DeclId', and the backend prints the 'Hs.Identifier'.
    TypeRefDecl DeclIdPair
    -- | An auxiliary type: it has no t'HsBindgen.IR.C.DeclId' of its own
    --
    -- The auxiliary newtype of a typedef
    -- ('HsBindgen.Frontend.Pass.MangleNames.IsPass.TypedefNewtype'), or the
    -- struct without its flexible array member ('WithFlam').
  | TypeRefAux Hs.Identifier
  deriving stock (Generic, Show, Eq, Ord)

-- | The identifier the backend prints for a reference
typeRefIdent :: TypeRef -> Hs.Identifier
typeRefIdent = \case
    TypeRefDecl pair  -> pair.hsIdent
    TypeRefAux  ident -> ident

{-------------------------------------------------------------------------------
  Nominal equality
-------------------------------------------------------------------------------}

-- | A Haskell type up to nominal equality: equality after expanding type
-- synonyms and reducing type families
--
-- For example, @Ptr (Elem (ConstantArray 3 t))@ and @Ptr t@ are nominally
-- equal, because @Elem (ConstantArray 3 t)@ reduces to @t@. The derived 'Eq' of
-- 'Type' tells them apart:
--
-- > PtrArrayElem (ConstArray 3 t) /= Ptr t
-- > nominal (PtrArrayElem (ConstArray 3 t)) == nominal (Ptr t)
--
-- 'nominal' sees only the 'Type'. A reference in it ('TypRef', 'ExtBinding') shows a name, not the definition behind it, so 'nominal'
-- compares references by name. This is nominal equality as long as no type
-- appears under two names. A newtype has one name only. So does the only type
-- synonym we generate, for a struct with a flexible array member
-- (@type S = WithFlam T S_Aux@): we refer to it by its name, never by its
-- expansion.
--
-- Two types that compare equal are always nominally equal. The converse fails
-- where a name hides what GHC sees through:
--
-- * @Elem@ of a reference ('PtrArrayElem' or 'PtrConstArrayElem' of a 'TypRef'
--   or an 'ExtBinding') does not reduce ('nominalHasTypeFamily'): it depends
--   on the @IsArray@ instance of the referenced type. For a 'TypRef', the
--   referenced declaration defines the instance; for an 'ExtBinding', another
--   package does.
-- * An 'ExtBinding' may name a type that has other names: a type synonym, or a
--   type that several modules export. An 'ExtBinding' of a synonym and the
--   expansion of the synonym compare unequal, and so do two 'ExtBinding's of
--   the same type through different modules.
newtype Nominal = Nominal Type
  deriving newtype (Eq, Ord, Show)

-- | Reduce @Elem@ ('PtrArrayElem', 'PtrConstArrayElem') of array types
nominal :: Type -> Nominal
nominal = Nominal . go
  where
    go :: Type -> Type
    go ty = case runIdentity (subtypes (Identity . go) ty) of
      PtrArrayElem      elemOf -> reduceElem Ptr      PtrArrayElem      elemOf
      PtrConstArrayElem elemOf -> reduceElem PtrConst PtrConstArrayElem elemOf
      ty'                      -> ty'

    -- @Elem (ConstantArray n a) = a@ and @Elem (IncompleteArray a) = a@
    reduceElem :: (Type -> Type) -> (Type -> Type) -> Type -> Type
    reduceElem ptr irreducible = \case
      ConstArray _ a    -> ptr a
      IncompleteArray a -> ptr a
      arr               -> irreducible arr

-- | The reduced type
nominalType :: Nominal -> Type
nominalType (Nominal ty) = ty

-- | Does the type still contain a type family application?
nominalHasTypeFamily :: Nominal -> Bool
nominalHasTypeFamily (Nominal ty) = go ty
  where
    go :: Type -> Bool
    go = \case
      PtrArrayElem{}      -> True
      PtrConstArrayElem{} -> True
      ty'                 -> getAny $ getConst $ subtypes (Const . Any . go) ty'

-- | Traverse the immediate subtypes of a type
subtypes :: Applicative f => (Type -> f Type) -> Type -> f Type
subtypes f = \case
    PrimType t           -> pure (PrimType t)
    TypRef ref           -> pure (TypRef ref)
    ConstArray n t       -> ConstArray n <$> f t
    IncompleteArray t    -> IncompleteArray <$> f t
    PtrArrayElem t       -> PtrArrayElem <$> f t
    PtrConstArrayElem t  -> PtrConstArrayElem <$> f t
    Ptr t                -> Ptr <$> f t
    FunPtr t             -> FunPtr <$> f t
    PtrConst t           -> PtrConst <$> f t
    IO t                 -> IO <$> f t
    Fun a b              -> Fun <$> f a <*> f b
    ExtBinding r c hs    -> pure (ExtBinding r c hs)
    ByteArray            -> pure ByteArray
    SizedByteArray n m   -> pure (SizedByteArray n m)
    Block t              -> Block <$> f t
    ComplexType t        -> pure (ComplexType t)
    StrLit s             -> pure (StrLit s)
    WithFlam t aux       -> (`WithFlam` aux) <$> f t
    EquivStorable t      -> EquivStorable <$> f t
    IsStructViaReadRaw t -> IsStructViaReadRaw <$> f t

{-------------------------------------------------------------------------------
  FFI types
-------------------------------------------------------------------------------}

-- | A function type using FFI types in argument and result positions
type FFIFunType = FunSig FFIType FFIResType

-- | A function result type using FFI types
data FFIResType =
    FFIResUnit
  | FFIResIOUnit
  | FFIResIO FFIType
  | FFIRes FFIType
  deriving stock (Generic, Show, Eq)

data FFIType =
    FFIExternal (Hs.ExtRef Hs.NsTypeConstr)

    -- * Pointers
  | FFIPtrVoid
  | FFIFunPtrVoid

    -- * Unit
  | FFIPrimUnit

    -- * Primitive
  | FFIPrimCChar
  | FFIPrimCSChar
  | FFIPrimCUChar
  | FFIPrimCShort
  | FFIPrimCUShort
  | FFIPrimCInt
  | FFIPrimCUInt
  | FFIPrimCLong
  | FFIPrimCULong
  | FFIPrimCLLong
  | FFIPrimCULLong
  | FFIPrimCBool
  | FFIPrimCFloat
  | FFIPrimCDouble
  deriving stock (Generic, Show, Eq)

-- | Convert an 'FFIType' to an external reference.
--
-- NOTE: this is very similar logic to
-- 'HsBindgen.Backend.SHs.Translation.translateFFIType'. We could try to unify
-- this in the future.
ffiExtRef :: FFIType -> Hs.ExtRef Hs.NsTypeConstr
ffiExtRef = \case
    FFIExternal r  -> r
    FFIPtrVoid     -> mkExtRef "HsBindgen.Runtime.Support" "PtrVoid"
    FFIFunPtrVoid  -> mkExtRef "HsBindgen.Runtime.Support" "FunPtrVoid"
    FFIPrimUnit    -> mkExtRef "HsBindgen.Runtime.Support" "Unit"
    FFIPrimCChar   -> mkExtRef "HsBindgen.Runtime.Support" "CChar"
    FFIPrimCSChar  -> mkExtRef "HsBindgen.Runtime.Support" "CSChar"
    FFIPrimCUChar  -> mkExtRef "HsBindgen.Runtime.Support" "CUChar"
    FFIPrimCShort  -> mkExtRef "HsBindgen.Runtime.Support" "CShort"
    FFIPrimCUShort -> mkExtRef "HsBindgen.Runtime.Support" "CUShort"
    FFIPrimCInt    -> mkExtRef "HsBindgen.Runtime.Support" "CInt"
    FFIPrimCUInt   -> mkExtRef "HsBindgen.Runtime.Support" "CUInt"
    FFIPrimCLong   -> mkExtRef "HsBindgen.Runtime.Support" "CLong"
    FFIPrimCULong  -> mkExtRef "HsBindgen.Runtime.Support" "CULong"
    FFIPrimCLLong  -> mkExtRef "HsBindgen.Runtime.Support" "CLLong"
    FFIPrimCULLong -> mkExtRef "HsBindgen.Runtime.Support" "CULLong"
    FFIPrimCBool   -> mkExtRef "HsBindgen.Runtime.Support" "CBool"
    FFIPrimCFloat  -> mkExtRef "HsBindgen.Runtime.Support" "CFloat"
    FFIPrimCDouble -> mkExtRef "HsBindgen.Runtime.Support" "CDouble"
  where
    mkExtRef :: Hs.ModuleName -> Text -> Hs.ExtRef Hs.NsTypeConstr
    mkExtRef moduleName typeName = Hs.ExtRef moduleName (Hs.UnsafeName typeName)
