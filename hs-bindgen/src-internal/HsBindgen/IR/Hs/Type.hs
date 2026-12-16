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
    -- | A reference to the type generated for a declaration (its target)
    --
    -- The pair is that of the target:
    -- "HsBindgen.Frontend.Pass.ResolveInstances" looks up its instances by the
    -- t'HsBindgen.IR.C.DeclId', and the backend prints the 'Hs.Identifier'.
  | TypRef DeclIdPair
    -- | A reference to an auxiliary type, by identifier: it has no
    -- t'HsBindgen.IR.C.DeclId' of its own
    --
    -- The auxiliary newtype of a typedef
    -- ('HsBindgen.Frontend.Pass.MangleNames.IsPass.NewtypeAux'), or the struct
    -- without its flexible array member ('WithFlam').
  | TypAux Hs.Identifier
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

{-------------------------------------------------------------------------------
  Nominal equality
-------------------------------------------------------------------------------}

-- | A Haskell type up to nominal equality
--
-- Two Haskell types are nominally equal if they are equal after expanding type
-- synonyms and reducing type families. GHC compares instance heads this way.
-- The derived 'Eq' of 'Type' compares the syntax instead:
-- @'PtrArrayElem' ('ConstArray' 3 t)@, rendered as
-- @Ptr (Elem (ConstantArray 3 t))@, and @'Ptr' t@ are nominally equal, but not
-- equal.
--
-- 'nominal' reduces the type family applications it can, and the 'Eq' and 'Ord'
-- instances compare the reduced types. Two types that compare equal are
-- nominally equal; the converse holds as far as the types show:
--
-- * The type family @Elem@ reduces only on an array type. On a reference
--   ('TypRef', 'ExtBinding'), it depends on the @IsArray@ instance of the
--   referenced type, which the reference does not show
--   ('nominalHasTypeFamily').
-- * An external binding ('ExtBinding') may name a type synonym, which we
--   cannot expand.
newtype Nominal = Nominal Type
  deriving newtype (Eq, Ord, Show)

-- | Reduce the type family applications that the type shows how to reduce
--
-- Only 'PtrArrayElem' and 'PtrConstArrayElem' contain a type family (@Elem@).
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

-- | The type, with its type family applications reduced as far as 'nominal'
-- can
nominalType :: Nominal -> Type
nominalType (Nominal ty) = ty

-- | Does the type contain a type family application that 'nominal' cannot
-- reduce?
--
-- GHC rejects such a type in an instance head.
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
    TypAux ident         -> pure (TypAux ident)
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
