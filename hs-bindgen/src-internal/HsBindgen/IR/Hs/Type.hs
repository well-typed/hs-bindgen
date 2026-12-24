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

import Data.Function (on)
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
      PrimUnit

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
-- 'nominal' sees only the 'Type'. A reference in it ('TypRef', 'ExtBinding')
-- shows a name, not the definition behind it, so 'nominal' compares references
-- by name. This is nominal equality as long as no type appears under two names.
-- A newtype has one name only. So does the only type synonym we generate, for a
-- struct with a flexible array member (@type S = WithFlam T S_Aux@): we refer
-- to it by its name, never by its expansion.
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
  deriving newtype (Show)

instance Ord Nominal where
  compare (Nominal x) (Nominal y)
    | x =~= y   = EQ
    | x <= y    = LT
    | otherwise = GT

instance Eq Nominal where
  (==) = (=~=) `on` nominalType

infix 4 =~=
(=~=) :: Type -> Type -> Bool
(=~=) = nominalEq

-- | Nominal equality on types
--
-- If the types contain unreduced type synonyms or type families, then
-- 'nominalEq' returns 'False'.
--
-- NOTE: 'False' can mean either that two types are nominally inequal, or that
-- we failed to decide nominal equality. It might be nicer to make the
-- difference explicit, returning @'Maybe' 'Bool'@ for example.
nominalEq :: Type -> Type -> Bool
nominalEq ty1 ty2 = case (ty1, ty2) of
    (PrimType pt1        , PrimType pt2          ) -> pt1 == pt2
    -- Local type references are nominally equal if the Haskell names match.
    -- Multiple C names may map to the same Hs name (for example, squashed
    -- typedefs), so the C name is ignored.
    --
    -- NOTE: this assumes that local types are not themselves type synonyms/type
    -- families that can be reduced.
    (TypRef  ref1        , TypRef ref2           ) -> goTypeRef ref1 ref2
    (ConstArray n1 a1    , ConstArray n2 a2      ) -> n1 == n2 && a1 =~= a2
    (IncompleteArray a1  , IncompleteArray a2    ) -> a1 =~= a2
    -- Unreduced @Elem@ type families are not nominally equal
    (PtrArrayElem{}      , PtrArrayElem{}        ) -> False
    (PtrConstArrayElem{} , PtrConstArrayElem{}   ) -> False
    (Ptr a1              , Ptr a2                ) -> a1 =~= a2
    (FunPtr a1           , FunPtr a2             ) -> a1 =~= a2
    (PtrConst a1         , PtrConst a2           ) -> a1 =~= a2
    (IO a1               , IO a2                 ) -> a1 =~= a2
    (Fun a1 b1           , Fun a2 b2             ) -> a1 =~= a2 && b1 =~= b2
    -- Type references are nominally equal if the Haskell names match.
    --
    -- NOTE: this assumes that external types are not themselves type
    -- synonyms/type families that can be reduced.
    (ExtBinding ref1 _ _ , ExtBinding ref2 _ _   ) -> ref1 == ref2
    (ByteArray           , ByteArray             ) -> True
    (SizedByteArray n1 m1, SizedByteArray n2 m2  ) -> n1 == n2 && m1 == m2
    (Block a1            , Block a2              ) -> a1 =~= a2
    (ComplexType pt1     , ComplexType pt2       ) -> pt1 == pt2
    (StrLit s1           , StrLit s2             ) -> s1 == s2
    (WithFlam a1 id1     , WithFlam a2 id2       ) -> a1 =~= a2 && id1 == id2
    (EquivStorable a1    , EquivStorable a2      ) -> a1 =~= a2
    (IsStructViaReadRaw a1, IsStructViaReadRaw a2) -> a1 =~= a2
    _                                              -> False
  where
    goTypeRef :: TypeRef -> TypeRef -> Bool
    goTypeRef ref1 ref2 = case (ref1, ref2) of
        (TypeRefDecl pair1, TypeRefDecl pair2) -> pair1.hsIdent == pair2.hsIdent
        (TypeRefAux  id1  , TypeRefAux  id2  ) -> id1           == id2
        _                                      -> False
      where
        _covered :: TypeRef -> ()
        _covered = \case
            TypeRefDecl{} -> ()
            TypeRefAux{}  -> ()

    _covered :: Type -> ()
    _covered = \case
        PrimType{}           -> ()
        TypRef{}             -> ()
        ConstArray{}         -> ()
        IncompleteArray{}    -> ()
        PtrArrayElem{}       -> ()
        PtrConstArrayElem{}  -> ()
        Ptr{}                -> ()
        FunPtr{}             -> ()
        PtrConst{}           -> ()
        IO{}                 -> ()
        Fun{}                -> ()
        ExtBinding{}         -> ()
        ByteArray{}          -> ()
        SizedByteArray{}     -> ()
        Block{}              -> ()
        ComplexType{}        -> ()
        StrLit{}             -> ()
        WithFlam{}           -> ()
        EquivStorable{}      -> ()
        IsStructViaReadRaw{} -> ()

-- | Reduce @Elem@ ('PtrArrayElem', 'PtrConstArrayElem') of array types
nominal ::  Type -> Nominal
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
  | FFIPtrUnit
  | FFIFunPtrUnit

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
    FFIPtrUnit     -> mkExtRef "HsBindgen.Runtime.Support" "PtrUnit"
    FFIFunPtrUnit  -> mkExtRef "HsBindgen.Runtime.Support" "FunPtrUnit"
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
