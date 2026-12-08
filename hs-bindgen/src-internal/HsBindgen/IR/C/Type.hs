-- | C types (use sites)
--
-- This module should only be used within the @HsBindgen.IR@ hierarchy.  From
-- outside the @HsBindgen.IR@ hierarchy, "HsBindgen.IR.C" should be used.
--
-- Within @HsBindgen.IR@, all modules aside from "HsBindgen.IR.C" should import
-- this module qualified for consistency.
--
-- > import HsBindgen.IR.C.Type qualified as C
module HsBindgen.IR.C.Type (
    -- * Definition
    Type
  , TypeF(
       TypePrim
     , TypeComplex
     , TypeRef
     , TypeEnum
     , TypeMacro
     , TypeTypedef
     , TypePointers
     , TypeConstArray
     , TypeIncompleteArray
     , TypeFun
     , TypeVoid
     , TypeBlock
     , TypeQual
     )
  , TypeFunArg
  , TypeFunArgF(..)
  , TypeFunSig

    -- ** Qualifiers
  , TypeQual(..)

    -- ** References
  , Ref(..)
  , EnumRef
  , MacroRef(..)
  , TypedefRef
  , AnonRef (..)
  , anonRefType

    -- * Normal forms
  , ValidTypeTag(..)
  , NoMacroType
  , TypeTag(..)
  , Normalize(..)
  , getCanonicalType
  , getNoMacroType

    -- * Queries
  , getOutermostFunType

    -- * Indirections
  , Indirection(..)
  , splitOutermostFunType
  , applyIndirections

    -- * Reductions
  , TypeLookup
  , desugar
  , dequalify

    -- * Classification
  , isVoid
  , isCanonicalTypeComplex
  , isCanonicalTypeFunction
  , isCanonicalTypeStruct
  , isCanonicalTypeUnion
  , isCanonicalTypeArray
  , isErasedTypeConstQualified

    -- * CoercePass
  , coerceTypeFunSig
  ) where


import HsBindgen.Imports
import HsBindgen.IR.C.Naming qualified as C
import HsBindgen.IR.FunSig
import HsBindgen.IR.Pass.Ann
import HsBindgen.IR.Pass.Definition
import HsBindgen.IR.Pass.ExtBinding
import HsBindgen.IR.Pass.Id
import HsBindgen.IR.Pass.Macro
import HsBindgen.Language.C qualified as C

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

type Type = FullType

-- | C type (use site)
data TypeF (tag :: TypeTag) (p :: Pass) =
    -- | Primitive type
    TypePrim C.PrimType

    -- | Complex type (such as @float complex@)
  | TypeComplex C.PrimType

    -- | Reference to named type other than an @enum@, macro type or @typedef@
    --
    -- Like every reference, it may refer to a declaration that an external
    -- binding replaces (see 'DeclRef').
  | TypeRef (RefId p)

    -- | Reference to an @enum@
    --
    -- NOTE: strictness annotations help GHC infer redundant pattern matches
  | TypeEnum !(TypeEnumRefF tag p)

    -- | Reference to a macro type
    --
    -- NOTE: strictness annotations help GHC infer redundant pattern matches
  | TypeMacro !(TypeMacroRefF tag p)

    -- | Reference to a @typedef@
    --
    -- NOTE: strictness annotations help GHC infer redundant pattern matches
  | TypeTypedef !(TypedefRefF tag p)

    -- | Pointer
    --
    -- This is /one/ layer of indirection.  See also 'TypePointers'.
  | TypeUnsafePointer (TypeF tag p)

    -- | Array of constant size
  | TypeConstArray Natural (TypeF tag p)

    -- | Array of unknown size
    --
    -- Arrays normally have a known size, but not always:
    --
    -- * Arrays of unknown size are allowed as function arguments; such arrays
    --   are interpreted as pointers.
    -- * Arrays of unknown size may be declared for externs; this is considered
    --   an incomplete type.
    -- * Structs may contain an array of undefined size as their last field,
    --   known as a "flexible array member" (FLAM).
    --
    -- We treat the FLAM case separately.
    --
    -- See <https://en.cppreference.com/w/c/language/array#Arrays_of_unknown_size>
  | TypeIncompleteArray (TypeF tag p)

    -- | Functions
  | TypeFun (FunSig (TypeFunArgF tag p) (TypeF tag p))

    -- | Void
    --
    -- NOTE: @void@ has different meanings in C, depending on context.
  | TypeVoid

    -- | Blocks
    --
    -- Blocks are a clang-specific C extension.
    --
    -- See <https://clang.llvm.org/docs/BlockLanguageSpec.html>
  | TypeBlock (TypeF tag p)

    -- | Qualified type (such as @const@)
    --
    -- NOTE: strictness annotations help GHC infer redundant pattern matches
  | TypeQual !(TypeQualifierF tag p) (TypeF tag p)
  deriving stock Generic

deriving stock instance ValidTypeTag tag p => Eq   (TypeF tag p)
deriving stock instance ValidTypeTag tag p => Ord  (TypeF tag p)
deriving stock instance ValidTypeTag tag p => Show (TypeF tag p)

type TypeFunArg = TypeFunArgF Full

-- | C types in function argument positions
--
-- Separate types are used to represent function arguments in declarations
-- ('HsBindgen.IR.C.Decl.FunctionArg') and function arguments in types.
data TypeFunArgF (tag :: TypeTag) (p :: Pass) = TypeFunArgF {
    typ :: TypeF tag p
  , ann :: Ann "TypeFunArg" p
  }
  deriving stock (Generic)

deriving stock instance ValidTypeTag tag p => Eq   (TypeFunArgF tag p)
deriving stock instance ValidTypeTag tag p => Show (TypeFunArgF tag p)
deriving stock instance ValidTypeTag tag p => Ord  (TypeFunArgF tag p)

-- | Signature of a function type
type TypeFunSig p = FunSig (TypeFunArg p) (Type p)

-- | Map 'TypeF's from one tag to another
mapTypeF :: forall tag tag' p.
     -- | What to do when encountering a typedef reference.
     (TypedefRefF tag p -> TypeF tag' p)
     -- | What to do when encountering a type qualifier.
  -> (TypeQualifierF tag p -> TypeF tag p -> TypeF tag' p)
     -- | What to do when encountering a macro type reference.
  -> (TypeMacroRefF tag p -> TypeF tag' p)
  -- | What to do when encountering an enum reference.
  -> (TypeEnumRefF tag p -> TypeF tag' p)
  -> TypeF tag  p
  -> TypeF tag' p
mapTypeF fTypedefRef fQual fMacroRef fEnumRef = go
  where
    go :: TypeF tag p -> TypeF tag' p
    go ty = case ty of
      TypePrim pt           -> TypePrim pt
      TypeComplex pt        -> TypeComplex pt
      TypeRef declId        -> TypeRef declId
      TypeEnum ref          -> fEnumRef ref
      TypeMacro ref         -> fMacroRef ref
      TypeTypedef ref       -> fTypedefRef ref
      TypePointers n t      -> TypePointers n $ go t
      TypeConstArray n t    -> TypeConstArray n $ go t
      TypeIncompleteArray t -> TypeIncompleteArray (go t)
      TypeFun sig           -> TypeFun (bimap goTypeFunArg go sig)
      TypeVoid              -> TypeVoid
      TypeBlock t           -> TypeBlock (go t)
      TypeQual q t          -> fQual q t

    goTypeFunArg :: TypeFunArgF tag p -> TypeFunArgF tag' p
    goTypeFunArg arg = TypeFunArgF {
          typ = go arg.typ
        , ann = arg.ann
        }

{-------------------------------------------------------------------------------
  Qualifiers
-------------------------------------------------------------------------------}

data TypeQual =
    QualConst
  deriving stock (Eq, Generic, Ord, Show)

{-------------------------------------------------------------------------------
  References
-------------------------------------------------------------------------------}

-- | A reference (by name) to another type, annotated with an underlying type
--
-- Reference types include:
--
-- * struct reference
-- * union reference
-- * enum reference
-- * typedef reference
-- * macro typedef reference
--
-- Any of them can refer to a declaration that an external binding replaces
-- (see 'DeclRef'). The underlying type is then still what that declaration
-- stands for.
--
-- See 'TypedefRef' for examples.
data Ref a (p :: Pass) = Ref {
    -- | The reference type: a name
    --
    -- NOTE: strictness annotations help GHC infer redundant pattern matches
    name :: !a
    -- | The underlying type.
    --
    -- NOTE: the underlying type can arbitrarily reference other types,
    -- including references that we have not parsed, mangled, modified, resolved
    -- (binding specs), etc.  Use the underlying type with care!
  , underlying :: Type p
  }
  deriving stock (Eq, Generic, Ord, Show)

-- | @enum@ reference
--
-- > enum E : u_int { e };
-- > extern enum E x;
--
-- The type of the global variable @x@ is roughly:
--
-- > Ref { name = RefLocal "E", underlying = TypePrim u_int }
type EnumRef p = Ref (RefId p) p

-- | A reference to a macro use site.
--
-- Structurally similar to 'Ref' but the 'underlying' field is driven by the
-- 'MacroUnderlying' associated type family, so it can be a placeholder (@()@)
-- during the
-- 'HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass.ReparseMacroExpansions'
-- pass and the real @'Type' p@ after the pass is finished.
--
-- For example, if we have this C code:
--
-- > #define T int
-- > extern T x;
--
-- The type of the global variable @x@ is roughly:
--
-- > MacroRef { name = RefLocal macroIdOfT, underlying = TypePrim int }
data MacroRef p = MacroRef {
    name       :: !(DeclRef (ExtBinding p) (MacroId p))
  , underlying :: !(MacroUnderlying p)
  }
  deriving stock (Generic)

deriving stock instance
     (Eq (ExtBinding p), Eq (MacroId p), Eq (MacroUnderlying p))
  => Eq (MacroRef p)
deriving stock instance
     (Ord (ExtBinding p), Ord (MacroId p), Ord (MacroUnderlying p))
  => Ord (MacroRef p)
deriving stock instance
     (Show (ExtBinding p), Show (MacroId p), Show (MacroUnderlying p))
  => Show (MacroRef p)

-- | @typedef@ reference
--
-- For example, if we have this C code:
--
-- > typedef int T;
-- > extern T x;
--
-- The type of the global variable @x@ is roughly:
--
-- > Ref { name = RefLocal "T", underlying = TypePrim int }
--
-- If an external binding replaces @T@, the name is 'RefExt' with that binding,
-- and the underlying type is still @TypePrim int@.
type TypedefRef p = Ref (RefId p) p

-- | A reference to an anonymous struct or union
newtype AnonRef p = AnonRef (RefId p)

anonRefType :: AnonRef p -> Type p
anonRefType (AnonRef ref) = TypeRef ref

deriving stock instance (Eq (Id p), Eq (ExtBinding p)) => Eq (AnonRef p)
deriving stock instance (Show (Id p), Show (ExtBinding p)) => Show (AnonRef p)

{-------------------------------------------------------------------------------
  Normal forms

  Trees That Grow, but used as Trees That Shrink. Setting these type families to
  'Void' makes it impossible to construct or match on some of the constructors
  in the 'TypeF' datatype.
-------------------------------------------------------------------------------}

data TypeTag =
    -- | Full C type, includes all C type constructs
    Full
    -- | No @typedef@s, macro-defined types, or @enum@s
    --
    -- A 'TypeRef' stays, also when an external binding replaces the
    -- declaration that it refers to.
  | Erased
    -- | All sugar (typedefs and qualifiers like @const@) removed
  | Canonical

  | NoMacro

type FullType      = TypeF Full
type ErasedType    = TypeF Erased
type CanonicalType = TypeF Canonical
type NoMacroType   = TypeF NoMacro

-- | Normal forms of types
class ( PassAnn        p
      , PassExtBinding p
      , PassId         p
      , PassMacro      p

      , Show (TypeEnumRefF tag p)
      , Eq   (TypeEnumRefF tag p)
      , Ord  (TypeEnumRefF tag p)

      , Show (TypeMacroRefF tag p)
      , Eq   (TypeMacroRefF tag p)
      , Ord  (TypeMacroRefF tag p)

      , Show (TypedefRefF tag p)
      , Eq   (TypedefRefF tag p)
      , Ord  (TypedefRefF tag p)

      , Show (TypeQualifierF tag p)
      , Eq   (TypeQualifierF tag p)
      , Ord  (TypeQualifierF tag p)
      ) => ValidTypeTag (tag :: TypeTag) (p :: Pass) where
  type family TypeEnumRefF       tag p :: Star
  type family TypeMacroRefF      tag p :: Star
  type family TypedefRefF        tag p :: Star
  type family TypeQualifierF     tag p :: Star

  enumRef :: Proxy '(tag, p) -> TypeEnumRefF tag p -> EnumRef p
  macroRef :: Proxy '(tag, p) -> TypeMacroRefF tag p -> MacroRef p
  typedefRef :: Proxy '(tag, p) -> TypedefRefF tag p -> TypedefRef p
  qualifier :: Proxy '(tag, p) -> TypeQualifierF tag p -> TypeQual

instance (
      PassAnn        p
    , PassExtBinding p
    , PassId         p
    , PassMacro      p
    ) => ValidTypeTag Full p where
  type instance TypeEnumRefF       Full p = EnumRef p
  type instance TypeMacroRefF      Full p = MacroRef p
  type instance TypedefRefF        Full p = TypedefRef p
  type instance TypeQualifierF     Full p = TypeQual

  enumRef _ = id
  macroRef _ = id
  typedefRef _ = id
  qualifier _ = id

instance (
      PassAnn        p
    , PassExtBinding p
    , PassId         p
    , PassMacro      p
    ) => ValidTypeTag Erased p where
  type instance TypeEnumRefF       Erased p = Void
  type instance TypeMacroRefF      Erased p = Void
  type instance TypedefRefF        Erased p = Void
  type instance TypeQualifierF     Erased p = TypeQual

  enumRef _ = absurd
  macroRef _ = absurd
  typedefRef _ = absurd
  qualifier _ = id

instance (
      PassAnn        p
    , PassExtBinding p
    , PassId         p
    , PassMacro      p
    ) => ValidTypeTag Canonical p where
  type instance TypeEnumRefF       Canonical p = Void
  type instance TypeMacroRefF      Canonical p = Void
  type instance TypedefRefF        Canonical p = Void
  type instance TypeQualifierF     Canonical p = Void

  enumRef _ = absurd
  macroRef _ = absurd
  typedefRef _ = absurd
  qualifier _ = absurd

instance (
      PassAnn        p
    , PassExtBinding p
    , PassId         p
    , PassMacro      p
    ) => ValidTypeTag NoMacro p where
  type instance TypeEnumRefF   NoMacro p = EnumRef p
  type instance TypeMacroRefF  NoMacro p = Void
  type instance TypedefRefF    NoMacro p = TypedefRef p
  type instance TypeQualifierF NoMacro p = TypeQual

  enumRef _ = id
  macroRef _ = absurd
  typedefRef _ = id
  qualifier _ = id

{-------------------------------------------------------------------------------
  Pattern synonyms for safe pointer handling
-------------------------------------------------------------------------------}

-- | Bidirectional pattern synonym for N layers of pointer indirection
--
-- This pattern can be used both for matching and construction.
--
-- Examples (matching):
--   * @TypePointers 1 inner@ matches @TypeUnsafePointer inner@
--   * @TypePointers 2 inner@ matches @TypeUnsafePointer (TypeUnsafePointer inner)@
--   * @TypePointers 3 inner@ matches @TypeUnsafePointer (TypeUnsafePointer (TypeUnsafePointer inner))@
--
-- Examples (construction):
--   * @TypePointers 1 someType@ creates @TypeUnsafePointer someType@
--   * @TypePointers 2 someType@ creates @TypeUnsafePointer (TypeUnsafePointer someType)@
--
-- The inner type can be anything (TypeFun, TypeRef, TypePrim, etc.).
pattern TypePointers :: Int -> TypeF tag p -> TypeF tag p
pattern TypePointers n inner <- (stripPointersF -> Just (n, inner))
  where
    TypePointers n inner = buildPointersF n inner

-- | Helper for 'TypePointers' pattern synonym (matching direction)
--
-- Strips all pointer layers and returns the count and inner type.  Returns
-- 'Nothing' if there are no pointer layers.
stripPointersF :: TypeF tag p -> Maybe (Int, TypeF tag p)
stripPointersF = go 0
  where
    go :: Int -> TypeF tag p -> Maybe (Int, TypeF tag p)
    go !n (TypeUnsafePointer inner) = go (n + 1) inner
    go !n inner
      | n > 0     = Just (n, inner)
      | otherwise = Nothing

-- | Helper for 'TypePointers' pattern synonym (construction direction)
--
-- Builds N layers of pointers around an inner type.
buildPointersF :: Int -> TypeF tag p -> TypeF tag p
buildPointersF n inner
  | n <= 0    = inner
  | otherwise = TypeUnsafePointer (buildPointersF (n - 1) inner)

-- | COMPLETE pragma to ensure exhaustiveness checking works
--
-- This tells GHC that pattern matching on these patterns (instead of the raw
-- @TypeUnsafePointer@) is complete and exhaustive.
{-# COMPLETE
       TypePrim
     , TypeComplex
     , TypeRef
     , TypeEnum
     , TypeMacro
     , TypeTypedef
     , TypePointers
     , TypeConstArray
     , TypeIncompleteArray
     , TypeFun
     , TypeVoid
     , TypeBlock
     , TypeQual
  #-}

_completePragmaCoversAllCases :: TypeF tag p -> ()
_completePragmaCoversAllCases = \case
    TypePrim{}            -> ()
    TypeComplex{}         -> ()
    TypeRef{}             -> ()
    TypeEnum{}            -> ()
    TypeMacro{}           -> ()
    TypeTypedef{}         -> ()
    TypeUnsafePointer{}   -> ()
    TypeConstArray{}      -> ()
    TypeIncompleteArray{} -> ()
    TypeFun{}             -> ()
    TypeVoid{}            -> ()
    TypeBlock{}           -> ()
    TypeQual{}            -> ()

{-------------------------------------------------------------------------------
  Computing normal forms
-------------------------------------------------------------------------------}

-- | Normal-form computation.
--
-- Normalization recurses into 'MacroRef.underlying', which only makes sense if
-- 'MacroUnderlying p ~ Type p'. During the
-- 'HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass.ReparseMacroExpansions'
-- pass, the 'MacroUnderlying' is temporarily set to @()@.
class Normalize tag tag' where
  normalize :: (
      MacroUnderlying p ~ Type p
    ) => TypeF tag p -> TypeF tag' p

instance Normalize tag tag where
  normalize = id

-- | Erase @typedef@s
--
-- The algorithm to erase @typedef@s is simple.  Replace any references to
-- @typedef@s we find by the definitions of these @typedef@s.  The @typedef@
-- definitions that we inline this way can contain references to other
-- @typedef@s, but they can not construct infinitely long types, so this
-- algorithm will terminate sooner or later.  In practice, @typedef@ \"chains\"
-- are probably not that long, so we do not expect this algorithm to have
-- problematic performance.
instance Normalize Full Erased where
  normalize :: forall p.
       MacroUnderlying p ~ Type p
    => TypeF Full p
    -> TypeF Erased p
  normalize = mapTypeF fTypedefRef fQual fMacroRef fEnumRef
    where
      fTypedefRef :: TypedefRef p -> TypeF Erased p
      fTypedefRef ref = normalize ref.underlying

      fQual :: TypeQual -> TypeF Full p -> TypeF Erased p
      fQual qual typ = TypeQual qual $ normalize typ

      fMacroRef :: MacroRef p -> TypeF Erased p
      fMacroRef ref = normalize ref.underlying

      fEnumRef :: EnumRef p -> TypeF Erased p
      fEnumRef ref = normalize ref.underlying

instance Normalize Erased Canonical where
  normalize = mapTypeF absurd fQual absurd absurd
    where
      fQual ::
           MacroUnderlying p ~ Type p
        => TypeQual
        -> TypeF Erased p
        -> TypeF Canonical p
      fQual _qual typ = normalize typ

instance Normalize Full Canonical where
  normalize = getCanonicalType . getErasedType

instance Normalize Full NoMacro where
  normalize :: forall p.
       MacroUnderlying p ~ Type p
    => TypeF Full p
    -> TypeF NoMacro p
  normalize = mapTypeF fTypedefRef fQual fMacroRef fEnumRef
    where
      fTypedefRef :: TypedefRef p -> TypeF NoMacro p
      fTypedefRef ref = TypeTypedef ref

      fQual :: TypeQual -> TypeF Full p -> TypeF NoMacro p
      fQual qual typ = TypeQual qual $ normalize typ

      fMacroRef :: MacroRef p -> TypeF NoMacro p
      fMacroRef ref = normalize ref.underlying

      fEnumRef :: EnumRef p -> TypeF NoMacro p
      fEnumRef ref = TypeEnum ref

getCanonicalType ::
     (Normalize tag Canonical, MacroUnderlying p ~ Type p)
  => TypeF tag p
  -> CanonicalType p
getCanonicalType = normalize

getErasedType ::
     (Normalize tag Erased, MacroUnderlying p ~ Type p)
  => TypeF tag p
  -> ErasedType p
getErasedType = normalize

getNoMacroType ::
     (Normalize tag NoMacro, MacroUnderlying p ~ Type p)
  => TypeF tag p
  -> NoMacroType p
getNoMacroType = normalize

{-------------------------------------------------------------------------------
  Queries
-------------------------------------------------------------------------------}

-- | Get the outermost function type
--
-- Looks through pointers, arrays, blocks and qualifiers, but not through
-- typedefs or other references. There is at most one: only function types
-- have more than one child type.
getOutermostFunType :: Type p -> Maybe (TypeFunSig p)
getOutermostFunType = fmap snd . splitOutermostFunType

{-------------------------------------------------------------------------------
  Indirections
-------------------------------------------------------------------------------}

-- | A layer of a type between the type and the function type inside it
data Indirection =
    -- | One or more pointers
    Pointers Int
  | ConstArray Natural
  | IncompleteArray
  | Block
  | Qual TypeQual
  deriving stock (Eq, Generic, Show)

-- | Split off the outermost function type (see 'getOutermostFunType')
--
-- Returns the indirections that lead to it, outermost first.
splitOutermostFunType ::
     forall p.
     Type p
  -> Maybe ([Indirection], TypeFunSig p)
splitOutermostFunType = \case
    -- interesting case
    TypeFun sig -> Just ([], sig)

    -- recursive cases
    TypePointers n t      -> through (Pointers n)    t
    TypeConstArray n t    -> through (ConstArray n)  t
    TypeIncompleteArray t -> through IncompleteArray t
    TypeBlock t           -> through Block           t
    TypeQual q t          -> through (Qual q)        t

    -- primitive cases
    TypePrim{}    -> Nothing
    TypeComplex{} -> Nothing
    TypeVoid{}    -> Nothing

    -- sugar cases
    TypeRef{}        -> Nothing
    TypeEnum{}       -> Nothing
    TypeMacro{}      -> Nothing
    TypeTypedef{}    -> Nothing
  where
    through ::
         Indirection
      -> Type p
      -> Maybe ([Indirection], TypeFunSig p)
    through indirection t = first (indirection :) <$> splitOutermostFunType t

-- | Wrap a type in indirections, outermost first
--
-- Inverse of 'splitOutermostFunType'.
applyIndirections :: [Indirection] -> Type p -> Type p
applyIndirections indirections ty = foldr apply ty indirections
  where
    apply :: Indirection -> Type p -> Type p
    apply = \case
      Pointers n      -> TypePointers n
      ConstArray n    -> TypeConstArray n
      IncompleteArray -> TypeIncompleteArray
      Block           -> TypeBlock
      Qual q          -> TypeQual q

{-------------------------------------------------------------------------------
  Reductions
-------------------------------------------------------------------------------}

-- TODO <https://github.com/well-typed/hs-bindgen/issues/2376>: possibly use a
-- better return type that dinstinguishes bewteen:
-- * Failed to lookup an identifier
-- * Looked up an identifier but it did not resolve to a type declaration
-- * Success
type TypeLookup p = Id p -> Maybe (Type p)

-- | Desugar a type by erasing typedefs and macro types
--
-- TODO <https://github.com/well-typed/hs-bindgen/issues/2376>: possibly use a
-- better result type that dinstinguishes bewteen:
-- * Failed to desugar (parts of) the input type
-- * Succeeded to desugar the input type fully
desugar ::
     forall p. PassMacro p
  => TypeLookup p
  -> Type p
  -> Type p
desugar lu = go
  where
    p :: Proxy p
    p = Proxy

    -- A declaration that an external binding replaces stays: the binding is
    -- defined elsewhere ('RefExt')
    lookupRef :: RefId p -> Maybe (Type p)
    lookupRef = \case
      RefLocal declId -> lu declId
      RefExt _        -> Nothing

    go :: Type p -> Type p
    go = \case
      -- Interesting cases: references
      ty@(TypeRef     ref) -> fromMaybe ty $ lookupRef ref
      ty@(TypeMacro   ref) -> fromMaybe ty $ lookupRef (macroIdId p <$> ref.name)

      -- TODO <https://github.com/well-typed/hs-bindgen/issues/2376>: remove
      -- these types of references in favor of TypRef
      ty@(TypeTypedef ref) -> fromMaybe ty $ lookupRef ref.name
      ty@TypeEnum{}        -> ty


      -- Recursive cases
      TypePointers   n    ty -> TypePointers   n    (go ty)
      TypeConstArray n    ty -> TypeConstArray n    (go ty)
      TypeIncompleteArray ty -> TypeIncompleteArray (go ty)
      TypeBlock           ty -> TypeBlock           (go ty)
      TypeQual       qual ty -> TypeQual       qual (go ty)

      TypeFun sig -> TypeFun (bimap (desugarArg lu) go sig)

      -- Base cases
      TypePrim    pty -> TypePrim    pty
      TypeComplex pty -> TypeComplex pty
      TypeVoid        -> TypeVoid

desugarArg ::
     forall p. PassMacro p
  => TypeLookup p
  -> TypeFunArg p
  -> TypeFunArg p
desugarArg lu arg = TypeFunArgF {
      typ = desugar lu arg.typ
    , ann = arg.ann
    }

dequalify :: Type p -> Type p
dequalify = go
  where
    go :: Type p -> Type p
    go = \case
      -- Interesting case: qualifiers
      TypeQual _ ty -> go ty

      -- Base cases: references
      ty@TypeRef{}        -> ty
      ty@TypeMacro{}      -> ty

      -- TODO <https://github.com/well-typed/hs-bindgen/issues/2376>: remove
      -- these types of references in favor of TypRef
      ty@TypeTypedef{} -> ty
      ty@TypeEnum{}    -> ty

      -- Recursive cases
      TypePointers   n    ty -> TypePointers   n    (go ty)
      TypeConstArray n    ty -> TypeConstArray n    (go ty)
      TypeIncompleteArray ty -> TypeIncompleteArray (go ty)
      TypeBlock           ty -> TypeBlock           (go ty)

      TypeFun sig -> TypeFun (bimap dequalifyArg go sig)

      -- Base cases
      TypePrim    pty -> TypePrim    pty
      TypeComplex pty -> TypeComplex pty
      TypeVoid        -> TypeVoid

dequalifyArg :: TypeFunArg p -> TypeFunArg p
dequalifyArg arg = TypeFunArgF {
      typ = dequalify arg.typ
    , ann = arg.ann
    }

{-------------------------------------------------------------------------------
  Classification: simple classifiers
-------------------------------------------------------------------------------}

-- | Is the type @void@, possibly qualified?
--
-- Does not see through typedefs.
isVoid :: Type p -> Bool
isVoid = \case
    TypeVoid     -> True
    TypeQual _ t -> isVoid t
    _otherwise   -> False

-- | Is the canonical type a complex type?
isCanonicalTypeComplex ::
     (Normalize tag Canonical, MacroUnderlying p ~ Type p)
  => TypeF tag p
  -> Bool
isCanonicalTypeComplex ty =
    case getCanonicalType ty of
      TypeComplex{} -> True
      _otherwise    -> False

-- | Is the canonical type a function type?
isCanonicalTypeFunction ::
     (Normalize tag Canonical, MacroUnderlying p ~ Type p)
  => TypeF tag p
  -> Bool
isCanonicalTypeFunction ty =
    case getCanonicalType ty of
      TypeFun{} -> True
      _         -> False

-- | Is the canonical type a struct type?
--
-- Also when an external binding replaces the struct.
isCanonicalTypeStruct :: forall tag p.
     ( Normalize tag Canonical
     , PassId p
     , PassExtBinding p
     , MacroUnderlying p ~ Type p
     )
  => TypeF tag p -> Bool
isCanonicalTypeStruct ty =
    case getCanonicalType ty of
      TypeRef ref ->
        refNameKind (Proxy @p) ref == C.NameKindTagged C.TagKindStruct
      _otherwise  -> False

-- | Is the canonical type a union type?
--
-- Also when an external binding replaces the union.
isCanonicalTypeUnion :: forall tag p.
     ( Normalize tag Canonical
     , PassId p
     , PassExtBinding p
     , MacroUnderlying p ~ Type p
     )
  => TypeF tag p -> Bool
isCanonicalTypeUnion ty =
    case getCanonicalType ty of
      TypeRef ref ->
        refNameKind (Proxy @p) ref == C.NameKindTagged C.TagKindUnion
      _otherwise  -> False

-- | Is the canonical type an array type?
isCanonicalTypeArray ::
     (Normalize tag Canonical, MacroUnderlying p ~ Type p)
  => TypeF tag p
  -> Bool
isCanonicalTypeArray ty =
    case getCanonicalType ty of
      TypeConstArray{}   -> True
      TypeIncompleteArray{} -> True
      _                     -> False

-- | Is the erased type @const@-qualified?
isErasedTypeConstQualified ::
     (Normalize tag Erased, MacroUnderlying p ~ Type p)
  => TypeF tag p
  -> Bool
isErasedTypeConstQualified ty =
    case getErasedType ty of
      -- Types can be directly @const@-qualified,
      TypeQual QualConst _ -> True

      -- but arrays are also @const@-qualified if their element type is. Note
      -- that elements of arrays can themselves be arrays, hence we recurse into
      -- the array element type.
      TypeConstArray _    ty' -> isErasedTypeConstQualified ty'
      TypeIncompleteArray ty' -> isErasedTypeConstQualified ty'

      -- And otherwise, the type is not considered to be @const@-qualified.
      _ -> False

{-------------------------------------------------------------------------------
  CoercePass
-------------------------------------------------------------------------------}

-- NOTE: types do not contain 'ScopedName's, so unlike most other 'CoercePass'
-- instances this one carries no @ScopedName p ~ ScopedName p'@ constraint. This
-- lets us reindex types across passes that change 'ScopedName' (e.g.
-- 'HsBindgen.Frontend.Pass.MangleNames.IsPass.CreateNames').
instance (
      CoercePassId p p'
    , CoercePassMacroId p p'
    , CoercePassMacroUnderlying p p'
    , CoercePassAnn "TypeFunArg" p p'
    , ExtBinding p ~ ExtBinding p'
    ) => CoercePass Type p p' where
  coercePass = \case
      TypePrim prim           -> TypePrim prim
      TypeRef ref             -> TypeRef (goId <$> ref)
      TypeEnum ref            -> TypeEnum (Ref (goId <$> ref.name) (coercePass ref.underlying))
      TypeMacro ref           -> TypeMacro (MacroRef (goMacroId <$> ref.name) (goMacroUnderlying ref.underlying))
      TypeTypedef ref         -> TypeTypedef (Ref (goId <$> ref.name) (coercePass ref.underlying))
      TypePointers n typ      -> TypePointers n (coercePass typ)
      TypeFun sig             -> TypeFun (coerceTypeFunSig sig)
      TypeVoid                -> TypeVoid
      TypeConstArray n typ    -> TypeConstArray n (coercePass typ)
      TypeIncompleteArray typ -> TypeIncompleteArray (coercePass typ)
      TypeBlock typ           -> TypeBlock (coercePass typ)
      TypeQual qual typ       -> TypeQual qual (coercePass typ)
      TypeComplex prim        -> TypeComplex prim
    where
      goId :: Id p -> Id p'
      goId = coercePassId (Proxy @'(p, p'))

      goMacroId :: MacroId p -> MacroId p'
      goMacroId = coercePassMacroId (Proxy @'(p, p'))

      goMacroUnderlying :: MacroUnderlying p -> MacroUnderlying p'
      goMacroUnderlying = coercePassMacroUnderlying (Proxy @'(p, p'))

instance (
      CoercePassId p p'
    , ExtBinding p ~ ExtBinding p'
    ) => CoercePass AnonRef p p' where
  coercePass (AnonRef ref) = AnonRef (coercePassId (Proxy @'(p, p')) <$> ref)

-- NOTE: see the 'CoercePass Type' instance for why there is no
-- @ScopedName p ~ ScopedName p'@ constraint here.
instance (
      CoercePassId p p'
    , CoercePassMacroId p p'
    , CoercePassMacroUnderlying p p'
    , CoercePassAnn "TypeFunArg" p p'
    , ExtBinding p ~ ExtBinding p'
    ) => CoercePass TypeFunArg p p' where
  coercePass arg = TypeFunArgF {
        typ = coercePass arg.typ
      , ann = coercePassAnn (Proxy @'("TypeFunArg", p, p')) arg.ann
      }

-- | Coerce the signature of a function type
coerceTypeFunSig ::
     (CoercePass TypeFunArg p p', CoercePass Type p p')
  => TypeFunSig p
  -> TypeFunSig p'
coerceTypeFunSig = bimap coercePass coercePass
