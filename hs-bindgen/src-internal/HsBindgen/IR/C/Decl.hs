-- | C declarations
--
-- This module should only be used within the @HsBindgen.IR@ hierarchy.  From
-- outside the @HsBindgen.IR@ hierarchy, "HsBindgen.IR.C" should be used.
--
-- Within @HsBindgen.IR@, all modules aside from "HsBindgen.IR.C" should import
-- this module qualified for consistency.
--
-- > import HsBindgen.IR.C.Decl qualified as C
module HsBindgen.IR.C.Decl (
    -- * Declarations
    Decl(..)
  , Deprecation(..)
  , EnclosingRef(..)
  , DeclInfo(..)
  , DeclaredAs(..)
  , DeclOrigin(..)
  , HeaderInfo(..)
  , FieldInfo(..)
  , DeclKind(..)
  , coercePassDeclWith
  , Opaque(..)
  , OpaqueSize(..)
  , Struct(..)
  , Flam(..)
  , flamStructField
  , traverseFlamField
  , mapFlamField
  , Union(..)

  , Typedef(..)
  , TypedefType(..)
  , classifyTypedef
  , typedefType
  , traverseTypedefType
  , Enum(..)
  , EnumConstant(..)
  , UntaggedEnumConstant(..)
  , Function(..)
  , FunctionArg(..)
  , FunctionRes(..)
  , typeOfFunction
  , typeOfFunctionArg
  , FunctionAttributes(..)
  , FunctionPurity(..)
  , decideFunctionPurity
  , Global(..)
    -- ** Fields
  , Field(..)
  , mapField
  , mapMField
  , elimField
  , RegularField(..)
  , ImplicitField(..)
  , IndirectField(..)
  , FieldAvailability(..)
    -- ** Comments
  , Comment(..)
  , CommentRef(..)
  ) where

import Prelude hiding (Enum)
import Prelude qualified as P

import GHC.Records (HasField (getField))

import Clang.HighLevel.Types

import HsBindgen.Imports
import HsBindgen.IR.C.DeclPath qualified as C
import HsBindgen.IR.C.HashIncludeArg qualified as C
import HsBindgen.IR.C.Naming qualified as C
import HsBindgen.IR.C.Type qualified as C
import HsBindgen.IR.FunSig
import HsBindgen.IR.Pass
import HsBindgen.Macro.Type qualified as Macro

import Doxygen.Parser.Types qualified as Doxy

{-------------------------------------------------------------------------------
  Declarations

  NOTE: Struct and union fields, as well as enum constants, have their /own/
  'SingleLoc' (in addition to the 'SingleLoc' of the enclosing declaration).
-------------------------------------------------------------------------------}

data Decl l (p :: Pass) = Decl {
      info      :: DeclInfo
    , id        :: Id p
    , comment   :: CommentDecl p
    , enclosing :: [EnclosingRef p]
    , kind      :: DeclKind l p
    , ann       :: Ann "Decl" p
    }
  deriving stock (Generic)

-- | Is the declaration deprecated on the target platform?
data Deprecation =
    NotDeprecated
    -- | May result in a compilation error
  | Deprecated
  deriving stock (Bounded, Eq, Generic, Ord, P.Enum, Show)

-- | Reference to enclosing declaration
data EnclosingRef p =
    EnclosingRef (Id p)
    -- | The enclosing declaration has no Haskell name: it is not active in
    -- @MangleNames@, or name mangling failed on it
  | UnresolvedEnclosingRef C.DeclId

deriving stock instance (Eq   (Id p)) => Eq   (EnclosingRef p)
deriving stock instance (Ord  (Id p)) => Ord  (EnclosingRef p)
deriving stock instance (Show (Id p)) => Show (EnclosingRef p)

data DeclInfo = DeclInfo{
      loc           :: SingleLoc C.DeclPath
    -- | Source order index
    --
    -- The position of this declaration in /source order/ (roughly, how
    -- declarations appear in the C source; see the orderings in
    -- "HsBindgen.Frontend.DeclDB"), starting at 0. Declarations with a
    -- lower index come before those with a higher index. Populated only with
    -- Clang version 20.1 or newer; 'Nothing' otherwise.
    , sourceOrderIndex :: Maybe Natural
    , origin        :: DeclOrigin
    , deprecation   :: Deprecation
    , declaredAs    :: DeclaredAs
    }
  deriving stock (Eq, Generic, Show)

-- | What the C source declares
--
-- The 'DeclKind' does not always tell: a declaration that is not active in the
-- "HsBindgen.Frontend.DeclDB" has none, and a typedef that a binding
-- specification makes opaque is a 'DeclOpaque'.
data DeclaredAs =
    DeclaredTypedef
    -- | Anything but a typedef
  | DeclaredOther
  deriving stock (Eq, Generic, Show)

-- | Where a declaration comes from
data DeclOrigin =
    -- | A header, possibly included transitively by a main header
    FromHeader HeaderInfo

    -- | A @#define@ root directive (see "HsBindgen.Frontend.RootHeader")
  | FromRootDirective

    -- | A @-D@ Clang option
  | FromCommandLine
  deriving stock (Show, Eq, Generic)

data HeaderInfo = HeaderInfo{
      -- | User-specified headers that provide the declaration
      --
      -- Note that the declaration may not be in this header directly, but in
      -- one of its (transitive) includes.
      mainHeaders :: NonEmpty C.HashIncludeArg

      -- | @#include@ argument used to include the file where the declaration is
      -- actually declared
    , includeArg :: C.HashIncludeArg

      -- | Raw macro used as a @#include@ argument, when applicable
      --
      -- For example, @#include FOO@ would record the macro text @FOO@ here.
    , includeMacroArg :: Maybe Text
    }
  deriving stock (Show, Eq, Generic)

data FieldInfo (p :: Pass) = FieldInfo {
      loc     :: SingleLoc C.DeclPath
    , name    :: ScopedName p
    , comment :: CommentDecl p
    }
  deriving stock (Generic)

data DeclKind l p =
    DeclStruct (Struct p)
  | DeclUnion (Union p)
  | DeclTypedef (Typedef p)
  | DeclEnum (Enum p)
    -- | Untagged Enum Constant
    --
    -- Represents individual constants from an untagged enum (e.g., @enum { FOO, BAR }@)
    -- as separate pattern synonym declarations.
  | DeclUntaggedEnumConstant (UntaggedEnumConstant p)
    -- | Opaque type
    --
    -- When parsing, a C @struct@, @union@, or @enum@ may be opaque.  Users may
    -- specify any kind of type to be opaque using a prescriptive binding
    -- specification, however, including @typedef@ types.
  | DeclOpaque (Opaque p)
  | DeclMacro (MacroBody p l)
  | DeclFunction (Function p)
    -- | A global variable, whether it be declared @extern@, @static@ or neither.
  | DeclGlobal (Global p)

data Opaque (p :: Pass) = Opaque {
      -- | Size and alignment, when known
      --
      -- Known when a /complete/ C type is given the @emptydata@
      -- representation; 'Nothing' when the type is genuinely opaque in C (e.g.
      -- a forward declaration).
      size      :: Maybe OpaqueSize
      -- | Instances of the generated type
    , instances :: Instances p
    }
  deriving stock (Generic)

-- | Size and alignment of an opaque type, when known
--
-- A complete C type given the @emptydata@ representation retains its size and
-- alignment here, which is what enables generating a @StaticSize@ instance for
-- the otherwise field-less Haskell type.
data OpaqueSize = OpaqueSize {
      sizeof    :: Int
      -- | See the alignment of t'Struct'
    , alignment :: Int
    }
  deriving stock (Show, Eq, Generic)

data Struct (p :: Pass) = Struct {
      sizeof    :: Int
      -- | Alignment in bytes
      --
      -- From @MangleNames@ on, at least the alignment of the typedef squashed
      -- into this type, if any.
    , alignment :: Int
    , fields    :: [Field p]
    , flam      :: Flam p
      -- | Instances of the generated type (@S_Aux@ if the struct has a FLAM)
    , instances :: Instances p
    , ann       :: Ann "Struct" p
    }
  deriving stock (Generic)

-- | The flexible array member (FLAM) of a struct, if any
--
-- A C struct may end in a flexible array member, e.g.
--
-- > struct foo { size_t len; char data[]; };
--
-- When a FLAM is present we generate an auxiliary type for the struct, and the
-- 'Flam' constructor bundles the element-type field together with the auxiliary
-- type-constructor name that code generation requires. That name is only
-- available once the name mangler has run (it is 'NoAnn' at earlier passes), so
-- carrying it /inside/ the constructor ties name creation to the FLAM itself:
-- the backend can never disagree with the name mangler over whether a name was
-- minted (see <https://github.com/well-typed/hs-bindgen/issues/1925>).
data Flam (p :: Pass) =
    NoFlam
  | Flam (RegularField p) (Ann "Flam" p)
  deriving stock (Generic)

-- | The element-type field of a FLAM, if present
flamStructField :: Flam p -> Maybe (RegularField p)
flamStructField = \case
    NoFlam   -> Nothing
    Flam f _ -> Just f

-- | Traverse the element-type field of a FLAM, preserving its annotation
traverseFlamField ::
     (Applicative f, Ann "Flam" p ~ Ann "Flam" p')
  => (RegularField p -> f (RegularField p'))
  -> Flam p
  -> f (Flam p')
traverseFlamField f = \case
    NoFlam       -> pure NoFlam
    Flam fld ann -> (\fld' -> Flam fld' ann) <$> f fld

-- | Map over the element-type field of a FLAM, preserving its annotation
mapFlamField ::
     (Ann "Flam" p ~ Ann "Flam" p')
  => (RegularField p -> RegularField p')
  -> Flam p
  -> Flam p'
mapFlamField f = \case
    NoFlam       -> NoFlam
    Flam fld ann -> Flam (f fld) ann

data Union (p :: Pass) = Union {
      sizeof    :: Int
      -- | See the alignment of t'Struct'
    , alignment :: Int
    , fields    :: [Field p]
    , instances :: Instances p
    , ann       :: Ann "Union" p
    }
  deriving stock (Generic)

data Typedef (p :: Pass) = Typedef {
      typ       :: TypedefType p
      -- | Alignment in bytes; C has none for a typedef of an incomplete type
      --
      -- An attribute can make it differ from the alignment of the underlying
      -- type: @typedef struct {..} foo __attribute__((aligned(16)))@.
    , alignment :: Maybe Int
    , instances :: Instances p
    , ann       :: Ann "Typedef" p
    }
  deriving stock (Generic)

-- | The type of a typedef, classified by whether it has a function type
--
-- The classification decides whether the typedef gets an auxiliary newtype;
-- 'classifyTypedef' is its only source. The function types use 'C.Type' even
-- when 'Types' carries more, as in t'HsBindgen.IR.Translation.TranslatedTypes'.
data TypedefType (p :: Pass) =
    -- | Function type
    --
    -- > typedef int F(char);
    TypedefFun
      (C.TypeFunSig p)
      (Ann "TypedefFun" p)

    -- | Function type behind indirections
    --
    -- > typedef int (*P)(char);
    -- > typedef int (*A[3])(char);
    -- > typedef int (^B)(char);
    --
    -- The function type gets an auxiliary newtype.
  | TypedefFunIndirect
      (NonEmpty C.Indirection) -- ^ Outermost first
      (C.TypeFunSig p)
      (Instances p)            -- ^ Instances of the auxiliary newtype
      (Ann "TypedefFunIndirect" p)

    -- | Any other type
  | TypedefOther (Types p)
  deriving stock (Generic)

-- | Classify the type of a typedef
classifyTypedef ::
     ( Types p ~ C.Type p
     , Instances p ~ InstancesNotResolved
     , Ann "TypedefFun" p ~ NoAnn
     , Ann "TypedefFunIndirect" p ~ NoAnn
     )
  => C.Type p -> TypedefType p
classifyTypedef ty = case C.splitOutermostFunType ty of
    Just ([]    , sig) -> TypedefFun sig NoAnn
    Just (i : is, sig) ->
      TypedefFunIndirect (i :| is) sig InstancesNotResolved NoAnn
    Nothing            -> TypedefOther ty

-- | The type of a typedef
typedefType :: forall p. PassTypes p => TypedefType p -> C.Type p
typedefType = \case
    TypedefFun sig _ ->
      C.TypeFun sig
    TypedefFunIndirect indirections sig _ _ ->
      C.applyIndirections (toList indirections) (C.TypeFun sig)
    TypedefOther typ ->
      cType (Proxy @p) typ

-- | Traverse the types of a typedef, preserving its classification
traverseTypedefType ::
     ( Applicative f
     , Types p  ~ C.Type p
     , Types p' ~ C.Type p'
     , Instances p ~ Instances p'
     , Ann "TypedefFun" p ~ Ann "TypedefFun" p'
     , Ann "TypedefFunIndirect" p ~ Ann "TypedefFunIndirect" p'
     )
  => (C.TypeFunArg p -> f (C.TypeFunArg p'))
  -> (C.Type p -> f (C.Type p'))
  -> TypedefType p
  -> f (TypedefType p')
traverseTypedefType fArg fType = \case
    TypedefFun sig ann ->
      (\sig' -> TypedefFun sig' ann) <$> bitraverse fArg fType sig
    TypedefFunIndirect indirections sig insts ann ->
      (\sig' -> TypedefFunIndirect indirections sig' insts ann)
        <$> bitraverse fArg fType sig
    TypedefOther typ ->
      TypedefOther <$> fType typ

data Enum (p :: Pass) = Enum {
      -- | The underlying type: a primitive integer type, or a typedef of one if
      -- the enum fixes its underlying type (C23, e.g., @enum : uint8_t { A }@);
      -- from @ResolveBindingSpecs@ on, such a typedef may be an external
      -- binding
      typ       :: Types p
    , sizeof    :: Int
      -- | See the alignment of t'Struct'
    , alignment :: Int
      -- | From @ResolveInstances@ on, empty if the underlying type lacks the
      -- instances the pattern synonyms of the constants need
    , constants :: [EnumConstant p]
    , instances :: Instances p
    , ann       :: Ann "Enum" p
    }
  deriving stock (Generic)

data EnumConstant (p :: Pass) = EnumConstant {
      info  :: FieldInfo p
    , value :: Integer
    }
  deriving stock (Generic)

-- | Untagged Enum Constant
--
-- This represents an untagged enum constant (e.g., from @enum { FOO, BAR }@)
-- that will be rendered as a pattern synonym in Haskell (e.g., @pattern FOO :: CUInt@)
data UntaggedEnumConstant (p :: Pass) = UntaggedEnumConstant {
      -- | The underlying type of the enum (see @typ@ of 'Enum')
      typ       :: Types p
    , constant  :: EnumConstant p
    }
  deriving stock (Generic)

data Function (p :: Pass) = Function {
      sig   :: FunSig (FunctionArg p) (FunctionRes p)
    , attrs :: FunctionAttributes
    , ann   :: Ann "Function" p
    }
  deriving stock (Generic)

-- | Function argument
--
-- Separate types are used to represent function arguments in declarations and
-- function arguments in types ('TypeFunArg').
data FunctionArg (p :: Pass) = FunctionArg {
      name :: Maybe (ScopedName p)
    , typ  :: TypeFunArg p
    , ann  :: Ann "FunctionArg" p
    }
  deriving stock (Generic)

-- | Function result
data FunctionRes (p :: Pass) = FunctionRes {
      typ  :: Types p
    , ann  :: Ann "FunctionRes" p
    }
  deriving stock (Generic)

-- | Get the type of a function declaration
typeOfFunction :: forall p. PassTypes p => Function p -> C.Type p
typeOfFunction fun =
    C.TypeFun $ bimap typeOfFunctionArg typeOfFunctionRes fun.sig

-- | Get the type of a function argument
typeOfFunctionArg :: forall p. PassTypes p => FunctionArg p -> C.TypeFunArg p
typeOfFunctionArg functionArg = cTypeFunArg (Proxy @p) functionArg.typ

-- | Get the type of a function result
typeOfFunctionRes :: forall p. PassTypes p => FunctionRes p -> C.Type p
typeOfFunctionRes res = cType (Proxy @p) res.typ

-- | Function attributes specify properties for C functions
--
-- Function attributes may help the C compiler. In addition, @hs-bindgen@ can in
-- some cases modify the bindings it generates based on these function
-- attributes.
--
-- This type is an interpretation of the syntactic function attributes that are
-- put on C functions. For example, a C function can have multiple @pure@
-- and\/or @const@ attributes, but we interpret these attributes together as a
-- 'FunctionPurity', see 'decideFunctionPurity'.
data FunctionAttributes = FunctionAttributes {
      purity :: FunctionPurity
    }
  deriving stock (Eq, Generic, Ord, Show)

-- | The diagnosed purity of a C function determines whether to include 'IO' in
-- its foreign import.
data FunctionPurity =
    -- | C functions that are impure in the Haskell sense of the word.
    --
    -- C functions without a @const@ or @pure@ function attribute are
    -- Haskell-impure. They do not guarantee to return the same output for the
    -- same inputs. Foreign imports of such Haskell-impure functions can /not/
    -- omit the 'IO' in their return type.
    ImpureFunction
    -- | C functions that are pure in the Haskell sense of the word.
    --
    -- C functions with a @const@ function attribute are Haskell-pure. They
    -- always return the same output for the same inputs. Foreign imports of
    -- such Haskell-pure C functions can omit the 'IO' in their return type.
    --
    -- > int square (int) __attribute__ ((const));
    --
    -- As far as the @hs-bindgen@ authors are aware, @clang@\/@gcc@ do /not
    -- always/ diagnose whether C functions with a @const@ attribute satisfy all
    -- the requirements imposed by the attribute. If a C function has a @const@
    -- attribute when it should not, then it is arguably a bug in the C library
    -- and not in @hs-bindgen@.
    --
    -- If C functions have both @const@ and @pure@ attributes, then we always
    -- pick @const@ over @pure@, because @const@ is the stronger attribute of
    -- the two.
    --
    -- <https://gcc.gnu.org/onlinedocs/gcc/Common-Function-Attributes.html#index-const-function-attribute>
  | HaskellPureFunction
    -- | C functions that are pure in the C sense of the word.
    --
    -- C functions with a @pure@ function attribute are C-pure. C-pure is
    -- different from Haskell-pure, in that C-pure functions only return the
    -- same output for the same input as long as the /the state of the program
    -- observable by the C function did not change/. In the @hash@ example
    -- below, the observable state includes the contents of the input array
    -- itself. Such C-pure functions may read from pointers, and since the
    -- contents of pointers can change between invocations of the function,
    -- foreign imports of such C-pure C functions can /not/ omit the 'IO' in
    -- their return type.
    --
    -- > int hash (char *) __attribute__ ((pure));
    --
    -- Note that uses of a C-pure function can sometimes be safely encapsulated
    -- with @unsafePerformIO@ to obtain a Haskell-pure function. For example:
    --
    -- > unsafePerformIO $ withCString "abc" hash
    --
    -- As far as the @hs-bindgen@ authors are aware, @clang@\/@gcc@ do /not
    -- always/ diagnose whether C functions with a @pure@ attribute satisfy all
    -- the requirements imposed by the attribute. If a C function has a @pure@
    -- attribute when it should not, then it is arguably a bug in the C library
    -- and not in @hs-bindgen@.
    --
    -- If C functions have both @const@ and @pure@ attributes, then we always
    -- pick @const@ over @pure@, because @const@ is the stronger attribute of
    -- the two.
    --
    -- <https://gcc.gnu.org/onlinedocs/gcc/Common-Function-Attributes.html#index-pure-function-attribute>
  | CPureFunction
  deriving stock (Eq, Generic, Ord, Show)

decideFunctionPurity :: [FunctionPurity] -> FunctionPurity
decideFunctionPurity = foldr prefer ImpureFunction
  where
    prefer HaskellPureFunction _                   = HaskellPureFunction
    prefer _                   HaskellPureFunction = HaskellPureFunction
    prefer CPureFunction       _                   = CPureFunction
    prefer _                   CPureFunction       = CPureFunction
    prefer _                   _                   = ImpureFunction

    -- In case we add new constructors, this case expression throsw a compiler
    -- error, which should hopefully indicate to the reader that
    -- 'decideFunctionPurity' has to be updated.
    _coveredAllCases' = \case
      ImpureFunction -> ()
      HaskellPureFunction -> ()
      CPureFunction -> ()

data Global (p :: Pass) = Global {
      typ       :: Types p
      -- | Instances the getter of a @const@ global needs
    , instances :: Instances p
    , ann       :: Ann "Global" p
    }
  deriving stock (Generic)

{-------------------------------------------------------------------------------
  Fields
-------------------------------------------------------------------------------}

data Field p =
    FieldRegular  (RegularField p)
  | FieldImplicit (ImplicitField p)
  deriving stock (Generic)

instance HasField "info" (Field p) (FieldInfo p) where
  getField = elimField (.info) (.info)

instance (ty ~ Types p, PassTypes p) => HasField "typ" (Field p) ty where
  getField = elimField (.typ) (.typ)

instance HasField "offset" (Field p) Int where
  getField = elimField (.offset) (.offset)

instance HasField "width" (Field p) (Maybe Int) where
  getField = elimField (.width) (.width)

mapField ::
     (RegularField p -> RegularField p')
  -> (ImplicitField p -> ImplicitField p')
  -> Field p
  -> Field p'
mapField f g = \case
    FieldRegular  field -> FieldRegular  $ f field
    FieldImplicit field -> FieldImplicit $ g field

mapMField ::
     Monad m
  => (RegularField p -> m (RegularField p'))
  -> (ImplicitField p -> m (ImplicitField p'))
  -> Field p
  -> m (Field p')
mapMField f g = \case
    FieldRegular  field -> FieldRegular  <$> f field
    FieldImplicit field -> FieldImplicit <$> g field

elimField :: (RegularField p -> a) -> (ImplicitField p -> a) -> Field p -> a
elimField f g = \case
    FieldRegular  field -> f field
    FieldImplicit field -> g field

data RegularField p = RegularField {
      info      :: FieldInfo p
    , typ       :: Types p
      -- | Offset in bits
    , offset    :: Int
    , width     :: Maybe Int
      -- | Size in bytes; C has none for a bit-field or a flexible array member
    , size      :: Maybe Int
    , availability :: FieldAvailability
      -- | Whether we generate the value accessors of the field
    , accessors :: FieldAccessors p
    , ann       :: Ann "RegularField" p
    }
    deriving stock (Generic)

data ImplicitField p = ImplicitField {
      info      :: FieldInfo p
      -- | Implicit fields can only refer to anonymous structs or unions
    , typRef    :: AnonRef p
      -- | Offset in bits
    , offset    :: Int
      -- | Indirect fields that go via this implicit field
      --
      -- Indirect fields only exist via implicit fields. This is enforced
      -- statically by making indirect fields a sub-tree of an implicit field.
    , indirect  :: [IndirectField p]
      -- | Whether we generate the value accessors of the field
    , accessors :: FieldAccessors p
    , ann       :: Ann "ImplicitField" p
    }
    deriving stock (Generic)

-- | Implicit fields can only refer to anonymous structs or unions. Use the
-- @typRef@ field to access the reference directly.
instance (ty ~ Types p, PassTypes p) => HasField "typ" (ImplicitField p) ty where
  getField x = anonRefTypes (Proxy @p) x.typRef

-- | Implicit fields can only refer to anonymous structs or unions, so they have
-- no bit width.
instance HasField "width" (ImplicitField p) (Maybe Int) where
  getField _x = Nothing

-- | An indirect field is a member of a nested anonymous struct\/union that can
-- be accessed /as if/ it were a member of the enclosing struct\/union
data IndirectField p = IndirectField {
      info   :: FieldInfo p
    , typ    :: Types p
      -- | Offset in bits
    , offset :: Int
    , width  :: Maybe Int
      -- | Size in bytes; C has none for a bit-field or a flexible array member
    , size   :: Maybe Int
    , availability :: FieldAvailability
      -- | The path of recursively nested anonymous structs\/unions that
      -- eventually leads to the origin of the indirect field
      --
      -- We use this information to query whether an indirect field crosses an
      -- external binding spec abstraction boundary. See the
      -- @ResolveBindingSpecs@ pass for more information.
      --
      -- NOTE: technically we could make this @[Id p]@ if we disallow external
      -- references
    , path      :: [AnonRef p]
      -- | Whether we generate the value accessors of the field
    , accessors :: FieldAccessors p
    , ann       :: Ann "IndirectField" p
    }
    deriving stock (Generic)

-- | Does the C compiler accept a use of the field?
data FieldAvailability =
    -- | Perhaps with a warning, if the field is deprecated
    FieldAvailable
  | FieldUnavailable
  deriving stock (Eq, Show)

{-------------------------------------------------------------------------------
  Comments
-------------------------------------------------------------------------------}

newtype Comment p = Comment{
      doxygen :: Doxy.Comment (CommentRef p)
    }
  deriving stock (Generic)

-- | Cross-reference in a Doxygen comment
--
-- The 'Doxy.RefKind' from the Doxygen XML @kindref@ attribute narrows the
-- search in 'HsBindgen.Frontend.Pass.MangleNames.IsPass.MangleNames': compounds
-- (struct\/union) are looked up in the type constructor namespace, members
-- (function\/typedef\/macro) in the variable and type constructor namespaces.
data CommentRef p = CommentRef Text (Maybe (Id p)) (Maybe Doxy.RefKind)

{-------------------------------------------------------------------------------
  Eq and Show instances
-------------------------------------------------------------------------------}

deriving stock instance IsPass p => Eq (Comment              p)
deriving stock instance IsPass p => Eq (CommentRef           p)
deriving stock instance IsPass p => Eq (Enum                 p)
deriving stock instance IsPass p => Eq (EnumConstant         p)
deriving stock instance IsPass p => Eq (Field                p)
deriving stock instance IsPass p => Eq (FieldInfo            p)
deriving stock instance IsPass p => Eq (Flam                 p)
deriving stock instance IsPass p => Eq (Function             p)
deriving stock instance IsPass p => Eq (FunctionArg          p)
deriving stock instance IsPass p => Eq (FunctionRes          p)
deriving stock instance IsPass p => Eq (Global               p)
deriving stock instance IsPass p => Eq (Opaque               p)
deriving stock instance IsPass p => Eq (ImplicitField        p)
deriving stock instance IsPass p => Eq (IndirectField        p)
deriving stock instance IsPass p => Eq (RegularField         p)
deriving stock instance IsPass p => Eq (Struct               p)
deriving stock instance IsPass p => Eq (Typedef              p)
deriving stock instance IsPass p => Eq (TypedefType          p)
deriving stock instance IsPass p => Eq (Union                p)
deriving stock instance IsPass p => Eq (UntaggedEnumConstant p)

deriving stock instance IsPass p => Show (Comment              p)
deriving stock instance IsPass p => Show (CommentRef           p)
deriving stock instance IsPass p => Show (Enum                 p)
deriving stock instance IsPass p => Show (EnumConstant         p)
deriving stock instance IsPass p => Show (Field                p)
deriving stock instance IsPass p => Show (FieldInfo            p)
deriving stock instance IsPass p => Show (Flam                 p)
deriving stock instance IsPass p => Show (Function             p)
deriving stock instance IsPass p => Show (FunctionArg          p)
deriving stock instance IsPass p => Show (FunctionRes          p)
deriving stock instance IsPass p => Show (Global               p)
deriving stock instance IsPass p => Show (Opaque               p)
deriving stock instance IsPass p => Show (ImplicitField        p)
deriving stock instance IsPass p => Show (IndirectField        p)
deriving stock instance IsPass p => Show (RegularField         p)
deriving stock instance IsPass p => Show (Struct               p)
deriving stock instance IsPass p => Show (Typedef              p)
deriving stock instance IsPass p => Show (TypedefType          p)
deriving stock instance IsPass p => Show (Union                p)
deriving stock instance IsPass p => Show (UntaggedEnumConstant p)

deriving stock instance (Macro.HasTypes l, IsPass p) => Eq (DeclKind l p)

deriving stock instance (Macro.HasTypes l, IsPass p) => Show (Decl     l p)
deriving stock instance (Macro.HasTypes l, IsPass p) => Show (DeclKind l p)

{-------------------------------------------------------------------------------
  CoercePass instances
-------------------------------------------------------------------------------}

instance (
      CoercePassId p p'
    , CoercePassCommentDecl p p'
    , CoercePass (DeclKind l) p p'
    , Ann "Decl" p ~ Ann "Decl" p'
    ) => CoercePass (Decl l) p p' where
  coercePass decl = coercePassDeclWith (coercePass decl.kind) decl.ann decl

-- | Coerce a declaration to the next pass, given its new kind and annotation
coercePassDeclWith :: forall l p p'.
     (CoercePassId p p', CoercePassCommentDecl p p')
  => DeclKind l p' -> Ann "Decl" p' -> Decl l p -> Decl l p'
coercePassDeclWith kind ann decl = Decl{
      info      = decl.info
    , id        = coercePassId (Proxy @'(p, p')) decl.id
    , comment   = coercePassCommentDecl (Proxy @'(p, p')) decl.comment
    , enclosing = map coercePass decl.enclosing
    , kind      = kind
    , ann       = ann
    }

instance (CoercePassId p p') => CoercePass EnclosingRef p p' where
    coercePass = \case
      EnclosingRef x ->
        EnclosingRef (coercePassId (Proxy @'(p, p')) x)
      UnresolvedEnclosingRef x ->
        UnresolvedEnclosingRef x

instance (
      CoercePassCommentDecl p p'
    , ScopedName p ~ ScopedName p'
    ) => CoercePass FieldInfo p p' where
  coercePass info = FieldInfo{
        comment = coercePassCommentDecl (Proxy @'(p, p')) info.comment
      , name    = info.name
      , loc     = info.loc
      }

instance (
       CoercePass Struct   p p'
     , CoercePass Enum     p p'
     , CoercePass Union    p p'
     , CoercePass Typedef  p p'
     , CoercePass Function p p'
     , CoercePass Global   p p'
     , CoercePass Opaque   p p'
     , CoercePass UntaggedEnumConstant p p'
     , CoercePassMacroBody p p'
     ) => CoercePass (DeclKind l) p p' where
  coercePass = \case
      DeclStruct               x -> DeclStruct               $ coercePass x
      DeclUnion                x -> DeclUnion                $ coercePass x
      DeclTypedef              x -> DeclTypedef              $ coercePass x
      DeclEnum                 x -> DeclEnum                 $ coercePass x
      DeclUntaggedEnumConstant x -> DeclUntaggedEnumConstant $ coercePass x
      DeclFunction             x -> DeclFunction             $ coercePass x
      DeclGlobal               x -> DeclGlobal               $ coercePass x
      DeclMacro                x -> DeclMacro                $ coercePassMacroBody (Proxy @'(p, p')) x
      DeclOpaque               x -> DeclOpaque               $ coercePass x

instance (Instances p ~ Instances p') => CoercePass Opaque p p' where
  coercePass opaque = Opaque{
        size      = opaque.size
      , instances = opaque.instances
      }

instance (
      CoercePass Flam p p'
    , CoercePass Field p p'
    , Instances p ~ Instances p'
    , Ann "Struct" p ~ Ann "Struct" p'
    ) => CoercePass Struct p p' where
  coercePass struct = Struct{
        fields    = coercePass <$> struct.fields
      , flam      = coercePass struct.flam
      , sizeof    = struct.sizeof
      , alignment = struct.alignment
      , instances = struct.instances
      , ann       = struct.ann
      }

instance (
      CoercePass RegularField p p'
    , Ann "Flam" p ~ Ann "Flam" p'
    ) => CoercePass Flam p p' where
  coercePass = \case
    NoFlam       -> NoFlam
    Flam fld ann -> Flam (coercePass fld) ann

instance (
      CoercePass Field p p'
    , Instances p ~ Instances p'
    , Ann "Union" p ~ Ann "Union" p'
    ) => CoercePass Union p p' where
  coercePass union = Union{
        fields    = coercePass <$> union.fields
      , sizeof    = union.sizeof
      , alignment = union.alignment
      , instances = union.instances
      , ann       = union.ann
      }

instance (
      CoercePass RegularField p p'
    , CoercePass ImplicitField p p'
    ) => CoercePass Field p p' where
  coercePass = \case
      FieldRegular field -> FieldRegular (coercePass field)
      FieldImplicit field -> FieldImplicit (coercePass field)

instance (
      CoercePass FieldInfo p p'
    , CoercePassTypes p p'
    , FieldAccessors p ~ FieldAccessors p'
    , Ann "RegularField" p ~ Ann "RegularField" p'
    ) => CoercePass RegularField p p' where
  coercePass field = RegularField {
        info = coercePass field.info
      , typ = coercePassTypes (Proxy @'(p, p')) field.typ
      , offset = field.offset
      , width = field.width
      , size  = field.size
      , availability = field.availability
      , accessors = field.accessors
      , ann = field.ann
      }

instance (
      CoercePass FieldInfo p p'
    , CoercePassAnonRef p p'
    , CoercePass IndirectField p p'
    , FieldAccessors p ~ FieldAccessors p'
    , Ann "ImplicitField" p ~ Ann "ImplicitField" p'
    ) => CoercePass ImplicitField p p' where
  coercePass field = ImplicitField {
        info = coercePass field.info
      , typRef = coercePassAnonRef (Proxy @'(p, p')) field.typRef
      , offset = field.offset
      , indirect = fmap coercePass field.indirect
      , accessors = field.accessors
      , ann = field.ann
      }

instance (
      CoercePass FieldInfo p p'
    , CoercePassTypes p p'
    , CoercePassAnonRef p p'
    , FieldAccessors p ~ FieldAccessors p'
    , CoercePassAnn "IndirectField" p p'
    ) => CoercePass IndirectField p p' where
  coercePass field = IndirectField {
        info = coercePass field.info
      , typ = coercePassTypes (Proxy @'(p, p')) field.typ
      , offset = field.offset
      , width = field.width
      , size  = field.size
      , availability = field.availability
      , path = fmap (coercePassAnonRef (Proxy @'(p, p'))) field.path
      , accessors = field.accessors
      , ann = coercePassAnn (Proxy @'("IndirectField", p, p')) field.ann
      }

instance (
      CoercePass TypedefType p p'
    , Instances p ~ Instances p'
    , Ann "Typedef" p ~ Ann "Typedef" p'
    ) => CoercePass Typedef p p' where
  coercePass typedef = Typedef{
        typ       = coercePass typedef.typ
      , alignment = typedef.alignment
      , instances = typedef.instances
      , ann       = typedef.ann
      }

instance (
      CoercePassTypes p p'
    , CoercePass C.Type p p'
    , CoercePass C.TypeFunArg p p'
    , Ann "TypedefFun" p ~ Ann "TypedefFun" p'
    , Instances p ~ Instances p'
    , Ann "TypedefFunIndirect" p ~ Ann "TypedefFunIndirect" p'
    ) => CoercePass TypedefType p p' where
  coercePass = \case
      TypedefFun sig ann ->
        TypedefFun (C.coerceTypeFunSig sig) ann
      TypedefFunIndirect indirections sig insts ann ->
        TypedefFunIndirect indirections (C.coerceTypeFunSig sig) insts ann
      TypedefOther typ ->
        TypedefOther (coercePassTypes (Proxy @'(p, p')) typ)

instance (
       CoercePassTypes p p'
     , CoercePass EnumConstant p p'
     , Instances p ~ Instances p'
     , Ann "Enum" p ~ Ann "Enum" p'
     ) => CoercePass Enum p p' where
  coercePass enum = Enum{
        typ       = coercePassTypes (Proxy @'(p, p')) enum.typ
      , constants = coercePass <$> enum.constants
      , sizeof    = enum.sizeof
      , alignment = enum.alignment
      , instances = enum.instances
      , ann       = enum.ann
      }

instance (
      CoercePassCommentDecl p p'
    , ScopedName p ~ ScopedName p'
    ) => CoercePass EnumConstant p p' where
  coercePass constant = EnumConstant{
        info  = coercePass constant.info
      , value = constant.value
      }

instance (
       CoercePassTypes p p'
     , CoercePass EnumConstant p p'
     ) => CoercePass UntaggedEnumConstant p p' where
  coercePass enumConst = UntaggedEnumConstant{
        typ      = coercePassTypes (Proxy @'(p, p')) enumConst.typ
      , constant = coercePass enumConst.constant
      }

instance (
      CoercePass FunctionArg p p'
    , CoercePass FunctionRes p p'
    , ScopedName p ~ ScopedName p'
    , Ann "Function" p ~ Ann "Function" p'
    ) => CoercePass Function p p' where
  coercePass function = Function{
        sig   = bimap coercePass coercePass function.sig
      , attrs = function.attrs
      , ann   = function.ann
      }

instance (
      CoercePassTypeFunArg p p'
    , CoercePassAnn "FunctionArg" p p'
    , ScopedName p ~ ScopedName p'
    ) => CoercePass FunctionArg p p' where
  coercePass functionArg = FunctionArg{
        name = functionArg.name
      , typ  = coercePassTypeFunArg (Proxy @'(p, p')) functionArg.typ
      , ann  = coercePassAnn (Proxy @'("FunctionArg", p, p')) functionArg.ann
      }

instance (
      CoercePassTypes p p'
    , CoercePassAnn "FunctionRes" p p'
    , ScopedName p ~ ScopedName p'
    ) => CoercePass FunctionRes p p' where
  coercePass functionArg = FunctionRes{
        typ = coercePassTypes (Proxy @'(p, p')) functionArg.typ
      , ann = coercePassAnn (Proxy @'("FunctionRes", p, p')) functionArg.ann
      }

instance (
      CoercePassTypes p p'
    , Instances p ~ Instances p'
    , Ann "Global" p ~ Ann "Global" p'
    ) => CoercePass Global p p' where
  coercePass global = Global{
        typ       = coercePassTypes (Proxy @'(p, p')) global.typ
      , instances = global.instances
      , ann       = global.ann
      }

instance (
      CoercePass Doxy.Comment (CommentRef p) (CommentRef p')
    ) => CoercePass Comment p p' where
  coercePass (Comment c) = Comment (coercePass c)

instance (
      CoercePassId p p'
    ) => CoercePass Doxy.Comment (CommentRef p) (CommentRef p') where
  coercePass comment = fmap coercePass comment

instance (
      CoercePassId p p'
    ) => CoercePass CommentRef p p' where
  coercePass (CommentRef c hs k) =
      CommentRef c (coercePassId (Proxy @'(p, p')) <$> hs) k
