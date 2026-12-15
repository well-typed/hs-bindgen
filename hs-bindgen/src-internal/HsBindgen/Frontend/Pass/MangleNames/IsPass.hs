module HsBindgen.Frontend.Pass.MangleNames.IsPass (
    MangleNames
    -- * Additional names
  , StructNames(..)
  , FlamNames(..)
  , NewtypeNames(..)
  , AuxNames(..)
  , auxIdentifier
  , TypedefNewtype(..)
  , typedefNewtypeIdent
  , typedefNewtypeType
  , IndirectFieldNames(..)
    -- * Trace messages
  , MangleNamesMsg(..)
  ) where

import Text.SimplePrettyPrint qualified as PP

import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Frontend.Pass.MangleNames.Names
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass
import HsBindgen.IR.Translation
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

-- | Mangle names pass
type MangleNames :: Pass
data MangleNames a

type family AnnMangleNames ix where
  AnnMangleNames "Decl"                 = PrescriptiveDeclSpec
  AnnMangleNames "Enum"                 = NewtypeNames
  AnnMangleNames "Flam"                 = FlamNames
  AnnMangleNames "IndirectField"        = IndirectFieldNames MangleNames
  AnnMangleNames "Struct"               = StructNames
  AnnMangleNames "Typedef"              = NewtypeNames
  AnnMangleNames "TypedefFunIndirect"   = AuxNames
  AnnMangleNames "TypecheckedMacroType" = NewtypeNames
  AnnMangleNames "Union"                = NewtypeNames
  AnnMangleNames _                      = NoAnn

instance IsPass MangleNames

instance PassId MangleNames where
  type Id MangleNames = DeclIdPair

  idNameKind     _ namePair = namePair.declId.name.kind
  idSourceName   _ namePair = C.declIdSourceName namePair.declId
  idLocationInfo _ namePair = C.declIdLocationInfo namePair.declId

instance PassScopedName MangleNames where
  type ScopedName MangleNames = ScopedNamePair

instance PassTypes MangleNames

instance PassMacro MangleNames where
  type MacroId         MangleNames = Id MangleNames
  type MacroBody       MangleNames = TypecheckedMacro MangleNames
  type MacroUnderlying MangleNames = C.Type MangleNames

  macroIdId _ = id

instance PassExtBinding MangleNames where
  type ExtBinding MangleNames = BindingSpec.ResolvedExtBinding

  extBindingDeclId _ = (.declId)

instance PassCommentDecl MangleNames where
  type CommentDecl MangleNames = Maybe (C.Comment MangleNames)

instance PassInstances MangleNames

instance PassAnn MangleNames where
  type Ann ix MangleNames = AnnMangleNames ix

instance PassMsg MangleNames where
  type Msg MangleNames = C.WithLocationInfo MangleNamesMsg

{-------------------------------------------------------------------------------
  Additional names required for Haskell code generation
-------------------------------------------------------------------------------}

-- | The auxiliary type-constructor name for a @struct@ with a flexible array
-- member (FLAM) no longer lives here: it is bundled with the FLAM field in the
-- 'C.Flam' constructor (as 'FlamNames'), so that the name is created exactly when
-- the FLAM is present (see <https://github.com/well-typed/hs-bindgen/issues/1925>).
data StructNames = StructNames {
      constr :: Hs.Name Hs.NsConstr
    }
  deriving stock (Show, Eq, Ord, Generic)

-- | Names required to generate the auxiliary type of a struct with a flexible
-- array member (FLAM)
--
-- Bundled with the FLAM field in the 'C.Flam' constructor, so that these names
-- exist exactly when there is a FLAM to generate code for.
data FlamNames = FlamNames {
      -- | Name of the auxiliary type we generate for the @struct@
      aux :: Hs.Name Hs.NsTypeConstr
    }
  deriving stock (Show, Eq, Ord, Generic)

data NewtypeNames = NewtypeNames {
      dataConstr :: Hs.Name Hs.NsConstr
    , field      :: Hs.Name Hs.NsVar
    }
  deriving stock (Show, Eq, Ord, Generic)

-- | Names of the auxiliary newtype of a typedef with a function type behind
-- indirections
--
-- Bundled with the function type in the 'C.TypedefFunIndirect' constructor, so
-- that these names exist exactly when there is an auxiliary newtype.
data AuxNames = AuxNames {
      typeConstr   :: Hs.Name Hs.NsTypeConstr
    , newtypeNames :: NewtypeNames
    }
  deriving stock (Show, Eq, Ord, Generic)

-- | Identifier of the auxiliary newtype of a typedef
--
-- The auxiliary newtype is defined next to the typedef.
auxIdentifier ::
     Hs.Identifier -- ^ The typedef
  -> AuxNames
  -> Hs.Identifier
auxIdentifier typedef names = Hs.Identifier{
      baseModule = typedef.baseModule
    , name       = Hs.demoteNs names.typeConstr
    }

-- | The newtype of a typedef, or its auxiliary newtype
data TypedefNewtype =
    -- | The newtype of the typedef itself
    NewtypeOwn DeclIdPair
    -- | The auxiliary newtype of a typedef of a pointer to a function type
    -- (e.g., @F_Aux@ for @typedef void (*F)(T)@; see 'auxIdentifier')
  | NewtypeAux Hs.Identifier
  deriving stock (Show, Eq, Ord)

typedefNewtypeIdent :: TypedefNewtype -> Hs.Identifier
typedefNewtypeIdent = \case
    NewtypeOwn pair  -> pair.hsIdent
    NewtypeAux ident -> ident

typedefNewtypeType :: TypedefNewtype -> Hs.Type
typedefNewtypeType = \case
    NewtypeOwn pair  -> Hs.TypRef pair
    NewtypeAux ident -> Hs.TypAux ident

-- | Names for Haskell code generation for indirect fields
--
-- We generate @HasField@ instances for indirect fields. For the implementation
-- of the instance we need to know the name of the indirect field with respect
-- to the enclosing struct\/union, but also the name of that indirect field with
-- respect to the anonymous struct\/union. The former is tracked as usual inside
-- the 'IndirectField  datatype, the latter is tracked in the
-- 'IndirectFieldNames' annotation.
--
data IndirectFieldNames p = IndirectFieldNames {
      fieldNameInAnon :: ScopedName p
    }

deriving stock instance PassScopedName p => Show (IndirectFieldNames p)
deriving stock instance PassScopedName p => Eq (IndirectFieldNames p)
deriving stock instance PassScopedName p => Ord (IndirectFieldNames p)

instance ScopedName p ~ ScopedName p' => CoercePass IndirectFieldNames p p' where
  coercePass names = IndirectFieldNames {
        fieldNameInAnon = names.fieldNameInAnon
      }

{-------------------------------------------------------------------------------
  Trace messages
-------------------------------------------------------------------------------}

data MangleNamesMsg =
    MangleNamesNameMap            NameMap
  | MangleNamesNameMapDuplicates  (NonEmpty DupAssign)
  | MangleNamesNameRegistry       NameRegistry
  deriving stock (Show)

instance PrettyForTrace MangleNamesMsg where
  prettyForTrace = \case
      MangleNamesNameMap nm -> PP.hsep [
          "The name map is:"
        , PP.show nm
        ]
      MangleNamesNameMapDuplicates dups -> PP.hsep [
          "Assigned multiple Haskel names to one C name in the name map:"
        , PP.show dups
        ]
      MangleNamesNameRegistry rg -> PP.hsep [
          "The name registry is:"
        , PP.show rg
        ]

instance IsTrace Level MangleNamesMsg where
  getDefaultLogLevel = \case
      MangleNamesNameMap{}            -> Debug
      MangleNamesNameMapDuplicates{}  -> Bug
      MangleNamesNameRegistry{}       -> Debug

  getSource  = const HsBindgen
  getTraceId = \case
    MangleNamesNameMap{}            -> "mangle-names-name-map"
    MangleNamesNameMapDuplicates{}  -> "mangle-names-name-map-duplicates"
    MangleNamesNameRegistry{}       -> "mangle-names-name-registry"
