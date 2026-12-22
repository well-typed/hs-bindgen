module HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass (
    ResolveBindingSpecs
  , PrescriptiveDeclSpec(..)
  , ResolveBindingSpecsMsg(..)
  ) where

import Text.SimplePrettyPrint ((<+>))

import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

-- | Resolve binding specifications
--
-- For every C name, we resolve:
--
-- * External binding specification, which is used to specify existing bindings
--   that should be used, external from the module being generated.  Matching
--   types are replaced with external references, and the database entries of
--   matching declarations become external.
-- * Prescriptive binding specification, which is used to configure how bindings
--   are generated.  This information is added to the AST as annotations.
type ResolveBindingSpecs :: Pass
data ResolveBindingSpecs a

type family AnnResolveBindingSpecs ix where
  AnnResolveBindingSpecs "Decl" = PrescriptiveDeclSpec
  AnnResolveBindingSpecs _      = NoAnn

instance IsPass ResolveBindingSpecs

instance PassId ResolveBindingSpecs

instance PassScopedName ResolveBindingSpecs

instance PassTypes ResolveBindingSpecs

instance PassMacro ResolveBindingSpecs where
  type MacroId         ResolveBindingSpecs = Id ResolveBindingSpecs
  type MacroBody       ResolveBindingSpecs = TypecheckedMacro ResolveBindingSpecs
  type MacroUnderlying ResolveBindingSpecs = C.Type ResolveBindingSpecs

  macroIdId _ = id

instance PassExtBinding ResolveBindingSpecs where
  type ExtBinding ResolveBindingSpecs = BindingSpec.ResolvedExtBinding

  extBindingDeclId _ = (.declId)

instance PassCommentDecl ResolveBindingSpecs where
  type CommentDecl ResolveBindingSpecs = Maybe (C.Comment ResolveBindingSpecs)

instance PassInstances ResolveBindingSpecs

instance PassAnn ResolveBindingSpecs where
  type Ann ix ResolveBindingSpecs = AnnResolveBindingSpecs ix

instance PassMsg ResolveBindingSpecs where
  type Msg ResolveBindingSpecs = C.WithLocationInfo ResolveBindingSpecsMsg

-- | Prescriptive binding specification for declaration
--
-- Although we have interpreted /part/ of this binding specification during
-- name mangling, we leave the /full/ binding specification in the AST, because
-- we need it when we /generate/ the output binding specification.
--
-- TODO <https://github.com/well-typed/hs-bindgen/issues/1770>
-- If we have binding specs for different kinds of things (types, functions, ..)
-- we may want to have different types for those kinds of specs, and then
-- associate the appropriate type with specific 'HsBindgen.Frontend.AST.Decl.DeclKind's (rather than this
-- "catch all" type with the top-level 'HsBindgen.Frontend.AST.Decl.Decl').
data PrescriptiveDeclSpec = PrescriptiveDeclSpec {
      cSpec  :: Maybe BindingSpec.CTypeSpec
    , hsSpec :: Maybe BindingSpec.HsTypeSpec
    }
  deriving stock (Show, Eq, Generic)

{-------------------------------------------------------------------------------
  Trace messages
-------------------------------------------------------------------------------}

-- | Trace messages
--
-- Messages about a declaration are located at that declaration
-- ('C.WithLocationInfo').
data ResolveBindingSpecsMsg =
    ResolveBindingSpecsModuleMismatch       Hs.ModuleName Hs.ModuleName
  | ResolveBindingSpecsEnumTypeMismatch
  | ResolveBindingSpecsExtHsRefNoIdentifier
  | ResolveBindingSpecsNoHsTypeSpec
  | ResolveBindingSpecsOmittedType
  | ResolveBindingSpecsTypeNotUsed
  | ResolveBindingSpecsExtDecl
    -- | The declaration uses this type, which has an external binding
  | ResolveBindingSpecsExtType              C.DeclId
  | ResolveBindingSpecsPreRequire
  | ResolveBindingSpecsPreOmit
  | ResolveBindingSpecsPreRepMismatch
  | ResolveBindingSpecsPreNumFieldsMismatch
  | ResolveBindingSpecsPreEmptyData
  | ResolveBindingSpecsPreEmptyDataInvalid
  | ResolveBindingSpecsPreTypeAliasNotImpl
  | ResolveBindingSpecsIndirectFieldDropped C.ScopedName
  deriving stock (Show)

instance PrettyForTrace ResolveBindingSpecsMsg where
  prettyForTrace = \case
      ResolveBindingSpecsModuleMismatch hsModuleName pSpecHsModuleName ->
        "Prescriptive binding specification for module"
          <+> prettyForTrace pSpecHsModuleName
          <+> "cannot be used to generate"
          <+> prettyForTrace hsModuleName
      ResolveBindingSpecsEnumTypeMismatch ->
        "C enum specification for non-enum type"
      ResolveBindingSpecsExtHsRefNoIdentifier ->
        "Haskell identifier not specified in binding specification"
      ResolveBindingSpecsNoHsTypeSpec ->
        "Haskell type spec not specified in binding specification"
      ResolveBindingSpecsOmittedType ->
        "Type omitted by binding specification used"
      ResolveBindingSpecsTypeNotUsed ->
        "Binding specification for type not used"
      ResolveBindingSpecsExtDecl ->
        "Declaration with external binding dropped"
      ResolveBindingSpecsExtType cDeclId ->
        "Type replaced with external binding:"
          <+> prettyForTrace cDeclId
      ResolveBindingSpecsPreRequire ->
        "Prescriptive binding specification found"
      ResolveBindingSpecsPreOmit ->
        "Declaration omitted by prescriptive binding specification"
      ResolveBindingSpecsPreRepMismatch ->
        "Incompatible representation in prescriptive binding specification"
      ResolveBindingSpecsPreNumFieldsMismatch ->
        "Number of fields in prescriptive binding specification does not match actual fields"
      ResolveBindingSpecsPreEmptyData ->
        "Declaration opaqued by prescriptive binding specification"
      ResolveBindingSpecsPreEmptyDataInvalid ->
        "Declaration opaqued by prescriptive binding specification invalid for kind"
      ResolveBindingSpecsPreTypeAliasNotImpl ->
        "Type alias specified by prescriptive binding specification not implemented"
      ResolveBindingSpecsIndirectFieldDropped cFieldName ->
        "Dropped an indirect field that points into a dropped declaration:"
          <+> prettyForTrace cFieldName

instance IsTrace Level ResolveBindingSpecsMsg where
  getDefaultLogLevel = \case
    ResolveBindingSpecsModuleMismatch{}       -> Warning
    ResolveBindingSpecsEnumTypeMismatch{}     -> Warning
    ResolveBindingSpecsExtHsRefNoIdentifier{} -> Warning
    ResolveBindingSpecsNoHsTypeSpec{}         -> Warning
    ResolveBindingSpecsOmittedType{}          -> Info
    ResolveBindingSpecsTypeNotUsed{}          -> Warning
    ResolveBindingSpecsExtDecl{}              -> Info
    ResolveBindingSpecsExtType{}              -> Info
    ResolveBindingSpecsPreRequire{}           -> Info
    ResolveBindingSpecsPreOmit{}              -> Info
    ResolveBindingSpecsPreRepMismatch{}       -> Warning
    ResolveBindingSpecsPreNumFieldsMismatch{} -> Warning
    ResolveBindingSpecsPreEmptyData{}         -> Info
    ResolveBindingSpecsPreEmptyDataInvalid{}  -> Warning
    ResolveBindingSpecsPreTypeAliasNotImpl{}  -> Warning
    ResolveBindingSpecsIndirectFieldDropped{} -> Warning
  getSource          = const HsBindgen
  getTraceId         = const "resolve-binding-specs"

{-------------------------------------------------------------------------------
  CoercePass
-------------------------------------------------------------------------------}

instance CoercePassId               ReparseMacroExpansions ResolveBindingSpecs
instance CoercePassMacroId          ReparseMacroExpansions ResolveBindingSpecs
instance CoercePassAnn "TypeFunArg" ReparseMacroExpansions ResolveBindingSpecs

instance CoercePassCommentDecl ReparseMacroExpansions ResolveBindingSpecs where
  coercePassCommentDecl _ = fmap coercePass
