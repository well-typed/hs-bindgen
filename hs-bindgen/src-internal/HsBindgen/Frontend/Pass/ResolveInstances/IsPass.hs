module HsBindgen.Frontend.Pass.ResolveInstances.IsPass (
    ResolveInstances
  ) where

import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Frontend.Pass.MangleNames.IsPass
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.TranslatedMacro (TranslatedMacro)
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.AddressStub (AddressStub)
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass
import HsBindgen.IR.PassingMethod (PassingMethod, ResPassingMethod)
import HsBindgen.IR.Translation

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

type ResolveInstances :: Pass
data ResolveInstances a

type family AnnResolveInstances ix where
  AnnResolveInstances "Decl"                = PrescriptiveDeclSpec
  AnnResolveInstances "Enum"                = NewtypeNames
  AnnResolveInstances "Flam"                = FlamNames
  AnnResolveInstances "Function"            = AddressStub
  AnnResolveInstances "FunctionArg"         = PassingMethod ResolveInstances
  AnnResolveInstances "FunctionRes"         = ResPassingMethod ResolveInstances
  AnnResolveInstances "Global"              = AddressStub
  AnnResolveInstances "IndirectField"       = IndirectFieldNames ResolveInstances
  AnnResolveInstances "Struct"              = StructNames
  AnnResolveInstances "Typedef"             = NewtypeNames
  AnnResolveInstances "TypedefFun"          = Hs.Type
  AnnResolveInstances "TypedefFunIndirect"  = (AuxNames, AuxTypes)
  AnnResolveInstances "TranslatedMacroType" = NewtypeNames
  AnnResolveInstances "Union"               = NewtypeNames
  AnnResolveInstances _                     = NoAnn

instance IsPass ResolveInstances

instance PassId ResolveInstances where
  type Id ResolveInstances = DeclIdPair

  idNameKind     _ namePair = namePair.declId.name.kind
  idSourceName   _ namePair = C.declIdSourceName namePair.declId
  idLocationInfo _ namePair = C.declIdLocationInfo namePair.declId

instance PassScopedName ResolveInstances where
  type ScopedName ResolveInstances = ScopedNamePair

instance PassTypes ResolveInstances where
  type Types      ResolveInstances = TranslatedTypes      ResolveInstances
  type TypeFunArg ResolveInstances = TranslatedTypeFunArg ResolveInstances
  type AnonRef    ResolveInstances = TranslatedAnonRef    ResolveInstances

  cType _ translatedTypes = translatedTypes.c
  cTypeFunArg _ translatedTypeFunArg = translatedTypeFunArg.c
  anonRefTypes _ = translatedAnonRefType

instance PassMacro ResolveInstances where
  type MacroId         ResolveInstances = Id ResolveInstances
  type MacroBody       ResolveInstances = TranslatedMacro ResolveInstances
  type MacroUnderlying ResolveInstances = C.Type ResolveInstances

  macroIdId _ = id

instance PassExtBinding ResolveInstances where
  type ExtBinding ResolveInstances = BindingSpec.ResolvedExtBinding

  extBindingDeclId _ = (.declId)

instance PassCommentDecl ResolveInstances where
  type CommentDecl ResolveInstances = Maybe (C.Comment ResolveInstances)

-- TODO <https://github.com/well-typed/hs-bindgen/issues/648>
--
-- At the moment, we simply store the set of instances for each type. If, in
-- the future, we implement instances with constraints, this data type has to
-- be generalized accordingly.
instance PassInstances ResolveInstances where
  -- This change from 'InstancesNotResolved' (which is the default) to @Set
  -- 'Inst.TypeClass'@ and 'ValueAccessors' defines this pass.
  type Instances ResolveInstances = Set Inst.TypeClass
  type FieldAccessors ResolveInstances = ValueAccessors

instance PassAnn ResolveInstances where
  type Ann ix ResolveInstances = AnnResolveInstances ix

instance PassMsg ResolveInstances

{-------------------------------------------------------------------------------
  CoercePass

  'Instances' and 'FieldAccessors' change, so the pass itself rebuilds the
  records that carry them; these instances coerce the rest.
-------------------------------------------------------------------------------}

instance CoercePassAnonRef TranslateTypes ResolveInstances where
  coercePassAnonRef _ = coercePass

instance CoercePassId TranslateTypes ResolveInstances

instance CoercePassTypes TranslateTypes ResolveInstances where
  coercePassTypes _ = coercePass

instance CoercePassTypeFunArg TranslateTypes ResolveInstances where
  coercePassTypeFunArg _ = coercePass

instance CoercePassMacroId TranslateTypes ResolveInstances

instance CoercePassMacroUnderlying TranslateTypes ResolveInstances where
  coercePassMacroUnderlying _ = coercePass

instance CoercePassAnn "FunctionArg" TranslateTypes ResolveInstances where
  coercePassAnn _ = coercePass

instance CoercePassAnn "FunctionRes" TranslateTypes ResolveInstances where
  coercePassAnn _ = coercePass

instance CoercePassAnn "IndirectField" TranslateTypes ResolveInstances where
  coercePassAnn _ = coercePass

instance CoercePassAnn "TypeFunArg" TranslateTypes ResolveInstances

instance CoercePassCommentDecl TranslateTypes ResolveInstances where
  coercePassCommentDecl _ = fmap coercePass
