module HsBindgen.Frontend.Pass.Select.IsPass (
    Select
    -- * Configuration
  , ProgramSlicing(..)
  , SelectConfig(..)
    -- * Trace messages
  , SelectReason(..)
  , SelectStatus(..)
  , TransitiveDependencyMissing(..)
  , SelectMsg(..)
  ) where

import Data.Default (Default (def))
import Data.Set (Set)
import Text.SimplePrettyPrint (CtxDoc, (<+>), (><))
import Text.SimplePrettyPrint qualified as PP

import Clang.HighLevel.Types

import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Frontend.DeclDB (PassFailure (..), SquashTarget, Unusable,
                                  UnusableReason (..))
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.DelayedMsg
import HsBindgen.Frontend.Pass.MangleNames.IsPass
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.TranslatedMacro (TranslatedMacro)
import HsBindgen.Frontend.Predicate
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.AddressStub (AddressStub)
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass
import HsBindgen.IR.PassingMethod (PassingMethod, ResPassingMethod)
import HsBindgen.IR.Translation
import HsBindgen.Macro.Error (MacroLangFailure)
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

type Select :: Pass
data Select a

type family AnnSelect ix where
  AnnSelect "Decl"                = PrescriptiveDeclSpec
  AnnSelect "Enum"                = NewtypeNames
  AnnSelect "Flam"                = FlamNames
  AnnSelect "Function"            = AddressStub
  AnnSelect "FunctionArg"         = PassingMethod Select
  AnnSelect "FunctionRes"         = ResPassingMethod Select
  AnnSelect "Global"              = AddressStub
  AnnSelect "IndirectField"       = IndirectFieldNames Select
  AnnSelect "Struct"              = StructNames
  AnnSelect "Typedef"             = NewtypeNames
  AnnSelect "TypedefFun"          = Hs.Type
  AnnSelect "TypedefFunIndirect"  = (AuxNames, AuxTypes)
  AnnSelect "TranslatedMacroType" = NewtypeNames
  AnnSelect "Union"               = NewtypeNames
  AnnSelect _                     = NoAnn

instance IsPass Select

instance PassId Select where
  type Id Select = DeclIdPair

  idNameKind     _ namePair = namePair.cName.name.kind
  idSourceName   _ namePair = C.declIdSourceName namePair.cName
  idLocationInfo _ namePair = C.declIdLocationInfo namePair.cName

instance PassScopedName Select where
  type ScopedName Select = ScopedNamePair

instance PassTypes Select where
  type Types Select   = TranslatedTypes Select
  type TypeFunArg Select = TranslatedTypeFunArg Select
  type AnonRef Select = TranslatedAnonRef Select

  cType _ translatedTypes = translatedTypes.c
  cTypeFunArg _ translatedTypeFunArg = translatedTypeFunArg.c
  anonRefTypes _ = translatedAnonRefType

instance PassMacro Select where
  type MacroId         Select = Id Select
  type MacroBody       Select = TranslatedMacro Select
  type MacroUnderlying Select = C.Type Select

  macroIdId _ = id

instance PassExtBinding Select where
  type ExtBinding Select = BindingSpec.ResolvedExtBinding

  extBindingDeclId _ = (.cName)

instance PassCommentDecl Select where
  type CommentDecl Select = Maybe (C.Comment Select)

instance PassInstances Select where
  type Instances Select = Set Inst.TypeClass

instance PassAnn Select where
  type Ann ix Select = AnnSelect ix

instance PassMsg Select where
  type Msg Select = C.WithLocationInfo SelectMsg

{-------------------------------------------------------------------------------
  Configuration
-------------------------------------------------------------------------------}

-- | Select transitive dependencies?
data ProgramSlicing =
    -- | Select declarations using the selection predicate /and/ their transitive
    -- dependencies.
    EnableProgramSlicing
  | DisableProgramSlicing
  deriving stock (Show, Eq)

instance Default ProgramSlicing where
  def :: ProgramSlicing
  def = DisableProgramSlicing

data SelectConfig = SelectConfig {
      programSlicing     :: ProgramSlicing
    , selectionPredicate :: Boolean SelectionPredicate
    }
  deriving stock (Show, Eq)

{-------------------------------------------------------------------------------
  Trace messages
-------------------------------------------------------------------------------}

data SelectReason =
    -- | The user actively selects the declarations.
    SelectionRoot
    -- | The user has activated program slicing, and the declaration is a
    -- transitive dependency of a selection root.
  | TransitiveDependency
  deriving stock (Show, Eq)

instance PrettyForTrace SelectReason where
  prettyForTrace = \case
    SelectionRoot        -> "direct selection predicate match"
    TransitiveDependency -> "transitive dependency"

data SelectStatus =
    NotSelected
  | Selected SelectReason
  deriving stock (Show)

data TransitiveDependencyMissing =
    -- | Transitive dependency is unusable
    TransitiveDependencyUnusable C.DeclId Unusable
    -- | Transitive dependency is not selected
  | TransitiveDependencyNotSelected
      C.DeclId
      [SingleLoc C.DeclPath]
      DeclDB.NotSelectedReason
  deriving stock (Show)

instance PrettyForTrace TransitiveDependencyMissing where
  prettyForTrace = \case
      TransitiveDependencyUnusable i u ->
        let intro = "Transitive dependency unusable:"
        in  PP.hang intro 2 $ prettyForTrace $ C.WithLocationInfo{
                loc = C.declIdLocationInfo i $
                  C.declLocsToList $ DeclDB.unusableToLoc u
              , msg = u
              }
      TransitiveDependencyNotSelected i ls DeclDB.Omitted ->
        let intro =
              "Transitive dependency omitted by prescriptive binding specification:"
        in  PP.hang intro 2 $ prettyForTrace $ C.declIdLocationInfo i ls
      TransitiveDependencyNotSelected i ls DeclDB.Deselected ->
        let intro = "Transitive dependency not selected:"
        in  PP.hang intro 2 $ PP.vcat [
                prettyForTrace $ C.declIdLocationInfo i ls
              , "Adjust the selection predicate or enable program slicing"
              ]

-- | Select trace messages
data SelectMsg =
    -- | Selection status: 'NotSelected' for each declaration that is not
    -- selected, except external ones; 'Selected' for each selected declaration
    -- that is usable, not omitted, and has no missing transitive dependency.
    SelectStatusInfo SelectStatus
    -- | The user has selected a declaration, but some of its transitive
    -- dependencies are missing.
  | TransitiveDependenciesMissing SelectReason [TransitiveDependencyMissing]
    -- | The user has selected a deprecated declaration. Maybe they want to
    -- de-select the deprecated declaration?
  | SelectDeprecated SelectReason
    -- | Delayed message of an earlier pass
  | SelectDelayedMsg DelayedMsg
    -- | A directly or transitively selected declaration is unusable.
  | SelectUnusable UnusableReason
  | SelectConflict
  | SelectMangleNamesSquashed SquashTarget
    -- | Inform the user that no declarations matched the selection predicate.
  | SelectNoDeclarationsMatched
    -- | Summary of the number of selected macros that hs-bindgen failed to
    -- translate.
  | SelectMacrosDropped Int
    -- | A selected macro falls back to its raw token spellings
  | SelectMacroFallback MacroLangFailure
    -- | Summary of the number of selected macros that fall back
  | SelectMacrosFallback Int
  deriving stock (Show)

instance PrettyForTrace SelectMsg where
  prettyForTrace = \case
      SelectStatusInfo NotSelected ->
        "Not selected"
      SelectStatusInfo (Selected r) ->
        "Selected (" >< prettyForTrace r >< ")"
      TransitiveDependenciesMissing s xs ->
        couldNotSelectWithReason s $
          PP.vcat $ map prettyForTrace xs
      SelectDeprecated r ->
        withSelectReason r "Selected a deprecated declaration"
      SelectDelayedMsg x ->
        during x $ prettyForTrace x
      SelectUnusable reason -> case reason of
        NotAttempted x ->
          couldNotSelect $ PP.hang "Parse not attempted: " 2 $ prettyForTrace x
        ParseFailed x ->
          couldNotSelect $ prettyForTrace x
        UndefedMacro ->
          couldNotSelect $ "This macro is #undef'ed somewhere"
        PassFailed (MangleNamesFailed x) ->
          couldNotSelect $ prettyForTrace x
        PassFailed (MacroFailed x) ->
          couldNotSelect $ prettyForTrace x
        PassFailed (TranslateTypesFailed x) ->
          couldNotSelect $ prettyForTrace x
      SelectConflict ->
        couldNotSelect "Conflicting declarations"
      SelectMangleNamesSquashed target -> PP.hsep [
          "Squashed typedef to"
        , prettyForTrace target.c
        ]
      SelectNoDeclarationsMatched ->
        "No declarations matched the selection predicate"
      SelectMacrosDropped n ->
        PP.string $
          show n
            <> (if n == 1 then " macro failed to translate; "
                          else " macros failed to translate; ")
            <> "use --log-enable-macro-warnings for details"
      SelectMacroFallback x ->
        PP.hang "Falling back to raw tokens:" 2 $ prettyForTrace x
      SelectMacrosFallback n ->
        PP.string $
          show n
            <> (if n == 1 then " macro falls back to raw tokens; "
                          else " macros fall back to raw tokens; ")
            <> "use --log-enable-macro-warnings for details"
    where
      during :: IsTrace l e => e -> CtxDoc -> CtxDoc
      during x = PP.hang (PP.string ("During " <> (getTraceId x).id <> ":")) 2

      couldNotSelectStr :: CtxDoc
      couldNotSelectStr = "Could not select declaration"

      couldNotSelect :: CtxDoc -> CtxDoc
      couldNotSelect x = PP.hang (couldNotSelectStr >< ":") 2 x

      withSelectReason :: SelectReason -> CtxDoc -> CtxDoc
      withSelectReason r x = x <+> "(" >< prettyForTrace r >< ")"

      couldNotSelectWithReason :: SelectReason -> CtxDoc -> CtxDoc
      couldNotSelectWithReason r x =
        let intro = withSelectReason r couldNotSelectStr >< ":"
        in  PP.hang intro 2 x

instance IsTrace Level SelectMsg where
  getDefaultLogLevel = \case
    SelectStatusInfo{}                       -> Info
    TransitiveDependenciesMissing{}          -> Warning
    SelectDeprecated{}                       -> Notice
    SelectDelayedMsg x                       -> getDefaultLogLevel x
    SelectUnusable r -> case r of
      NotAttempted{} -> Warning
      ParseFailed x  -> getDefaultLogLevel x
      UndefedMacro   -> Warning
      PassFailed x   -> getDefaultLogLevel x
    SelectConflict{}                         -> Warning
    SelectMangleNamesSquashed{}              -> Notice
    SelectNoDeclarationsMatched              -> Warning
    SelectMacrosDropped{}                    -> Notice
    SelectMacroFallback{}                    -> Info
    SelectMacrosFallback{}                   -> Notice
  getSource  = const HsBindgen
  getTraceId = \case
    SelectStatusInfo{}                       -> "select"
    TransitiveDependenciesMissing{}          -> "select"
    SelectDeprecated{}                       -> "select"
    SelectDelayedMsg x                       -> "select-" <> getTraceId x
    SelectUnusable r -> case r of
      NotAttempted{} -> "select-parse"
      ParseFailed x  -> "select-" <> getTraceId x
      UndefedMacro   -> "select"
      PassFailed x   -> "select-" <> getTraceId x
    SelectConflict{}                         -> "select"
    SelectMangleNamesSquashed{}              -> "select-mangle-names-squashed"
    SelectNoDeclarationsMatched              -> "select"
    SelectMacrosDropped{}                    -> "select-dropped-macros"
    SelectMacroFallback{}                    -> "select-macro-fallback"
    SelectMacrosFallback{}                   -> "select-fallback-macros"

{-------------------------------------------------------------------------------
  CoercePass
-------------------------------------------------------------------------------}

instance CoercePassAnonRef ResolveInstances Select where
  coercePassAnonRef _ = coercePass

instance CoercePassId ResolveInstances Select

instance CoercePassTypes ResolveInstances Select where
  coercePassTypes _ = coercePass

instance CoercePassTypeFunArg ResolveInstances Select where
  coercePassTypeFunArg _ = coercePass

instance CoercePassMacroId ResolveInstances Select

instance CoercePassMacroUnderlying ResolveInstances Select where
  coercePassMacroUnderlying _ = coercePass

instance CoercePassMacroBody ResolveInstances Select where
  coercePassMacroBody _ = coercePassParam

instance CoercePassAnn "FunctionArg" ResolveInstances Select where
  coercePassAnn _ = coercePass

instance CoercePassAnn "FunctionRes" ResolveInstances Select where
  coercePassAnn _ = coercePass

instance CoercePassAnn "IndirectField" ResolveInstances Select where
  coercePassAnn _ = coercePass

instance CoercePassAnn "TypeFunArg" ResolveInstances Select

instance CoercePassCommentDecl ResolveInstances Select where
  coercePassCommentDecl _ = fmap coercePass
