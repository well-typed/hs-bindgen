-- | Pattern synonyms for working with traces
module Test.Common.HsBindgen.Trace.Patterns (
    -- * Clang
    pattern MatchDiagnosticOption
  , pattern MatchDiagnosticCategory
  , matchDiagnosticSpelling
    -- * Parse
  , pattern MatchImmediate
  , pattern MatchDelayed
  , pattern MatchDelayedImplicitField
    -- * Doxygen
  , pattern MatchDoxygen
    -- * PrepareReparse
  , pattern MatchImmediatePrepareReparse
  , pattern MatchDelayedPrepareReparse
    -- * ReparseMacroExpansions
  , pattern MatchImmediateReparseMacroExpansions
  , pattern MatchDelayedReparseMacroExpansions
    -- * ResolveBindingSpecs
  , pattern MatchBindingSpec
  , pattern MatchResolveBindingSpecs
    -- * MangleNames
  , pattern MatchDelayedMangleNames
    -- * TranslateTypes
  , pattern MatchDelayedTranslateTypes
    -- * ResolveInstances
  , pattern MatchDelayedResolveInstances
    -- * Select
  , pattern MatchNoDeclarations
  , pattern MatchMacrosDropped
  , pattern MatchMacroFallback
  , pattern MatchMacrosFallback
  , pattern MatchSelect
  , pattern MatchUnusable
  , pattern MatchPassFailed
  , pattern MatchTransMissing
  , pattern MatchTransNotSelected
  , pattern MatchTransOmitted
  , pattern MatchTransUnusable
    -- * FunPtrInstances
  , pattern MatchFunPtrInstances
  ) where

import Data.Text qualified as Text

import HsBindgen.Doxygen (DoxygenMsg)
import HsBindgen.Frontend.DeclDB
import HsBindgen.Frontend.DelayedMsg
import HsBindgen.Frontend.Pass.FunPtrInstances.IsPass.Msg (FunPtrInstancesMsg)
import HsBindgen.Frontend.Pass.MangleNames.IsPass.Msg (DelayedMangleNamesMsg)
import HsBindgen.Frontend.Pass.Parse.Msg (ParseImplicitFieldsMsg)
import HsBindgen.Frontend.Pass.PrepareReparse.IsPass.Msg (DelayedPrepareReparseMsg,
                                                          PrepareReparseMsg)
import HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass (ReparseMacroExpansions)
import HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass.Msg (DelayedReparseMacroExpansionsMsg)
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg (DelayedResolveInstancesMsg)
import HsBindgen.Frontend.Pass.Select.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass.Msg (DelayedTranslateTypesMsg)
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass.Msg (PassMsg (Msg))
import HsBindgen.Macro.Error (MacroLangFailure)
import HsBindgen.TraceMsg

{-------------------------------------------------------------------------------
  Clang
-------------------------------------------------------------------------------}

pattern MatchDiagnosticOption :: Text -> TraceMsg
pattern MatchDiagnosticOption x <- TraceFrontend (
      FrontendClang (
          ClangDiagnostic Diagnostic{diagnosticOption = Just x}
        )
    )

pattern MatchDiagnosticCategory :: Text -> TraceMsg
pattern MatchDiagnosticCategory x <- TraceFrontend (
      FrontendClang (
          ClangDiagnostic (diagnosticCategoryText -> x)
        )
    )

matchDiagnosticSpelling :: Text -> TraceMsg -> Maybe Text
matchDiagnosticSpelling text = \case
    TraceFrontend (
        FrontendClang (
            ClangDiagnostic diag
          )
      ) ->
      if text `Text.isInfixOf` diag.diagnosticSpelling
        then Just diag.diagnosticSpelling
        else Nothing
    _otherwise ->
      Nothing

{-------------------------------------------------------------------------------
  Parse
-------------------------------------------------------------------------------}

pattern MatchImmediate :: C.DeclName -> ImmediateParseMsg -> TraceMsg
pattern MatchImmediate name x <- TraceFrontend (
      FrontendParse C.WithLocationInfo{
          loc = C.locationInfoName -> Just name
        , msg = x
        }
    )

pattern MatchDelayed :: C.DeclName -> DelayedParseMsg -> TraceMsg
pattern MatchDelayed name x <- MatchSelect name (matchDelayed -> Just x)

pattern MatchDelayedImplicitField ::
     C.DeclName
  -> ParseImplicitFieldsMsg
  -> TraceMsg
pattern MatchDelayedImplicitField name x <- MatchDelayed name (ParseImplicitFieldFailed x)

{-------------------------------------------------------------------------------
  Doxygen
-------------------------------------------------------------------------------}

pattern MatchDoxygen :: DoxygenMsg -> TraceMsg
pattern MatchDoxygen x <- TraceFrontend (FrontendDoxygen x)

{-------------------------------------------------------------------------------
  PrepareReparse
-------------------------------------------------------------------------------}

pattern MatchImmediatePrepareReparse :: PrepareReparseMsg -> TraceMsg
pattern MatchImmediatePrepareReparse x <- TraceFrontend (
      FrontendPrepareReparse x
    )

pattern MatchDelayedPrepareReparse ::
     C.DeclName
  -> DelayedPrepareReparseMsg
  -> TraceMsg
pattern MatchDelayedPrepareReparse name x <- MatchSelect name (matchDelayedPrepareReparse -> Just x)

matchDelayedPrepareReparse :: SelectMsg -> Maybe DelayedPrepareReparseMsg
matchDelayedPrepareReparse = \case
    SelectDelayedMsg (DelayedPrepareReparse x) -> Just x
    _otherwise -> Nothing

{-------------------------------------------------------------------------------
  ReparseMacroExpansions
-------------------------------------------------------------------------------}

pattern MatchImmediateReparseMacroExpansions :: Msg ReparseMacroExpansions -> TraceMsg
pattern MatchImmediateReparseMacroExpansions x <- TraceFrontend (
      FrontendReparseMacroExpansions x
    )

pattern MatchDelayedReparseMacroExpansions ::
     C.DeclName
  -> DelayedReparseMacroExpansionsMsg
  -> TraceMsg
pattern MatchDelayedReparseMacroExpansions name x <- MatchSelect name (matchDelayedReparseMacroExpansions -> Just x)

matchDelayedReparseMacroExpansions :: SelectMsg -> Maybe DelayedReparseMacroExpansionsMsg
matchDelayedReparseMacroExpansions = \case
    SelectDelayedMsg (DelayedReparseMacroExpansions x) -> Just x
    _otherwise -> Nothing

{-------------------------------------------------------------------------------
  ResolveBindingSpecs
-------------------------------------------------------------------------------}

pattern MatchBindingSpec :: BindingSpecMsg -> TraceMsg
pattern MatchBindingSpec x <- TraceBoot (
      BootBindingSpec x
    )

pattern MatchResolveBindingSpecs :: C.DeclName -> ResolveBindingSpecsMsg -> TraceMsg
pattern MatchResolveBindingSpecs name x <- TraceFrontend (
      FrontendResolveBindingSpecs C.WithLocationInfo{
           loc = C.locationInfoName -> Just name
         , msg = x
        }
    )

{-------------------------------------------------------------------------------
  MangleNames
-------------------------------------------------------------------------------}

pattern MatchDelayedMangleNames :: C.DeclName -> DelayedMangleNamesMsg -> TraceMsg
pattern MatchDelayedMangleNames name x <- MatchSelect name (SelectDelayedMsg (DelayedMangleNames x))

{-------------------------------------------------------------------------------
  TranslateTypes
-------------------------------------------------------------------------------}

pattern MatchDelayedTranslateTypes :: C.DeclName -> DelayedTranslateTypesMsg -> TraceMsg
pattern MatchDelayedTranslateTypes name x <- MatchSelect name (SelectDelayedMsg (DelayedTranslateTypes x))

{-------------------------------------------------------------------------------
  ResolveInstances
-------------------------------------------------------------------------------}

pattern MatchDelayedResolveInstances :: C.DeclName -> DelayedResolveInstancesMsg -> TraceMsg
pattern MatchDelayedResolveInstances name x <- MatchSelect name (SelectDelayedMsg (DelayedResolveInstances x))

{-------------------------------------------------------------------------------
  Select
-------------------------------------------------------------------------------}

pattern MatchNoDeclarations :: TraceMsg
pattern MatchNoDeclarations <- TraceFrontend (
      FrontendSelect C.WithLocationInfo{
          msg = SelectNoDeclarationsMatched
        }
    )

pattern MatchMacrosDropped :: Int -> TraceMsg
pattern MatchMacrosDropped n <- TraceFrontend (
      FrontendSelect C.WithLocationInfo{
          msg = SelectMacrosDropped n
        }
    )

pattern MatchMacroFallback :: C.DeclName -> MacroLangFailure -> TraceMsg
pattern MatchMacroFallback name x <- MatchSelect name (SelectMacroFallback x)

pattern MatchMacrosFallback :: Int -> TraceMsg
pattern MatchMacrosFallback n <- TraceFrontend (
      FrontendSelect C.WithLocationInfo{
          msg = SelectMacrosFallback n
        }
    )

pattern MatchSelect :: C.DeclName -> SelectMsg -> TraceMsg
pattern MatchSelect name x <- TraceFrontend (
      FrontendSelect C.WithLocationInfo{
          loc = C.locationInfoName -> Just name
        , msg = x
        }
    )

pattern MatchUnusable :: C.DeclName -> UnusableReason -> TraceMsg
pattern MatchUnusable name x <- MatchSelect name (SelectUnusable x)

-- | A later pass failed on the declaration
pattern MatchPassFailed :: C.DeclName -> PassFailure -> TraceMsg
pattern MatchPassFailed name x <-
  MatchUnusable name (PassFailed x)

-- | Transitive dependencies of a declaration are missing
pattern MatchTransMissing :: [TransitiveDependencyMissing] -> SelectMsg
pattern MatchTransMissing xs <- TransitiveDependenciesMissing _ xs

-- | A single transitive dependency of a declaration was not selected
pattern MatchTransNotSelected :: TransitiveDependencyMissing
pattern MatchTransNotSelected <- TransitiveDependencyNotSelected _ _ Deselected

-- | A single transitive dependency of a declaration is omitted
pattern MatchTransOmitted :: TransitiveDependencyMissing
pattern MatchTransOmitted <- TransitiveDependencyNotSelected _ _ Omitted

-- | A single transitive dependency of a declaration is unusable
pattern MatchTransUnusable :: Unusable -> TransitiveDependencyMissing
pattern MatchTransUnusable x <- TransitiveDependencyUnusable _ x

{-------------------------------------------------------------------------------
  Internal auxiliary
-------------------------------------------------------------------------------}

matchDelayed :: SelectMsg -> Maybe DelayedParseMsg
matchDelayed = \case
    SelectDelayedMsg (DelayedParse x)       -> Just x
    SelectUnusable (ParseFailed x)          -> Just x
    _otherwise                              -> Nothing

{-------------------------------------------------------------------------------
  FunPtrInstances
-------------------------------------------------------------------------------}

pattern MatchFunPtrInstances :: C.DeclName -> FunPtrInstancesMsg -> TraceMsg
pattern MatchFunPtrInstances name x <- TraceFrontend (
      FrontendFunPtrInstances C.WithLocationInfo{
          loc = C.locationInfoName -> Just name
        , msg = x
        }
    )
