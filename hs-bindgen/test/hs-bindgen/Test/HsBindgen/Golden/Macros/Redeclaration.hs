-- | Golden tests: macro redeclaration
module Test.HsBindgen.Golden.Macros.Redeclaration (testCases) where

import Control.Applicative

import HsBindgen.Config.Internal
import HsBindgen.Frontend.DeclDB (PassFailure (..),
                                  UnusableReason (UndefedMacro))
import HsBindgen.Frontend.Pass.PrepareReparse.IsPass.Msg (DelayedPrepareReparseMsg (PrepareReparseExpansionNotUnique))
import HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass.Msg
import HsBindgen.Frontend.Pass.Select.IsPass
import HsBindgen.Frontend.Predicate
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Macro.Error (MacroLangFailure (..))
import HsBindgen.TraceMsg
import HsBindgen.Util.Tracer

import Test.Common.HsBindgen.Trace.Patterns
import Test.Common.HsBindgen.Trace.Predicate
import Test.HsBindgen.Golden.Infra.TestCase
import Test.HsBindgen.Golden.Infra.TestCaseTree

{-------------------------------------------------------------------------------
  Test cases
-------------------------------------------------------------------------------}

testCases :: [TestCaseTree]
testCases = [
      -- * Macro types
      TestCaseLeaf test_type_different_undef
    , TestCaseLeaf test_type_different
    , TestCaseLeaf test_type_identical_semantics_undef
    , TestCaseLeaf test_type_identical_semantics
    , TestCaseLeaf test_type_identical_syntax_undef
    , TestCaseLeaf test_type_identical_syntax
      -- * Macro values
    , TestCaseLeaf test_value_different_undef
    , TestCaseLeaf test_value_different
    , TestCaseLeaf test_value_identical_undef
    , TestCaseLeaf test_value_identical
      -- * Others
    , TestCaseLeaf test_main_header
    , TestCaseLeaf test_noguard
    , TestCaseLeaf test_same_line_tag_field
    , TestCaseLeaf test_variadic
    ]

{-------------------------------------------------------------------------------
  Macro types
-------------------------------------------------------------------------------}

test_type_different_undef :: TestCase
test_type_different_undef =
    defaultTest_custom "macros/redeclaration/type/different_undef"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro T", "foo", "foo", "foo", "bar", "bar", "bar"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      MatchUnusable name@"macro T" UndefedMacro ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"foo" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"bar" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      _otherwise ->
        Nothing

test_type_different :: TestCase
test_type_different =
    defaultTest_custom "macros/redeclaration/type/different"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro T", "foo", "foo", "foo", "bar", "bar", "bar"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      (matchDiagnosticSpelling "macro redefined" -> Just _diag) ->
        Just $ Tolerated
      MatchSelect name@"macro T" SelectConflict{} ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"foo" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"bar" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      _otherwise ->
        Nothing

test_type_identical_semantics_undef :: TestCase
test_type_identical_semantics_undef =
    defaultTest_custom "macros/redeclaration/type/identical_semantics_undef"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro T", "foo", "foo", "foo", "bar", "bar", "bar"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      MatchUnusable name@"macro T" UndefedMacro{} ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"foo" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"bar" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      _otherwise ->
        Nothing

test_type_identical_semantics :: TestCase
test_type_identical_semantics =
    defaultTest_custom "macros/redeclaration/type/identical_semantics"

test_type_identical_syntax_undef :: TestCase
test_type_identical_syntax_undef =
    defaultTest_custom "macros/redeclaration/type/identical_syntax_undef"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro A", "macro T", "foo", "foo", "foo", "bar", "bar", "bar"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      -- The definitions of @T@ are identical, but @T@ inherits the ambiguity
      -- of @A@, so it conflicts too.
      MatchUnusable name@"macro A" UndefedMacro{} ->
        Just $ Expected name
      MatchSelect name@"macro T" SelectConflict{} ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"foo" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"bar" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      _otherwise ->
        Nothing

test_type_identical_syntax :: TestCase
test_type_identical_syntax =
    defaultTest_custom "macros/redeclaration/type/identical_syntax"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro A", "macro T", "foo", "foo", "foo", "bar", "bar", "bar"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      (matchDiagnosticSpelling "macro redefined" -> Just _diag) ->
        Just $ Tolerated
      -- The definitions of @T@ are identical, but @T@ inherits the ambiguity
      -- of @A@, so it conflicts too.
      MatchSelect name@"macro A" SelectConflict{} ->
        Just $ Expected name
      MatchSelect name@"macro T" SelectConflict{} ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"foo" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"foo" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      MatchDelayedPrepareReparse name@"bar" PrepareReparseExpansionNotUnique{} ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" (ReparseMacroExpansionUnknownType "T") ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"bar" ReparseMacroExpansionsLanC{} ->
        Just $ Expected name
      _otherwise ->
        Nothing
{-------------------------------------------------------------------------------
  Macro values
-------------------------------------------------------------------------------}

test_value_different_undef :: TestCase
test_value_different_undef =
    defaultTest_custom "macros/redeclaration/value/different_undef"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro A"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      MatchUnusable name@"macro A" UndefedMacro{} ->
        Just $ Expected name
      MatchNoDeclarations ->
        Just $ Tolerated
      _otherwise ->
        Nothing

test_value_different :: TestCase
test_value_different =
    defaultTest_custom "macros/redeclaration/value/different"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro A"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      (matchDiagnosticSpelling "macro redefined" -> Just _diag) ->
        Just $ Tolerated
      MatchSelect name@"macro A" SelectConflict{} ->
        Just $ Expected name
      MatchNoDeclarations ->
        Just $ Tolerated
      _otherwise ->
        Nothing

test_value_identical_undef :: TestCase
test_value_identical_undef =
    defaultTest_custom "macros/redeclaration/value/identical_undef"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro A"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      MatchUnusable name@"macro A" UndefedMacro{} ->
        Just $ Expected name
      MatchNoDeclarations ->
        Just $ Tolerated
      _otherwise ->
        Nothing

test_value_identical :: TestCase
test_value_identical =
    defaultTest_custom "macros/redeclaration/value/identical"

{-------------------------------------------------------------------------------
  Others
-------------------------------------------------------------------------------}

-- | A macro defined identically in an included header and in the main header
test_main_header :: TestCase
test_main_header =
    defaultTest_custom "macros/redeclaration/main_header"
      & #otherHeaders .~ ["macros/redeclaration/main_header_inner.h"]

-- | A header without include guard, included twice
test_noguard :: TestCase
test_noguard =
    defaultTest_custom "macros/redeclaration/noguard"
      & #otherHeaders .~ ["macros/redeclaration/noguard_inner.h"]
      -- @G@ is defined in @noguard_inner.h@, which is not a main header, so the
      -- default selection predicate would deselect it.
      & #onFrontend .~ (\cfg -> cfg
          & #selectionPredicate .~ BIf (SelectHeader FromAllHeaders)
          )

-- | A tag macro expansion must not leak into a same-line field.
--
-- @A@ (redefined differently, hence ambiguous and conflicting) expands to the
-- struct tag; @B@ expands to the field type. Only @B@ belongs to the field's
-- reparse info, so no reparse-related messages should be emitted for the
-- struct. The default predicate flags any such message as unexpected, so a
-- regression of the same-line mis-attribution fails this test.
test_same_line_tag_field :: TestCase
test_same_line_tag_field =
    defaultTest_custom "macros/redeclaration/same_line_tag_field"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro A"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      MatchUnusable name@"macro A" UndefedMacro{} ->
        Just $ Expected name
      _otherwise ->
        Nothing

-- | Regression test for issue #2245, where variadic macros were parsed as
-- object-like macros instead of function-like macros in the context of the
-- @isExpansionUnique@ query
--
-- <https://github.com/well-typed/hs-bindgen/issues/2245>
test_variadic :: TestCase
test_variadic =
    defaultTest_custom "macros/redeclaration/variadic"
      & #tracePredicate .~ multiTracePredicate_custom expected trace
  where
    expected :: [C.DeclName]
    expected = ["macro A", "macro ID", "T"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      MatchUnusable name@"macro A" UndefedMacro{} ->
        Just $ Expected name
      MatchPassFailed name@"macro ID" (MacroFailed FailedParse{}) ->
        Just $ Expected name
      MatchDelayedReparseMacroExpansions name@"T" (ReparseMacroExpansionUnknownType "ID") ->
        Just $ Expected name
      _otherwise ->
        Nothing

{-------------------------------------------------------------------------------
  Custom
-------------------------------------------------------------------------------}

defaultTest_custom :: FilePath -> TestCase
defaultTest_custom path =
    defaultTest path
      & #tracePredicate .~ defaultTracePredicate_custom

defaultTracePredicate_custom :: TracePredicate Level TraceMsg
defaultTracePredicate_custom = multiTracePredicate_custom @() [] (const Nothing)

multiTracePredicate_custom :: forall b.
     (Ord b, RenderLabel b)
  => [b]
  -> (TraceMsg -> Maybe (TraceExpectation b))
  -> TracePredicate Level TraceMsg
multiTracePredicate_custom expected predicate = multiTracePredicate expected predicate'
  where
    predicate' x = predicate x <|> defaultPredicate x

    -- NOTE: though messages related to reparsing are most often info-level or
    -- below, this predicate marks all reparse-related trace messages as
    -- unexpected so that we can precisely test every message
    defaultPredicate :: TraceMsg -> Maybe (TraceExpectation b)
    defaultPredicate x
      | getDefaultLogLevel x == Debug
      = Just Tolerated
      | otherwise
      = case x of
          -- Parse (macro)
          MatchPassFailed _info (MacroFailed FailedParse{}) ->
            Just Unexpected
          -- PrepareReparse
          MatchImmediatePrepareReparse _ ->
            Just Unexpected
          MatchDelayedPrepareReparse _info _ ->
            Just Unexpected
          -- ReparseMacroExpansions
          MatchImmediateReparseMacroExpansions _ ->
            Just Unexpected
          MatchDelayedReparseMacroExpansions _info _ ->
            Just Unexpected
          _ -> Nothing
