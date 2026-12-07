-- | Golden tests: declarations
module Test.HsBindgen.Golden.Declarations (testCases) where

import HsBindgen.Config.Internal
import HsBindgen.Frontend.DeclDB (PassFailure (..))
import HsBindgen.Frontend.Pass.MangleNames.Error
import HsBindgen.Frontend.Predicate
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.TraceMsg

import Test.Common.HsBindgen.Trace.Patterns
import Test.Common.HsBindgen.Trace.Predicate
import Test.HsBindgen.Golden.Infra.TestCase
import Test.HsBindgen.Resources

{-------------------------------------------------------------------------------
  Test cases
-------------------------------------------------------------------------------}

testCases :: [TestCase]
testCases = [
      -- Default tests
      defaultTest "declarations/declarations_required_for_scoping"
    , defaultTest "declarations/forward_declaration"
    , test_forward_declared_enum
    , defaultTest "declarations/opaque_declaration"
      -- Bespoke tests
    , test_declaration_unselected_b
    , test_definitions
    , test_duplicate_field_name_omit
    , test_failing_tentative_definitions_linkage
    , test_field_name_reuse_omit
    , test_name_collision
    , test_name_collision_aux
    , test_redeclaration
    , test_redeclaration_main_header
    , test_select_scoping
    , test_tentative_definitions
    ]

{-------------------------------------------------------------------------------
  Individual test definitions
-------------------------------------------------------------------------------}

test_declaration_unselected_b :: TestCase
test_declaration_unselected_b =
    defaultTest "declarations/declaration_unselected_b"
      & #otherHeaders .~ ["declarations/declaration_unselected_a.h"]
      & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
            MatchSelect name (MatchTransMissing [MatchTransNotSelected]) ->
              Just $ Expected name
            _otherwise ->
              Nothing
          )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["f"]

test_definitions :: TestCase
test_definitions =
    testTraceMulti "declarations/definitions" declsWithMsgs $ \case
      MatchDelayed name ParsePotentialDuplicateSymbol{} ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["foo", "n"]

test_duplicate_field_name_omit :: TestCase
test_duplicate_field_name_omit =
    defaultTest "declarations/duplicate_field_name_omit"
      & #onFrontend      .~ (\cfg -> cfg
            & #fieldNamingStrategy .~ OmitFieldPrefixes
          )
      & #tracePredicate  .~ multiTracePredicate declsWithMsgs (\case
            MatchPassFailed name (MangleNamesFailed (MangleNamesCollisionError DetectClashesDuplicateFieldName{})) ->
              Just $ Expected name
            _otherwise ->
              Nothing
          )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["struct S"]

test_failing_tentative_definitions_linkage :: TestCase
test_failing_tentative_definitions_linkage =
    failingTestLibclangMulti "declarations/failing/tentative_definitions_linkage" [(), ()] $ \case
      (matchDiagnosticSpelling "non-static declaration of" -> Just _diag) ->
        Just $ Expected ()
      MatchNoDeclarations ->
        Just $ Tolerated
      _otherwise ->
        Nothing

-- Under @OmitFieldPrefixes@ the generated module enables @NoFieldSelectors@, so
-- an unprefixed field name does not generate a top-level selector and can freely
-- coincide with a non-field declaration of the same name. Here @struct S@'s
-- field @foo@ shares a name with a global @foo@, and @struct T@'s field @bar@
-- with a function @bar@; none collide and all are generated and compile.
test_field_name_reuse_omit :: TestCase
test_field_name_reuse_omit =
    defaultTest "declarations/field_name_reuse_omit"
      & #onFrontend .~ (\cfg -> cfg
            & #fieldNamingStrategy .~ OmitFieldPrefixes
          )

-- This tests https://github.com/well-typed/hs-bindgen/issues/1373 and
-- https://github.com/well-typed/hs-bindgen/issues/2020.
--
-- It covers a cross-declaration collision (@union y@ vs @union Y@) and two
-- intra-declaration collisions: @enum Color { Color }@, whose tag and
-- enumerator share the C name; and @enum A { a }@ (issue #2020), where the tag
-- and the case-mangled enumerator both produce the Haskell name @A@.
test_name_collision :: TestCase
test_name_collision =
    testTraceMulti "declarations/name_collision" declsWithMsgs $ \case
      MatchPassFailed name (MangleNamesFailed (MangleNamesCollisionError DetectClashesCollision{})) ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs =
      ["union y", "union Y", "enum Color", "enum A", "struct S", "S_x"]

-- This tests sweep-2 collision detection for names derived in pass 2:
--
-- * A struct with a flexible array member generates @Foo_Aux@ (the FLAM
--   auxiliary type), which clashes with a top-level @foo_Aux@ declaration.
--
-- * A function-pointer typedef generates @Bar_Aux@ (the function-pointer
--   auxiliary type), which clashes with a top-level @bar_Aux@ declaration.
test_name_collision_aux :: TestCase
test_name_collision_aux =
    testTraceMulti "declarations/name_collision_aux" declsWithMsgs $ \case
      MatchPassFailed name (MangleNamesFailed (MangleNamesCollisionError DetectClashesCollision{})) ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["struct foo", "foo_Aux", "bar", "bar_Aux"]

test_redeclaration :: TestCase
test_redeclaration =
    defaultTest "declarations/redeclaration"
      & #cStandard      .~ c11
      & #tracePredicate .~ multiTracePredicate expected trace
  where
    expected :: [C.DeclName]
    expected = ["x"]

    trace :: TraceMsg -> Maybe (TraceExpectation C.DeclName)
    trace = \case
      MatchDelayed name ParsePotentialDuplicateSymbol{} ->
        Just $ Expected name
      _otherwise ->
        Nothing

-- | A function declared in an included header and in the main header
test_redeclaration_main_header :: TestCase
test_redeclaration_main_header =
    defaultTest "declarations/redeclaration_main_header"
      & #otherHeaders .~ ["declarations/redeclaration_main_header_inner.h"]

test_select_scoping :: TestCase
test_select_scoping =
    defaultTest "declarations/select_scoping"
      & #otherHeaders .~ ["declarations/select_scoping_header.h"]
      & #onFrontend .~ (\cfg -> cfg
          & #selectionPredicate .~ BIf (SelectHeader FromMainHeaders)
          )
      & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
            MatchSelect name (MatchTransMissing [MatchTransNotSelected]) ->
              Just $ Expected name
            _otherwise ->
              Nothing
          )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = [
          "ParsedAndSelected2"
        , "ParsedAndSelected3"
        ]

test_tentative_definitions :: TestCase
test_tentative_definitions =
    testTraceMulti "declarations/tentative_definitions" declsWithMsgs $ \case
      MatchDelayed name ParsePotentialDuplicateSymbol{} ->
        Just $ Expected name
      MatchDiagnosticOption "-Wno-extern-initializer" ->
        Just $ Tolerated
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["i1", "i2", "i3"]

-- | Forward-declared enum used in function signatures
--
-- <https://github.com/well-typed/hs-bindgen/issues/2353>
test_forward_declared_enum :: TestCase
test_forward_declared_enum =
    testTraceMulti "declarations/forward_declared_enum" declsWithMsgs $ \case
      MatchDelayed name ParseIncompleteEnumType ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["takes_e", "returns_e", "takes_e_ptr"]
