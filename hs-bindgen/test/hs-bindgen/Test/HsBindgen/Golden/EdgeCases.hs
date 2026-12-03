-- | Golden tests: edge cases
module Test.HsBindgen.Golden.EdgeCases (testCases) where

import System.FilePath ((<.>), (</>))

import HsBindgen.Config.ClangArgs
import HsBindgen.Config.Internal
import HsBindgen.Frontend.DeclDB (PassFailure (TranslateTypesFailed),
                                  Unusable (..), UnusableReason (ParseFailed))
import HsBindgen.Frontend.Pass.Select.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.Error (FunPositionError (FunPositionNoFFIType),
                                                     TranslateTypesError (TranslateTypesFunctionError))
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass.Msg (DelayedTranslateTypesMsg (TranslateTypesFunctionFFITypes),
                                                          FFITypesMsg (FFITypesExtBindingNotSpecified))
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
      defaultTest "edge-cases/aux_funptr_newtypes"
    , defaultTest "edge-cases/distilled_lib_1"
    , defaultTest "edge-cases/enum_as_array_size"
    , defaultTest "edge-cases/enum_bitfield"
    , defaultTest "edge-cases/flam_functions"
    , defaultTest "edge-cases/flam_global"
    , defaultTest "edge-cases/flam_typedef"
    , defaultTest "edge-cases/flam"
    , defaultTest "edge-cases/mangle_fun_param_names"
    , defaultTest "edge-cases/names"
    , defaultTest "edge-cases/prelude_names"
    , defaultTest "edge-cases/spec_examples"
    , defaultTest "edge-cases/typedef_bitfield"
    , defaultTest "edge-cases/unnamed_type_multiple_fields"
    , defaultTest "edge-cases/unnamed_type_multiple_typedefs"
    , defaultTest "edge-cases/uses_utf8"
      -- Bespoke tests
    , test_adios
    , test_block_typedef
    , test_clang_generated_collision
    , test_duplicate
    , test_duplicate_record_field
    , test_headers
    , test_include_macro
    , test_iterator
    , test_ordinary_unnamed_decl
    , test_select_no_match
    , test_thread_local
    , test_unsupported_builtin
    , test_void_types
    , test_void_types_external
    ]

{-------------------------------------------------------------------------------
  Individual test definitions
-------------------------------------------------------------------------------}

test_adios :: TestCase
test_adios =
    defaultTest "edge-cases/adios"
      & #cStandard .~ c11

test_block_typedef :: TestCase
test_block_typedef =
    defaultTest "edge-cases/block_typedef_parent"
      & #otherHeaders .~ ["edge-cases/block_typedef_child.h"]
      & #onBoot       .~ ( #clangArgs % #enableBlocks .~ True )
      & #onFrontend   .~ ( #selectionPredicate .~ BIf (SelectHeader FromAllHeaders) )

test_clang_generated_collision :: TestCase
test_clang_generated_collision =
    defaultTest "edge-cases/clang_generated_collision"
      & #clangVersion   .~ Just (>= (16, 0, 0))
      & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
            MatchSelect name SelectConflict{} ->
              Just $ Expected name
            MatchSelect _ (MatchTransMissing [MatchTransUnusable UnusableConflict{}]) ->
              Just Tolerated
            _otherwise ->
              Nothing
          )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["struct foo"]

test_duplicate :: TestCase
test_duplicate =
    defaultTest "edge-cases/duplicate"
      & #otherHeaders .~ ["edge-cases/duplicate_macro.h"]
      & #onFrontend .~ (\cfg -> cfg
          & #selectionPredicate .~ BOr
              (BIf $ SelectDecl (DeclNameMatches "function"))
              (BIf $ SelectDecl (DeclNameMatches "duplicate"))
          & #programSlicing .~ EnableProgramSlicing
          )
      & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
            MatchSelect name SelectConflict{} ->
              Just $ Expected (name, "conflict")
            MatchSelect name (MatchTransMissing [MatchTransUnusable UnusableConflict{}]) ->
              Just $ Expected (name, "transitive conflict")
            _otherwise ->
               Nothing
          )
  where
    declsWithMsgs :: [(C.DeclName, String)]
    declsWithMsgs = [
          ("macro duplicate", "conflict")
        , ("duplicate",       "conflict")
        , ("function",        "transitive conflict")
        ]

test_duplicate_record_field :: TestCase
test_duplicate_record_field =
    defaultTest "edge-cases/duplicate_record_field"
      & #onFrontend .~ (\cfg -> cfg
            & #fieldNamingStrategy .~ OmitFieldPrefixes
          )

test_headers :: TestCase
test_headers =
    testTraceSimple "edge-cases/headers" $ \case
      MatchNoDeclarations ->
        Just $ Expected ()
      _otherwise ->
        Nothing

test_include_macro :: TestCase
test_include_macro =
    defaultTest "edge-cases/include_macro_parent"
      & #otherHeaders .~ ["edge-cases/include_macro_child.h"]
      & #onFrontend .~ ( #selectionPredicate .~ BIf (SelectHeader FromAllHeaders) )

test_iterator :: TestCase
test_iterator =
    defaultTest "edge-cases/iterator"
      & #clangVersion .~ Just (>= (15, 0, 0))
      & #cStandard    .~ c23
      & #onBoot       .~ ( #clangArgs % #enableBlocks .~ True )

test_ordinary_unnamed_decl :: TestCase
test_ordinary_unnamed_decl =
    defaultTest "edge-cases/ordinary_unnamed_decl_parent"
      & #otherHeaders .~ ["edge-cases/ordinary_unnamed_decl_child.h"]
      & #onFrontend .~ ( #selectionPredicate .~ BIf (SelectHeader FromAllHeaders) )

test_select_no_match :: TestCase
test_select_no_match =
    defaultTest "edge-cases/select_no_match"
      & #onFrontend .~ ( #selectionPredicate .~
            BIf (SelectDecl (DeclNameMatches "this_pattern_will_never_match"))
          )
      & #tracePredicate .~ singleTracePredicate (\case
            MatchNoDeclarations ->
              Just $ Expected ()
            _otherwise ->
              Nothing
          )

test_thread_local :: TestCase
test_thread_local =
    defaultTest "edge-cases/thread_local"
      & #clangVersion   .~ Just (>= (16, 0, 0))
      & #cStandard    .~ c23
      & #tracePredicate .~ singleTracePredicate (\case
            MatchDelayed _name ParseUnsupportedTLS ->
              Just $ Expected ()
            _otherwise ->
              Nothing
          )

test_unsupported_builtin :: TestCase
test_unsupported_builtin =
    testTraceMulti "edge-cases/unsupported_builtin" declsWithMsgs $ \case
      MatchDelayed name (ParseUnsupportedBuiltin "__builtin_va_list") ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["va_list"]

test_void_types :: TestCase
test_void_types =
  defaultTest "edge-cases/void_types"
    & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
          MatchUnusable name (ParseFailed ParseUnsupportedVoidGlobal)
            | name `elem` unsupportedVoidGlobals
            -> Just $ Expected name
          MatchPassFailed name (TranslateTypesFailed (TranslateTypesFunctionError (FunPositionNoFFIType{} :| [])))
            | name `elem` noFFITypes
            -> Just $ Expected name
          _otherwise ->
            Nothing
        )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = concat [
        unsupportedVoidGlobals
      , noFFITypes
      ]

    -- ParseUnsupportedVoidGlobal
    unsupportedVoidGlobals :: [C.DeclName]
    unsupportedVoidGlobals = [
          "xyzzy",   "fnord"
      , "a_xyzzy", "a_fnord"
      , "b_xyzzy", "b_fnord"
      , "c_xyzzy", "c_fnord"
      , "d_xyzzy", "d_fnord"
      , "e_xyzzy", "e_fnord"
      , "f_xyzzy", "f_fnord"
      , "g_xyzzy", "g_fnord"
      ]

    -- FunPositionNoFFIType
    noFFITypes :: [C.DeclName]
    noFFITypes = [
        "a_foo", "a_baz"
      , "b_foo", "b_baz"
      , "c_foo", "c_baz"
      , "d_foo", "d_baz"
      , "e_foo", "e_baz"
      , "f_foo", "f_baz"
      ]

test_void_types_external :: TestCase
test_void_types_external =
  defaultTest "edge-cases/void_types_external"
    & #specExternal .~
        [ foldr (</>) ("void_types_external" <.> "yaml")
                      ["test-artefacts", "headers", "golden", "edge-cases"] ]
    & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
          MatchUnusable name (ParseFailed ParseUnsupportedVoidGlobal)
            | name `elem` unsupportedVoidGlobals
            -> Just $ Expected name
          MatchPassFailed name (TranslateTypesFailed (TranslateTypesFunctionError (FunPositionNoFFIType{} :| [])))
            | name `elem` noFFITypes
            -> Just $ Expected name
          MatchDelayedTranslateTypes name (TranslateTypesFunctionFFITypes _ FFITypesExtBindingNotSpecified{})
            | name `elem` noExtFFITypes
            -> Just $ Expected name
          _otherwise ->
            Nothing
        )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = concat [
        unsupportedVoidGlobals
      , noFFITypes
      , noExtFFITypes
      ]

    -- ParseUnsupportedVoidGlobal
    unsupportedVoidGlobals :: [C.DeclName]
    unsupportedVoidGlobals = [
          "xyzzy",   "fnord"
      , "a_xyzzy", "a_fnord"
      , "b_xyzzy", "b_fnord"
      ]

    -- FunPositionNoFFIType
    noFFITypes :: [C.DeclName]
    noFFITypes = [
        "a_foo", "a_baz"
      , "b_foo", "b_baz"
      ]

    -- FFITypesExtBindingNotSpecified
    noExtFFITypes :: [C.DeclName]
    noExtFFITypes = [
        "a_foo", "a_baz"
      , "b_foo", "b_baz"
      ]
