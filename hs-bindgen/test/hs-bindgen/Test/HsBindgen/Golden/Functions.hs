-- | Golden tests: functions
module Test.HsBindgen.Golden.Functions (testCases) where

import HsBindgen.Backend.Category
import HsBindgen.Config.ClangArgs
import HsBindgen.Config.Internal
import HsBindgen.Frontend.DeclDB (PassFailure (..), UnusableReason (..))
import HsBindgen.Frontend.Pass.FunPtrInstances.IsPass.Msg
import HsBindgen.Frontend.Pass.Parse.Result (NotAttemptedReason (..))
import HsBindgen.Frontend.Pass.ResolveInstances.Error (ResolveInstancesError (..))
import HsBindgen.Frontend.Pass.Select.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.Error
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
      defaultTest "functions/callbacks"
    , defaultTest "functions/circular_dependency_fun"
    , defaultTest "functions/fun_ptr_instances/array_param"
    , defaultTest "functions/fun_ptr_instances/const_void_result"
    , defaultTest "functions/fun_ptr_instances/duplicates"
    , defaultTest "functions/fun_ptr_instances/flam"
    , defaultTest "functions/fun_ptr_instances/squashed_typedef"
    , defaultTest "functions/fun_ptr_instances/typedef_of_typedef"
    , defaultTest "functions/heap_types/struct_const_member"
    , defaultTest "functions/heap_types/struct_const_typedef"
    , defaultTest "functions/heap_types/struct_const"
    , defaultTest "functions/heap_types/struct"
    , defaultTest "functions/heap_types/union_const_member"
    , defaultTest "functions/heap_types/union_const_typedef"
    , defaultTest "functions/heap_types/union_const"
    , defaultTest "functions/heap_types/union"
    , defaultTest "functions/typedef_funptr"
      -- Bespoke tests
    , test_decls_in_signature
    , test_fun_attributes
    , test_fun_attributes_conflict
    , test_fun_ptr_instances_array_typedef_param
    , test_fun_ptr_instances_deselected
    , test_fun_ptr_instances_struct_result
    , test_fun_ptr_instances_void_typedef_result
    , test_hash_defines
    , test_hash_defines_select_all
    , test_libc_builtins
    , test_not_visible_decl
    , test_serialized_missing_instances
    , test_simple_func
    , test_simple_func_rename
    , test_varargs
    , test_void_typedef_result
    ]

{-------------------------------------------------------------------------------
  Individual test definitions
-------------------------------------------------------------------------------}

test_decls_in_signature :: TestCase
test_decls_in_signature =
    testTraceMulti "functions/decls_in_signature" declsWithMsgs $ \case
      MatchDelayed name ParseDeclarationNotVisible{} ->
        Just $ Expected name
      MatchDelayed name ParseUnsupportedUnnamedInSignature{} ->
        Just $ Expected name
      MatchDiagnosticOption _diag ->
        Just $ Tolerated
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["f1", "f2", "f3", "f4", "f5"]

test_fun_attributes :: TestCase
test_fun_attributes =
    defaultTest "functions/fun_attributes"
      & #clangVersion   .~ Just (>= (15, 0, 0))
      & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
            MatchDelayed name ParseUnsupportedVariadicFunction ->
              Just $ Expected name
            MatchDelayed name ParseNonPublicVisibility ->
              Just $ Expected name
            MatchDelayed name ParsePotentialDuplicateSymbol{} ->
              Just $ Expected name
            MatchSelect name SelectDeprecated{} ->
              Just $ Expected name
            MatchUnusable name (NotAttempted PlatformUnavailable) ->
              Just $ Expected name
            _otherwise ->
              Nothing
          )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = [
          "my_printf"
        , "i"
        , "f3"
        , "old_fn_deprecated"
        , "old_fn_unavailable"
        ]

test_fun_attributes_conflict :: TestCase
test_fun_attributes_conflict =
    testTraceMulti "functions/fun_attributes_conflict" declsWithMsgs $ \case
      MatchDiagnosticOption "-Wno-ignored-attributes" ->
        Just Tolerated
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = []

-- | A function type with an array typedef argument does not get instances for
-- itself, but the newtype of a typedef of it does
test_fun_ptr_instances_array_typedef_param :: TestCase
test_fun_ptr_instances_array_typedef_param =
    testTraceMulti "functions/fun_ptr_instances/array_typedef_param" declsWithMsgs $ \case
      MatchFunPtrInstances name FunPtrInstancesTypeFamily{} ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["a"]

-- | Deselected declarations contribute no @ToFunPtr@ and @FromFunPtr@
-- instances, and no messages about them
test_fun_ptr_instances_deselected :: TestCase
test_fun_ptr_instances_deselected =
    defaultTest "functions/fun_ptr_instances/deselected"
      & #onFrontend .~ ( #selectionPredicate .~ BAnd
            (       BIf $ SelectHeader FromMainHeaders)
            (BNot $ BIf $ SelectDecl $ DeclNameMatches "^deselected")
          )

-- | A function type passing a struct by value does not get instances
test_fun_ptr_instances_struct_result :: TestCase
test_fun_ptr_instances_struct_result =
    testTraceMulti "functions/fun_ptr_instances/struct_result" declsWithMsgs $ \case
      MatchFunPtrInstances name FunPtrInstancesSerialized{} ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["h"]

-- | A function type with a typedef of @void@ as result type does not get
-- instances
--
-- @g@ and @F@ share the function type @IO V@, reported once, at @g@, which
-- comes first in output order.
test_fun_ptr_instances_void_typedef_result :: TestCase
test_fun_ptr_instances_void_typedef_result =
    testTraceMulti "functions/fun_ptr_instances/void_typedef_result" declsWithMsgs $ \case
      MatchFunPtrInstances name FunPtrInstancesPositionErrors{} ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["g", "k"]

-- | @#define@ root directives reach the generation /and/ compilation stage
--
-- The header does not preprocess without @MY_SIZE@, so PP\/TH fixture
-- compilation only succeeds if the directives are forwarded to the wrapper
-- source.
test_hash_defines :: TestCase
test_hash_defines =
    defaultTest "functions/hash_defines"
      & #hashDefines .~ hashDefines

-- | @--select-all@ selects root-header @#define@s
--
-- Without unwind tables, the Clang driver does not add
-- @-D__GCC_HAVE_DWARF2_CFI_ASM=1@, which @--select-all@ would select too.
test_hash_defines_select_all :: TestCase
test_hash_defines_select_all =
    testVariant "functions/hash_defines" (Just 1) "select_all"
      & #hashDefines .~ hashDefines
      & #onBoot      .~ ( #clangArgs % #argsAfter .~ [
                              "-fno-asynchronous-unwind-tables"
                            , "-fno-unwind-tables"
                            ] )
      & #onFrontend  .~ ( #selectionPredicate .~ BTrue)

hashDefines :: [C.HashDefine]
hashDefines = [
      C.HashDefine "MY_FEATURE" "1"
    , C.HashDefine "MY_SIZE"    "8"
    , C.HashDefine "MY_EMPTY"   ""
    ]

test_libc_builtins :: TestCase
test_libc_builtins =
    defaultTest "functions/libc_builtins"
      -- LLVM/Clang 22 reports __size_t as unexposed, so we skip these functions
      & #clangVersion .~ Just (\(major, _minor, _patch) -> major /= 22)

test_not_visible_decl :: TestCase
test_not_visible_decl =
    testTraceMulti "functions/not_visible_decl" declsWithMsgs $ \case
      MatchDelayed name ParseDeclarationNotVisible{} ->
        Just $ Expected name
      MatchDelayed name ParseUnsupportedUnnamedInSignature{} ->
        Just $ Expected name
      MatchDiagnosticOption _diag ->
        Just $ Tolerated
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["f", "g", "h"]

test_simple_func :: TestCase
test_simple_func =
    defaultTest "functions/simple_func"
      & #cStandard .~ c99

test_simple_func_rename :: TestCase
test_simple_func_rename =
    testVariant "functions/simple_func" (Just 1) "rename"
      & #cStandard .~ c99
      & #onBackend .~ ( #categoryChoice .~ ByCategory {
            cType = IncludeTypeCategory
          , cCallback = IncludeTermCategory def
          , cSafe = ExcludeCategory
          , cUnsafe = ExcludeCategory
          , cFunPtr = IncludeTermCategory $ RenameTerm $ \t -> t <> "_random_user_specified_suffix"
          , cGlobal = ExcludeCategory
          })

test_varargs :: TestCase
test_varargs =
    testTraceMulti "functions/varargs" declsWithMsgs $ \case
      MatchDelayed name ParseUnsupportedVariadicFunction ->
        Just $ Expected name
      MatchDelayed name (
        ParseUnderlyingTypeFailed
          (C.PrelimDeclIdNamed (C.DeclName "va_list" C.NameKindOrdinary))
          (ParseUnsupportedBuiltin "__builtin_va_list")
        ) ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["f", "g"]

-- | We cannot serialise a value whose type lacks the instances
test_serialized_missing_instances :: TestCase
test_serialized_missing_instances =
    testTraceMulti "functions/serialized_missing_instances" declsWithMsgs $ \case
      MatchPassFailed name (ResolveInstancesFailed (ResolveInstancesNotSerializable (_ :| []))) ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = [
        "opaque_res"
      , "opaque_arg"
      , "flam_res"
      , "flam_arg"
      , "tm_arg"
      ]

-- | A typedef of @void@ as result type has no FFI type
test_void_typedef_result :: TestCase
test_void_typedef_result =
    testTraceMulti "functions/void_typedef_result" declsWithMsgs $ \case
      MatchPassFailed name (TranslateTypesFailed (TranslateTypesFunctionError (FunPositionNoFFIType{} :| []))) ->
        Just $ Expected name
      _otherwise ->
        Nothing
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["f"]
