-- | Golden tests: binding specs
module Test.HsBindgen.Golden.BindingSpecs (testCases) where

import System.FilePath ((<.>), (</>))

import HsBindgen.Config.Internal
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.FunPtrInstances.IsPass.Msg
import HsBindgen.Frontend.Pass.MangleNames.Error
import HsBindgen.Frontend.Pass.ResolveInstances.Error (ResolveInstancesError (ResolveInstancesEnumConstant))
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg
import HsBindgen.Frontend.Pass.Select.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.Error (FunPositionError (FunPositionNoFFIType),
                                                     TranslateTypesError (TranslateTypesFunctionError))
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass.Msg (DelayedTranslateTypesMsg (TranslateTypesFunctionFFITypes),
                                                          FFITypesMsg (FFITypesExtBindingNotSpecified))
import HsBindgen.Frontend.Predicate
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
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
      test_omit_type
      -- * Compatibility
    , test_compat_v1_v2
      -- * Bugs / regression tests
    , test_relative_include
    , test_trans_dep_macro_trans_dep_missing
    , test_trans_dep_typedef_trans_dep_missing
      -- * Naming types
    , test_name_squash_both
    , test_name_squash_struct
    , test_name_squash_typedef
    , test_name_squash_not_impl
    , test_name_clash
    , test_name_type
      -- * C @enum@ specification
    , test_enum_closed
    , test_enum_open
    , test_enum_mismatch
    , test_enum_external_underlying
      -- * Representation: record
    , test_rep_struct_constructor
    , test_rep_struct_fields
    , test_rep_union_constructor
    , test_rep_union_fields
      -- * Representation: newtype
    , test_rep_typedef_constructor
    , test_rep_typedef_field
    , test_rep_enum_constructor
    , test_rep_enum_field
    , test_rep_macro_constructor
    , test_rep_macro_field
      -- * Representation: emptydata
    , test_rep_emptydata_staticsize
      -- * Representation mismatch
    , test_rep_mismatch_record
    , test_rep_mismatch_newtype
    , test_rep_mismatch_typealias
    , test_rep_struct_fields_mismatch
    , test_rep_struct_fields_mismatch_flam
    , test_rep_union_fields_mismatch
      -- * Representation not implemented
    , test_rep_not_impl_typealias
      -- * Instances
    , test_inst_class_not_supported
    , test_inst_omit_not_impl
    , test_inst_strat_not_supported
    , test_inst_strat_not_impl
    , test_inst_require_not_impl
    , test_inst_constraints_not_impl
    , test_inst_emptydata_omit_staticsize
      -- * Function arguments with typedefs
    , test_fun_arg_typedef_array
    , test_fun_arg_typedef_array_known_size
    , test_fun_arg_typedef_enum
    , test_fun_arg_typedef_function
    , test_fun_arg_typedef_function_pointer
    , test_fun_arg_typedef_struct
    , test_fun_arg_typedef_union
    , test_fun_arg_typedef_no_ffitype
    , test_fun_arg_nested_no_ffitype
    , test_fun_arg_nested_struct_ffitype
      -- * Function arguments with macros
    , test_fun_arg_macro_array
    , test_fun_arg_macro_array_known_size
    , test_fun_arg_macro_enum
    , test_fun_arg_macro_function
    , test_fun_arg_macro_function_pointer
    , test_fun_arg_macro_struct
    , test_fun_arg_macro_union
      -- * Standard library
    , test_stdlib_instances_c11
    , test_stdlib_instances_c23
    , test_stdlib_bool_c23
    , test_stdlib_return_values
    , test_stdlib_no_bitfield_instance
    ]

{-------------------------------------------------------------------------------
  Omit type
-------------------------------------------------------------------------------}

test_omit_type :: TestCase
test_omit_type =
    defaultTest "binding-specs/omit_type"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/omit_type_p.yaml"

{-------------------------------------------------------------------------------
  Compatibility
-------------------------------------------------------------------------------}

-- | Both V1 and V2 external binding specifications can be parsed
test_compat_v1_v2 :: TestCase
test_compat_v1_v2 =
    defaultTest "binding-specs/compat/V1_V2"
      & #specExternal .~
          [ dir </> "V1" <.> "yaml"
          , dir </> "V2" <.> "yaml"
          ]
  where
    dir = "test-artefacts" </> "headers" </> "golden" </> "binding-specs" </> "compat"

{-------------------------------------------------------------------------------
  Bugs / regression tests
-------------------------------------------------------------------------------}

-- | External binding specs match correctly when the same header is reached by
--   different @#include@ paths (@core.h@ vs @../core.h@). See #2236.
test_relative_include :: TestCase
test_relative_include =
    defaultTest "binding-specs/relative_include/sub/consumer"
      & #otherHeaders .~ ["binding-specs/relative_include/core.h"]
      & #specExternal .~
          [ "test-artefacts/headers/golden/binding-specs/relative_include/sub/consumer.yaml"
          ]
      & #onFrontend .~
          #selectionPredicate .~ BIf (SelectDecl (DeclNameMatches "widget_legacy_t|use_widget"))

-- | External binding specifications for non-selected macro types should not
--   lead to warnings/errors
test_trans_dep_macro_trans_dep_missing :: TestCase
test_trans_dep_macro_trans_dep_missing =
    defaultTest "binding-specs/trans_dep/macro_trans_dep_missing"
      & #specExternal .~
          [ "test-artefacts/headers/golden/binding-specs/trans_dep/macro_trans_dep_missing.yaml"
          ]
      & #onFrontend .~
          #selectionPredicate .~ BIf (SelectDecl (DeclNameMatches "B|foo"))
      -- Macros should not fail to parse.
      & #tracePredicate .~
          multiTracePredicateCustomLogLevel @()
            (getCustomLogLevel [EnableMacroWarnings]) [] (const Nothing)

-- | External binding specifications for non-selected typedef types should not
--   lead to warnings/errors
test_trans_dep_typedef_trans_dep_missing :: TestCase
test_trans_dep_typedef_trans_dep_missing =
    defaultTest "binding-specs/trans_dep/typedef_trans_dep_missing"
      & #specExternal .~
          [ "test-artefacts/headers/golden/binding-specs/trans_dep/typedef_trans_dep_missing.yaml"
          ]
      & #onFrontend .~
          #selectionPredicate .~ BIf (SelectDecl (DeclNameMatches "B|foo"))

{-------------------------------------------------------------------------------
  Naming types
-------------------------------------------------------------------------------}

-- | Naming a squashed type, specifying the name for both the struct and typedef
test_name_squash_both :: TestCase
test_name_squash_both =
    defaultTest "binding-specs/name/squash_both"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/name/squash_both_p.yaml"

-- | Naming a squashed type, specifying the name for the struct
test_name_squash_struct :: TestCase
test_name_squash_struct =
    defaultTest "binding-specs/name/squash_struct"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/name/squash_struct_p.yaml"

-- | Naming a squashed type, specifying the name for the typedef
test_name_squash_typedef :: TestCase
test_name_squash_typedef =
    defaultTest "binding-specs/name/squash_typedef"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/name/squash_typedef_p.yaml"

-- | Prescriptive squashing not implemented
test_name_squash_not_impl :: TestCase
test_name_squash_not_impl =
    defaultTest "binding-specs/name/squash_not_impl"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/name/squash_not_impl_p.yaml"
      & #tracePredicate .~ multiTracePredicate declsWithMsgs auxTrace
  where
    declsWithMsgs :: [(C.DeclName, String)]
    declsWithMsgs = [
        ("struct pt",   "squashing not impl")
      , ("point",       "trans unusable")
      , ("point",       "squashing not impl")
      , ("struct rect", "trans unusable")
      ]

    auxTrace :: TraceMsg -> Maybe (TraceExpectation (C.DeclName, String))
    auxTrace = \case
      MatchUnusable _name (DeclDB.PassFailed (DeclDB.MangleNamesFailed
        (MangleNamesCollisionError
          (DetectClashesSpecSquashingNotImpl cDeclId)))) ->
            return $ Expected (cDeclId.name, "squashing not impl")
      MatchSelect name (MatchTransMissing _details) ->
        return $ Expected (name, "trans unusable")
      _otherwise -> Nothing

-- | Two unrelated types with the same specified name clash; the message must not
-- suggest that we could squash them
test_name_clash :: TestCase
test_name_clash =
    defaultTest "binding-specs/name/clash"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/name/clash_p.yaml"
      & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
            MatchPassFailed name (DeclDB.MangleNamesFailed
              (MangleNamesCollisionError DetectClashesCollision{})) ->
                Just $ Expected name
            _otherwise -> Nothing
          )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["struct foo", "struct bar"]

-- | Naming a type
test_name_type :: TestCase
test_name_type =
    defaultTest "binding-specs/name/type"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/name/type_p.yaml"

{-------------------------------------------------------------------------------
  C @enum@ specification
-------------------------------------------------------------------------------}

test_enum_closed :: TestCase
test_enum_closed =
    defaultTest "binding-specs/enum/closed"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/enum/closed_p.yaml"

test_enum_open :: TestCase
test_enum_open =
    defaultTest "binding-specs/enum/open"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/enum/open_p.yaml"

-- | An enum gets the instances, and pattern synonyms, that its underlying type
-- supports, with a warning if we do not generate a @CEnum@ instance; we fail
-- an untagged enum constant whose type does not support a pattern synonym
test_enum_external_underlying :: TestCase
test_enum_external_underlying =
    defaultTest "binding-specs/enum/external_underlying"
      & #specExternal .~
          [ "test-artefacts/headers/golden/binding-specs/enum/external_underlying.yaml"
          ]
      & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
            MatchDelayedResolveInstances name (ResolveInstancesEnumUnderlying x)
              | name == "enum E"
              , toList x.instances == [Inst.CEnum, Inst.SequentialCEnum]
              , x.constants == NoPatternSynonyms ->
                  Just $ Expected name
              | name == "enum F"
              , toList x.instances == [Inst.CEnum, Inst.SequentialCEnum]
              , x.constants == PatternSynonyms ->
                  Just $ Expected name
              | name == "enum H"
              , toList x.instances == [Inst.CEnum]
              , x.constants == PatternSynonyms ->
                  Just $ Expected name
            MatchPassFailed name (DeclDB.ResolveInstancesFailed
              (ResolveInstancesEnumConstant _)) ->
                Just $ Expected name
            _otherwise ->
              Nothing
          )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["enum E", "enum F", "enum H", "K", "L"]

test_enum_mismatch :: TestCase
test_enum_mismatch =
    testTraceSimple "binding-specs/enum/mismatch" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/enum/mismatch_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      name <- case traceMsg of
        MatchResolveBindingSpecs name ResolveBindingSpecsEnumTypeMismatch ->
          Just name
        _otherwise -> Nothing
      guard $ name == "struct pt"
      return $ Expected ()

{-------------------------------------------------------------------------------
  Representation: record
-------------------------------------------------------------------------------}

test_rep_struct_constructor :: TestCase
test_rep_struct_constructor =
    defaultTest "binding-specs/rep/struct_constructor"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/struct_constructor_p.yaml"

test_rep_struct_fields :: TestCase
test_rep_struct_fields =
    defaultTest "binding-specs/rep/struct_fields"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/struct_fields_p.yaml"

test_rep_union_constructor :: TestCase
test_rep_union_constructor =
    defaultTest "binding-specs/rep/union_constructor"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/union_constructor_p.yaml"

test_rep_union_fields :: TestCase
test_rep_union_fields =
    defaultTest "binding-specs/rep/union_fields"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/union_fields_p.yaml"

{-------------------------------------------------------------------------------
  Representation: newtype
-------------------------------------------------------------------------------}

test_rep_typedef_constructor :: TestCase
test_rep_typedef_constructor =
    defaultTest "binding-specs/rep/typedef_constructor"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/typedef_constructor_p.yaml"

test_rep_typedef_field :: TestCase
test_rep_typedef_field =
    defaultTest "binding-specs/rep/typedef_field"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/typedef_field_p.yaml"

test_rep_enum_constructor :: TestCase
test_rep_enum_constructor =
    defaultTest "binding-specs/rep/enum_constructor"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/enum_constructor_p.yaml"

test_rep_enum_field :: TestCase
test_rep_enum_field =
    defaultTest "binding-specs/rep/enum_field"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/enum_field_p.yaml"

test_rep_macro_constructor :: TestCase
test_rep_macro_constructor =
    defaultTest "binding-specs/rep/macro_constructor"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/macro_constructor_p.yaml"

test_rep_macro_field :: TestCase
test_rep_macro_field =
    defaultTest "binding-specs/rep/macro_field"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/macro_field_p.yaml"

{-------------------------------------------------------------------------------
  Representation: emptydata
-------------------------------------------------------------------------------}

-- | StaticSize instances for the emptydata representation
--
-- A single header exercises every emptydata case in one place: structs, unions,
-- and enums (whose layout is known directly), typedefs resolved to a complete
-- underlying type (directly, through a chain, to a union, and with an alignment
-- of its own), and the cases with no size available at this pass (a typedef to
-- a primitive, an opaque forward declaration, and a macro naming a pointer).
--
-- The typedefs' underlying types live in an included header; program slicing
-- keeps them out of the generated output.
test_rep_emptydata_staticsize :: TestCase
test_rep_emptydata_staticsize =
    defaultTest "binding-specs/rep/emptydata/staticsize"
      & #otherHeaders .~ [
            "binding-specs/rep/emptydata/pt.h"
          , "binding-specs/rep/emptydata/staticsize_deps.h"
          ]
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/emptydata/staticsize_p.yaml"
      & #onFrontend .~ (\cfg -> cfg
          & #selectionPredicate .~ BIf (SelectHeader FromMainHeaders)
          & #programSlicing .~ EnableProgramSlicing
          )

{-------------------------------------------------------------------------------
  Representation mismatch
-------------------------------------------------------------------------------}

test_rep_mismatch_record :: TestCase
test_rep_mismatch_record =
    testTraceSimple "binding-specs/rep/record_mismatch" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/record_mismatch_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      name <- case traceMsg of
        MatchResolveBindingSpecs name ResolveBindingSpecsPreRepMismatch ->
          Just name
        _otherwise -> Nothing
      guard $ name == "sym"
      return $ Expected ()

test_rep_mismatch_newtype :: TestCase
test_rep_mismatch_newtype =
    testTraceSimple "binding-specs/rep/newtype_mismatch" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/newtype_mismatch_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      name <- case traceMsg of
        MatchResolveBindingSpecs name ResolveBindingSpecsPreRepMismatch ->
          Just name
        _otherwise -> Nothing
      guard $ name == "struct pt"
      return $ Expected ()

test_rep_mismatch_typealias :: TestCase
test_rep_mismatch_typealias =
    testTraceSimple "binding-specs/rep/typealias_mismatch" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/typealias_mismatch_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      name <- case traceMsg of
        MatchResolveBindingSpecs name ResolveBindingSpecsPreRepMismatch ->
          Just name
        _otherwise -> Nothing
      guard $ name == "struct pt"
      return $ Expected ()

test_rep_struct_fields_mismatch :: TestCase
test_rep_struct_fields_mismatch =
    testTraceSimple "binding-specs/rep/struct_fields_mismatch" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/struct_fields_mismatch_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      name <- case traceMsg of
        MatchResolveBindingSpecs name ResolveBindingSpecsPreNumFieldsMismatch ->
          Just name
        _otherwise -> Nothing
      guard $ name == "struct pt"
      return $ Expected ()

test_rep_struct_fields_mismatch_flam :: TestCase
test_rep_struct_fields_mismatch_flam =
    testTraceSimple "binding-specs/rep/struct_fields_mismatch_flam" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/struct_fields_mismatch_flam_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      name <- case traceMsg of
        MatchResolveBindingSpecs name ResolveBindingSpecsPreNumFieldsMismatch ->
          Just name
        _otherwise -> Nothing
      guard $ name == "struct packet"
      return $ Expected ()

test_rep_union_fields_mismatch :: TestCase
test_rep_union_fields_mismatch =
    testTraceSimple "binding-specs/rep/union_fields_mismatch" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/union_fields_mismatch_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      name <- case traceMsg of
        MatchResolveBindingSpecs name ResolveBindingSpecsPreNumFieldsMismatch ->
          Just name
        _otherwise -> Nothing
      guard $ name == "union addr"
      return $ Expected ()

{-------------------------------------------------------------------------------
  Not implemented
-------------------------------------------------------------------------------}

test_rep_not_impl_typealias :: TestCase
test_rep_not_impl_typealias =
    testTraceSimple "binding-specs/rep/typealias_not_impl" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/rep/typealias_not_impl_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      name <- case traceMsg of
        MatchResolveBindingSpecs name ResolveBindingSpecsPreTypeAliasNotImpl ->
          Just name
        _otherwise -> Nothing
      guard $ name == "point"
      return $ Expected ()

{-------------------------------------------------------------------------------
  Instances
-------------------------------------------------------------------------------}

test_inst_class_not_supported :: TestCase
test_inst_class_not_supported =
    testTraceSimple "binding-specs/instances/class_not_supported" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/instances/class_not_supported_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      (name, typeClass) <- case traceMsg of
        MatchDelayedResolveInstances name (ResolveInstancesTypeClassNotSupported typeClass) ->
          Just (name, typeClass)
        _otherwise -> Nothing
      guard $ name == "struct pt"
      guard $ typeClass == Inst.Prim
      return $ Expected ()

test_inst_omit_not_impl :: TestCase
test_inst_omit_not_impl =
    testTraceSimple "binding-specs/instances/omit_not_impl" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/instances/omit_not_impl_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      (name, typeClass) <- case traceMsg of
        MatchDelayedResolveInstances name (ResolveInstancesOmitNotImplemented typeClass) ->
          Just (name, typeClass)
        _otherwise -> Nothing
      guard $ name == "struct pt"
      guard $ typeClass == Inst.Show
      return $ Expected ()

test_inst_strat_not_supported :: TestCase
test_inst_strat_not_supported =
    testTraceSimple "binding-specs/instances/strat_not_supported" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/instances/strat_not_supported_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      (name, typeClass, strat) <- case traceMsg of
        MatchDelayedResolveInstances name (ResolveInstancesStrategyNotSupported typeClass strat) ->
          Just (name, typeClass, strat)
        _otherwise -> Nothing
      guard $ name == "struct pt"
      guard $ typeClass == Inst.Storable
      guard $ strat == Inst.Stock
      return $ Expected ()

test_inst_strat_not_impl :: TestCase
test_inst_strat_not_impl =
    testTraceSimple "binding-specs/instances/strat_not_impl" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/instances/strat_not_impl_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      (name, typeClass, strat) <- case traceMsg of
        MatchDelayedResolveInstances name (ResolveInstancesStrategyNotImplemented typeClass strat) ->
          Just (name, typeClass, strat)
        _otherwise -> Nothing
      guard $ name == "struct pt"
      guard $ typeClass == Inst.Ord
      guard $ strat == Inst.Stock
      return $ Expected ()

test_inst_require_not_impl :: TestCase
test_inst_require_not_impl =
    testTraceSimple "binding-specs/instances/require_not_impl" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/instances/require_not_impl_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      (name, typeClass) <- case traceMsg of
        MatchDelayedResolveInstances name (ResolveInstancesRequireNotImplemented typeClass) ->
          Just (name, typeClass)
        _otherwise -> Nothing
      guard $ name == "struct pt"
      guard $ typeClass == Inst.Ord
      return $ Expected ()

test_inst_constraints_not_impl :: TestCase
test_inst_constraints_not_impl =
    testTraceSimple "binding-specs/instances/constraints_not_impl" auxTrace
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/instances/constraints_not_impl_p.yaml"
  where
    auxTrace :: TraceMsg -> Maybe (TraceExpectation ())
    auxTrace traceMsg = do
      (name, typeClass) <- case traceMsg of
        MatchDelayedResolveInstances name (ResolveInstancesConstraintsNotImplemented typeClass) ->
          Just (name, typeClass)
        _otherwise -> Nothing
      guard $ name == "struct pt"
      guard $ typeClass == Inst.Show
      return $ Expected ()

test_inst_emptydata_omit_staticsize :: TestCase
test_inst_emptydata_omit_staticsize =
    defaultTest "binding-specs/instances/emptydata_omit_staticsize"
      & #specPrescriptive .~
          Just "test-artefacts/headers/golden/binding-specs/instances/emptydata_omit_staticsize_p.yaml"

{-------------------------------------------------------------------------------
  Function arguments with typedefs
-------------------------------------------------------------------------------}

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a typedef with an underlying array type (of
-- unknown size).
--
-- Arrays are passed by 'Ptr' to the first element of the array.
test_fun_arg_typedef_array :: TestCase
test_fun_arg_typedef_array =
    test_fun_arg_typedef "binding-specs/fun_arg/typedef/array"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a typedef with an underlying array type of
-- known size.
--
-- Arrays of known size are passed by 'Ptr' to the first element of the array.
test_fun_arg_typedef_array_known_size :: TestCase
test_fun_arg_typedef_array_known_size =
    test_fun_arg_typedef "binding-specs/fun_arg/typedef/array_known_size"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a typedef with an underlying enum type.
--
-- Enums can be passed by value rather than by 'Ptr'.
test_fun_arg_typedef_enum :: TestCase
test_fun_arg_typedef_enum =
    test_fun_arg_typedef "binding-specs/fun_arg/typedef/enum"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a typedef with an underlying function type.
--
-- Functions should be passed by 'FunPtr' rather than by 'Ptr'. Previously we
-- had a bug where we doing the latter, see issue #1363.
test_fun_arg_typedef_function :: TestCase
test_fun_arg_typedef_function =
    test_fun_arg_typedef "binding-specs/fun_arg/typedef/function"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a typedef with an underlying function pointer
-- type.
--
-- Functions should be passed by 'FunPtr' rather than by 'Ptr'.
test_fun_arg_typedef_function_pointer :: TestCase
test_fun_arg_typedef_function_pointer =
    test_fun_arg_typedef "binding-specs/fun_arg/typedef/function_pointer"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a typedef with an underlying struct type.
--
-- Structs should be passed by 'Ptr' rather than by value.
test_fun_arg_typedef_struct :: TestCase
test_fun_arg_typedef_struct =
    test_fun_arg_typedef "binding-specs/fun_arg/typedef/struct"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a typedef with an underlying union type.
--
-- Union should be passed by 'Ptr' rather than by value.
test_fun_arg_typedef_union :: TestCase
test_fun_arg_typedef_union =
    test_fun_arg_typedef "binding-specs/fun_arg/typedef/union"

-- | An external binding passed directly whose binding specification gives no
-- FFI type: we fail to generate bindings.
test_fun_arg_typedef_no_ffitype :: TestCase
test_fun_arg_typedef_no_ffitype =
    test_fun_arg_typedef "binding-specs/fun_arg/typedef/no_ffitype"
      & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
            MatchDelayedTranslateTypes name
              (TranslateTypesFunctionFFITypes _ FFITypesExtBindingNotSpecified{}) ->
                Just $ Expected name
            MatchPassFailed name (DeclDB.TranslateTypesFailed
              (TranslateTypesFunctionError (FunPositionNoFFIType{} :| []))) ->
                Just $ Expected name
            _otherwise ->
              Nothing
          )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["foo", "foo", "bar", "bar"]

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a typedef.
test_fun_arg_typedef :: FilePath -> TestCase
test_fun_arg_typedef path =
  defaultTest path
      & #specExternal .~
          [ "test-artefacts" </> "headers" </> "golden" </> path <.> "yaml"
          ]
      & #onFrontend .~
          #selectionPredicate .~ test_fun_arg_typedef_selectionPredicate

-- | Selection predicate for 'test_fun_arg_typedef' tests
test_fun_arg_typedef_selectionPredicate :: Boolean SelectionPredicate
test_fun_arg_typedef_selectionPredicate =
    BOr (BIf $ SelectDecl (DeclNameMatches "\\b(A|B|C|D|E)$|My"))
        (BIf $ SelectDecl (DeclNameMatches "(foo.*)|(bar.*)"))

{-------------------------------------------------------------------------------
  Function arguments of nested function types
-------------------------------------------------------------------------------}

-- | An external binding without an FFI type in a nested function type: we warn,
-- and the function type does not get @ToFunPtr@ and @FromFunPtr@ instances
test_fun_arg_nested_no_ffitype :: TestCase
test_fun_arg_nested_no_ffitype =
    test_fun_arg_nested "binding-specs/fun_arg/nested/no_ffitype"
      & #tracePredicate .~ multiTracePredicate declsWithMsgs (\case
            MatchFunPtrInstances name (FunPtrInstancesFFITypes _ _ FFITypesExtBindingNotSpecified{}) ->
              Just $ Expected name
            MatchFunPtrInstances name (FunPtrInstancesPositionErrors _ (FunPositionNoFFIType{} :| [])) ->
              Just $ Expected name
            _otherwise ->
              Nothing
          )
  where
    declsWithMsgs :: [C.DeclName]
    declsWithMsgs = ["f", "f"]

-- | An external binding of a struct in a nested function type, with an FFI
-- type: none of the types of the function type is defined in this module, so
-- it does not get @ToFunPtr@ and @FromFunPtr@ instances, and no message about
-- the struct
test_fun_arg_nested_struct_ffitype :: TestCase
test_fun_arg_nested_struct_ffitype =
    test_fun_arg_nested "binding-specs/fun_arg/nested/struct_ffitype"

test_fun_arg_nested :: FilePath -> TestCase
test_fun_arg_nested path =
  defaultTest path
      & #specExternal .~
          [ "test-artefacts" </> "headers" </> "golden" </> path <.> "yaml"
          ]

{-------------------------------------------------------------------------------
  Function arguments with macros
-------------------------------------------------------------------------------}

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a macro type with an underlying array type (of
-- unknown size).
--
-- Arrays are passed by 'Ptr' to the first element of the array.
test_fun_arg_macro_array :: TestCase
test_fun_arg_macro_array =
    test_fun_arg_macro "binding-specs/fun_arg/macro/array"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a macro type with an underlying array type of
-- known size.
--
-- Arrays of known size are passed by 'Ptr' to the first element of the array.
test_fun_arg_macro_array_known_size :: TestCase
test_fun_arg_macro_array_known_size =
    test_fun_arg_macro "binding-specs/fun_arg/macro/array_known_size"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a macro type with an underlying enum type.
--
-- Enums can be passed by value rather than by 'Ptr'.
test_fun_arg_macro_enum :: TestCase
test_fun_arg_macro_enum =
    test_fun_arg_macro "binding-specs/fun_arg/macro/enum"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a macro type with an underlying function type.
--
-- Functions should be passed by 'FunPtr' rather than by 'Ptr'. Previously we
-- had a bug where we doing the latter, see issue #1363.
test_fun_arg_macro_function :: TestCase
test_fun_arg_macro_function =
    test_fun_arg_macro "binding-specs/fun_arg/macro/function"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a macro type with an underlying function
-- pointer type.
--
-- Functions should be passed by 'FunPtr' rather than by 'Ptr'.
test_fun_arg_macro_function_pointer :: TestCase
test_fun_arg_macro_function_pointer =
    test_fun_arg_macro "binding-specs/fun_arg/macro/function_pointer"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a macro type with an underlying struct type.
--
-- Structs should be passed by 'Ptr' rather than by value.
test_fun_arg_macro_struct :: TestCase
test_fun_arg_macro_struct =
    test_fun_arg_macro "binding-specs/fun_arg/macro/struct"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a macro type with an underlying union type.
--
-- Union should be passed by 'Ptr' rather than by value.
test_fun_arg_macro_union :: TestCase
test_fun_arg_macro_union =
    test_fun_arg_macro "binding-specs/fun_arg/macro/union"

-- | Test that @hs-bindgen@ can detect whether an external binding reference in
-- a function argument references a macro type.
test_fun_arg_macro :: FilePath -> TestCase
test_fun_arg_macro path =
  defaultTest path
      & #specExternal .~
          [ "test-artefacts" </> "headers" </> "golden" </> path <.> "yaml"
          ]
      & #onFrontend .~
          #selectionPredicate .~ test_fun_arg_macro_selectionPredicate
      -- Macros should not fail to parse.
      & #tracePredicate .~
          multiTracePredicateCustomLogLevel @()
            (getCustomLogLevel [EnableMacroWarnings]) [] (const Nothing)

-- | Selection predicate for 'test_fun_arg_macro' tests
test_fun_arg_macro_selectionPredicate :: Boolean SelectionPredicate
test_fun_arg_macro_selectionPredicate =
    BOr (BIf $ SelectDecl (DeclNameMatches "\\b(A|B|C|D|E)$|My"))
        (BIf $ SelectDecl (DeclNameMatches "(foo.*)|(bar.*)"))

{-------------------------------------------------------------------------------
  Standard library
-------------------------------------------------------------------------------}

-- The following test variants examine "expectations" about how we handle
-- @bool@.
--
-- | The translation of @bool@ involves unique pitfalls. Historically defined as
-- a macro in @stdbool.h@, it became a primitive keyword in C23.
--
-- We translate @bool@ to 'HsBindgen.Runtime.LibC.CBool'.
--
-- Given the C header file
--
-- @
-- #include <stdbool.h>
-- typedef bool Foo;
-- @
--
-- and @stdbool.h@
--
-- @
-- #define bool _Bool
-- @
--
-- Since @bool@ is a macro, @libclang@ will inform us about a macro expansion in
-- the definition of @Foo@. That is, we always reparse the @bool@ macro in
-- @Foo@.
--
-- The reparse environment depends on the C standard (in C23 we translate @bool@
-- directly to the primitive boolean type).
--
-- **Case 1: C11**
--
-- The definition of @bool@ is added to the reparse environment; reparsing
-- correctly recognizes @bool@ as an external reference, which gets matched
-- against the external binding spec. We translate to
-- 'HsBindgen.Runtime.LibC.CBool'.
test_stdlib_instances_c11 :: TestCase
test_stdlib_instances_c11 =
    testVariant "binding-specs/stdlib/instances" (Just 1) "c11-parse-all"
      & #cStandard  .~ c11

-- **Case 2: C23**
--
-- The definition of @bool@ replaces the original keyword entry of the reparse
-- environment; reparsing correctly recognizes @bool@ as an external reference,
-- which gets matched against the external binding spec. We translate to
-- 'HsBindgen.Runtime.LibC.CBool'.
test_stdlib_instances_c23 :: TestCase
test_stdlib_instances_c23 =
    testVariant "binding-specs/stdlib/instances" (Just 1) "c23-parse-all"
      & #clangVersion .~ Just (>= (18, 0, 0))
      & #cStandard    .~ c23

-- **Case 3: C23 without including @stdbool.h@**
test_stdlib_bool_c23 :: TestCase
test_stdlib_bool_c23 =
    defaultTest "binding-specs/stdlib/bool"
      & #clangVersion .~ Just (>= (18, 0, 0))
      & #cStandard    .~ c23

test_stdlib_return_values :: TestCase
test_stdlib_return_values =
    defaultTest "binding-specs/stdlib/return_values"

-- | The stdlib binding specification maps @time_t@ to a type without a
-- @Bitfield@ instance: a struct with such a bit-field gets no marshalling
-- instances, a union no value accessors for such a bit-field, nor for a field
-- whose type thus lacks @Storable@, with a warning
test_stdlib_no_bitfield_instance :: TestCase
test_stdlib_no_bitfield_instance =
    defaultTest "binding-specs/stdlib/no_bitfield_instance"
      & #tracePredicate .~ multiTracePredicate (map fst expected) (\case
            MatchDelayedResolveInstances name (ResolveInstancesFieldsLackInstances x)
              | Just (notGenerated, fields) <- lookup name expected
              , x.notGenerated == notGenerated
              , toList x.fields == fields ->
                  Just $ Expected name
            _otherwise ->
              Nothing
          )
  where
    expected :: [(C.DeclName, (NotGenerated, [FieldLacks]))]
    expected = [
          ("struct S", (structInsts, [bitfield "a", bitfield "b"]))
        , ("struct UA_anon'a", (structInsts, [bitfield "a"]))
        , ("struct SUS_anon'y_anon'a", (structInsts, [bitfield "a"]))
        , ("union U", (UnionValueAccessors, [bitfield "a"]))
        , ("union SA_anon'a", (UnionValueAccessors, [bitfield "a"]))
        , ("union UA", (UnionValueAccessors, [storable "anon'a" ["a", "y"]]))
        , ("union SUS_anon'y", (UnionValueAccessors, [storable "anon'a" ["a"]]))
        , ("union W", (UnionValueAccessors, [storable "s" []]))
        ]

    structInsts :: NotGenerated
    structInsts = StructInstances $
        Inst.IsStruct :| [Inst.ReadRaw, Inst.Storable, Inst.WriteRaw]

    bitfield :: C.ScopedName -> FieldLacks
    bitfield name = FieldLacks{field = name, missing = Inst.Bitfield, through = []}

    storable :: C.ScopedName -> [C.ScopedName] -> FieldLacks
    storable name through =
        FieldLacks{field = name, missing = Inst.Storable, through = through}
