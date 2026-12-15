-- | Configuring individual test cases (examples)
--
-- Intended for unqualified import.
module Test.HsBindgen.Golden.Infra.TestCase (
    -- * Definition
    Outcome(..)
  , TestCase(..)
  , SomeMacroLang(..)
  , macroLangCExpr
  , macroLangEmpty
  , macroLangRaw
    -- * Derived
  , testInputDirectives
  , inputArtefacts
    -- * Construction
  , defaultTest
  , defaultFailingTest
  , defaultFailingTestLibclang
    -- ** Successful tests
  , testVariant
  , mkTestVariant
  , testTrace
  , testTraceSimple
  , testTraceMulti
  , testDiagnostic
    -- ** Failing tests
  , failingTestTrace
  , failingTestSimple
  , failingTestMulti
  , failingTestLibclangTrace
  , failingTestLibclangSimple
  , failingTestLibclangMulti
    -- * Execution
  , getTestBootConfig
  , getTestFrontendConfig
  , getTestBackendConfig
  , runTestHsBindgen
  , runTestHsBindgenSuccess
  , runTestHsBindgenLibrary
  ) where

import Data.Set qualified as Set
import System.FilePath
import Test.Tasty (TestName)
import Test.Tasty.HUnit (assertFailure)

import Clang.CStandard (ClangCStandard)
import Clang.HighLevel.Types qualified as Clang

import HsBindgen
import HsBindgen.ArtefactM (DirPolicy (..), FilePolicy (..))
import HsBindgen.BindingSpec
import HsBindgen.Config.Internal
import HsBindgen.Frontend
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Macro qualified as Macro
import HsBindgen.TraceMsg
import HsBindgen.Util.Tracer

import Test.Common.HsBindgen.Trace.Predicate
import Test.HsBindgen.Frontend.DeclDB qualified as DeclDB
import Test.HsBindgen.Resources

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

data Outcome =
      -- | We expect the test to succeed (with or without output).
      Success
      -- | We expect the test to fail with 'hsBindgenEMacroLang' returning a 'BindgenError'.
    | FailureBindgen
      -- | We expect the test to fail right after invoking `libclang`.
    | FailureLibclang

-- | The macro language a test runs with.
--
-- The concrete tag @l@ is existentially hidden so that different tests (and
-- variants of the same test) can run with different macro languages. The macro
-- language is built from the boot-detected 'ClangCStandard'.
data SomeMacroLang =
    forall l. Macro.HasTypes l =>
      SomeMacroLang (ClangCStandard -> Macro.Lang l)

-- | The default macro language, backed by @c-expr-dsl@.
macroLangCExpr :: SomeMacroLang
macroLangCExpr = SomeMacroLang Macro.cExpr

-- | The 'Macro.Empty' macro language: recognizes no macros.
macroLangEmpty :: SomeMacroLang
macroLangEmpty = SomeMacroLang (const Macro.empty)

-- | The 'Macro.Raw' macro language: translates macros to their tokens.
macroLangRaw :: SomeMacroLang
macroLangRaw = SomeMacroLang (const Macro.raw)

data TestCase = TestCase {
      -- | Name of the test (in the tasty test tree) and the input header
      name :: TestName

      -- | Name of the header file, e.g., "foo.h"
    , inputHeader :: String

      -- | Names of headers (transitively) included by 'inputHeader', e.g., "foo_inner.h"
      --
      -- These headers are primarily used by
      -- 'Test.HsBindgen.Golden.prop_inputArtefacts'. If this field is not up to
      -- date, then that property will probably fail.
      --
      -- NOTE: this information duplicates the @#include@s that are in the
      -- @inputHeader@. Maybe it is possible to get this information from
      -- @libclang@ instead?
    , otherHeaders :: [FilePath]

      -- | Directory that the input header is in, relative to the package root
    , inputDir :: FilePath

      -- | Directory where output files should be stored, relative to the
      -- package root
    , outputDir :: FilePath

      -- | Predicate for evaluating the trace messages
    , tracePredicate :: TracePredicate Level TraceMsg

      -- | Does this test have output, or does it fail?
    , outcome :: Outcome

      -- | Tests that require a specific @libclang@ version
      --
      -- If the predicate does not match, the test is skipped entirely.
    , clangVersion :: Maybe ((Int, Int, Int) -> Bool)

      -- | Configure the C standard for this test
      --
      -- In general, a feature should be tested with the /minimum/ standard that
      -- supports the feature.  Additional tests with other standards may also
      -- be provided, when appropriate.
    , cStandard :: CStandard

      -- | Modify the default boot test configuration
    , onBoot :: BootConfig -> BootConfig

      -- | Modify the default frontend test configuration
    , onFrontend :: FrontendConfig -> FrontendConfig

      -- | Modify the default backend test configuration
    , onBackend :: BackendConfig -> BackendConfig

      -- | Configure if the @stdlib@ binding specification should be used
    , specStdlib :: EnableStdlibBindingSpec

      -- | Modify the default external binding specification configuration
    , specExternal :: [FilePath]

      -- | Modify the default prescriptive binding specification configuration
    , specPrescriptive :: Maybe FilePath

      -- | In imports, put "qualified" before or after the module name
    , qualifiedStyle :: QualifiedStyle

      -- | @#define@s emitted before the input header
    , hashDefines :: [C.HashDefine]

      -- | The macro language to run this test with
    , macroLang :: SomeMacroLang
    }
  deriving stock (Generic)

{-------------------------------------------------------------------------------
  Derived
-------------------------------------------------------------------------------}

-- | The root directives of a test: the @#define@s, then the input header
testInputDirectives :: TestCase -> [C.UncheckedRootDirective]
testInputDirectives test =
    map C.DirectiveHashDefine test.hashDefines
      ++ [C.DirectiveHashInclude test.inputHeader]

-- | The set of input artefacts for a test
--
-- The file paths are relative to the package root
inputArtefacts :: TestCase -> Set FilePath
inputArtefacts test = mconcat [
      Set.singleton (test.inputDir </> test.inputHeader)
    , Set.fromList (fmap (test.inputDir </>) test.otherHeaders)
    , Set.fromList test.specExternal
    , maybe Set.empty Set.singleton test.specPrescriptive
    ]

{-------------------------------------------------------------------------------
  Construction
-------------------------------------------------------------------------------}

defaultTest ::
     String --  ^ Filepath to the header file without the @.h@ extension
  -> TestCase
defaultTest fp = TestCase{
      name             = fp
    , inputHeader      = fp <.> "h"
    , otherHeaders     = []
    , inputDir         = "test-artefacts" </> "headers" </> "golden"
    , outputDir        = "test-artefacts" </> "fixtures" </> fp
    , tracePredicate   = defaultTracePredicate
    , outcome          = Success
    , clangVersion     = Nothing
    , cStandard        = c89
    , onBoot           = id
    , onFrontend       = id
    , onBackend        = id
    , specStdlib       = EnableStdlibBindingSpec
    , specExternal     = []
    , specPrescriptive = Nothing
    , qualifiedStyle   = def
    , hashDefines      = []
    , macroLang        = macroLangCExpr
    }

testVariant ::
     String        -- ^ Filename without the @.h@ extension
  -> Maybe Natural -- ^ Variant index
  -> String        -- ^ Variant suffix, appended to the output directory
  -> TestCase
testVariant filename index suffix =
    mkTestVariant index suffix $
      defaultTest filename

mkTestVariant ::
     Maybe Natural -- ^ Variant index
  -> String        -- ^ Variant suffix
  -> TestCase
  -> TestCase
mkTestVariant index suffix test = test
    & #name           %~ (++ indexInfix ++ "." ++ suffix)
    & #outputDir      %~ (++ indexInfix ++ "." ++ suffix)
  where
    indexInfix = maybe "" (\n -> "." ++ show n) index

testTrace :: String -> TracePredicate Level TraceMsg -> TestCase
testTrace filename trace = defaultTest filename & #tracePredicate .~ trace

testTraceSimple ::
     String
  -> (TraceMsg -> Maybe (TraceExpectation ()))
  -> TestCase
testTraceSimple filename trace =
    testTrace filename $ singleTracePredicate trace

testTraceMulti ::
     (Ord b, RenderLabel b)
  => String
  -> [b]
  -> (TraceMsg -> Maybe (TraceExpectation b))
  -> TestCase
testTraceMulti filename expected trace =
    testTrace filename $ multiTracePredicate expected trace

testDiagnostic ::
     String
  -> (Clang.Diagnostic -> Bool)
  -> TestCase
testDiagnostic filename p =
    testTraceSimple filename $ \case
      TraceFrontend (FrontendClang (ClangDiagnostic x))
        | p x -> Just $ Expected ()
      _otherwise -> Nothing

{-------------------------------------------------------------------------------
  Construction: failing tests
-------------------------------------------------------------------------------}

defaultFailingTest :: String -> TestCase
defaultFailingTest filename =
    defaultTest filename
      & #outcome  .~ FailureBindgen
      & #inputDir .~ "test-artefacts/headers/golden"

failingTestTrace :: String -> TracePredicate Level TraceMsg -> TestCase
failingTestTrace filename trace =
    defaultFailingTest filename
      & #tracePredicate .~ trace

failingTestSimple ::
     String
  -> (TraceMsg -> Maybe (TraceExpectation ()))
  -> TestCase
failingTestSimple filename trace =
    failingTestTrace filename $ singleTracePredicate trace

failingTestMulti ::
     (Ord a, RenderLabel a)
  => String
  -> [a]
  -> (TraceMsg -> Maybe (TraceExpectation a))
  -> TestCase
failingTestMulti filename expected trace =
    failingTestTrace filename $ multiTracePredicate expected trace

defaultFailingTestLibclang :: String -> TestCase
defaultFailingTestLibclang filename =
    defaultTest filename
      & #outcome  .~ FailureLibclang
      & #inputDir .~ "test-artefacts/headers/golden"

failingTestLibclangTrace :: String -> TracePredicate Level TraceMsg -> TestCase
failingTestLibclangTrace filename trace =
    defaultFailingTestLibclang filename
      & #tracePredicate .~ trace

failingTestLibclangSimple ::
     String
  -> (TraceMsg -> Maybe (TraceExpectation ()))
  -> TestCase
failingTestLibclangSimple filename trace =
    failingTestLibclangTrace filename $ singleTracePredicate trace

failingTestLibclangMulti ::
     (Ord a, RenderLabel a)
  => String
  -> [a]
  -> (TraceMsg -> Maybe (TraceExpectation a))
  -> TestCase
failingTestLibclangMulti filename expected trace =
    failingTestLibclangTrace filename $ multiTracePredicate expected trace

{-------------------------------------------------------------------------------
  Execution
-------------------------------------------------------------------------------}

getTestBootConfig :: TestCase -> TestResources -> BootConfig
getTestBootConfig test testResources = test.onBoot BootConfig {
      clangArgs =
        getTestClangArgsConfig test.cStandard [test.inputDir] testResources
    , baseModule = "Example"
    , bindingSpec = BindingSpecConfig {
          stdlibSpec              = test.specStdlib
        , compatibility           = BindingSpecStrict
        , extBindingSpecs         =
            map (testResources.packageRoot </>) test.specExternal
        , prescriptiveBindingSpec =
            (testResources.packageRoot </>) <$> test.specPrescriptive
        }
    }

getTestFrontendConfig :: TestCase -> FrontendConfig
getTestFrontendConfig test = test.onFrontend def

getTestBackendConfig :: TestCase -> BackendConfig
getTestBackendConfig test =
    test.onBackend $ getTestDefaultBackendConfig test.name

withTestTraceConfig ::
     (String -> IO ())
  -> TestCase
  -> (TracerConfig Level TraceMsg -> IO a)
  -> IO a
withTestTraceConfig report test action =
    withTraceConfigPredicate report test.tracePredicate $ \traceConfig ->
      let traceConfig' = traceConfig
      in  action traceConfig'

-- | Run the requested artefacts in either mode.
--
-- The artefact is polymorphic in the macro-language tag @l@, so that the same
-- artefact can be run with whichever macro language 'test' selects.
--
-- A successful run also checks the declaration databases of the frontend
-- ('DeclDB.checkFrontend').
runTestHsBindgen ::
     forall m a.
     (String -> IO ())
  -> IO TestResources
  -> TestCase
  -> ModeConfig m
  -> ExecutionMode
  -> (forall l. Macro.HasTypes l => Artefact m l a)
  -> IO (Either BindgenError a)
runTestHsBindgen report getTestResources test mode executionMode artefacts = do
    bootConfig <- getTestBootConfig test <$> getTestResources
    let frontendConfig = getTestFrontendConfig test
        backendConfig  = getTestBackendConfig test
        bindgenConfig  = BindgenConfig bootConfig frontendConfig backendConfig
    eRes <- withTestTraceConfig report test $ \traceConfigUnsafe ->
      case test.macroLang of
        SomeMacroLang mkMacroLang ->
          hsBindgenEMacroLang
            (pure . mkMacroLang)
            traceConfigUnsafe
            quietTracerConfig
            bindgenConfig
            mode
            executionMode
            (testInputDirectives test)
            ((,) <$> artefacts <*> DeclDB.checkFrontend)
    case eRes of
      Right (_, violations@(_:_)) ->
        assertFailure $ unlines $ "Declaration database:" : violations
      _otherwise ->
        pure $ fst <$> eRes

runTestHsBindgenSuccess ::
     forall b.
     (String -> IO ())
  -> IO TestResources
  -> TestCase
  -> (forall l. Macro.HasTypes l => Artefact Single l b)
  -> IO b
runTestHsBindgenSuccess report getTestResources test artefacts = do
    eRes <- runTestHsBindgen report getTestResources test
      SingleHeaderMode RealRun artefacts
    case eRes of
      Left er -> assertFailure (msgWith er)
      Right r -> pure r
  where
    msgWith :: BindgenError -> String
    msgWith e = "Expected 'hs-bindgen' to succeed, but received an error: " <> show e

-- | Run 'hsBindgen' in library mode
--
-- The @hs-bindgen@ run creates the output directories it needs and overwrites
-- existing files. It returns what it writes, as a dry run lists it. As in
-- 'runTestHsBindgen', the trace messages must satisfy the predicate of the
-- test.
runTestHsBindgenLibrary ::
     (String -> IO ())
  -> IO TestResources
  -> TestCase
  -> NonEmpty FilePath -- ^ Library directories, relative to the package root
  -> FilePath          -- ^ Haskell output directory
  -> Maybe FilePath    -- ^ Binding specification directory
  -> IO (Either BindgenError DryRunListing)
runTestHsBindgenLibrary
  report
  getTestResources
  test
  libraryDirs
  hsOutputDir
  mBindingSpecDir = do
    testResources <- getTestResources
    let bootConfig     = getTestBootConfig test testResources
        frontendConfig = getTestFrontendConfig test
        backendConfig  = getTestBackendConfig test
        bindgenConfig  = BindgenConfig bootConfig frontendConfig backendConfig
        mrc            = ModuleRenderConfig{qualifiedStyle = test.qualifiedStyle}
    withTestTraceConfig report test $ \traceConfigUnsafe ->
      case test.macroLang of
        SomeMacroLang mkMacroLang ->
          hsBindgenLibraryEMacroLang
            (pure . mkMacroLang)
            traceConfigUnsafe
            quietTracerConfig
            bindgenConfig
            RealRun
            (testInputDirectives test)
            (fmap (testResources.packageRoot </>) libraryDirs)
            mrc
            AllowFileOverwrite
            CreateOutputDirs
            hsOutputDir
            mBindingSpecDir
