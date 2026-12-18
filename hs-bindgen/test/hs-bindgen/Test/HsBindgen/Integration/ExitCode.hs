module Test.HsBindgen.Integration.ExitCode (tests) where

import Control.Exception (Exception (..), SomeException, handle)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import HsBindgen
import HsBindgen.Clang (LibclangException)
import HsBindgen.Imports

import Test.Common.HsBindgen.Trace.Predicate
import Test.HsBindgen.Golden.Infra.TestCase
import Test.HsBindgen.Resources

{-------------------------------------------------------------------------------
  Tests
-------------------------------------------------------------------------------}

tests :: IO TestResources -> TestTree
tests getTestResources = testGroup "Integration.ExitCode" [
    testSuccessCase        getTestResources
  , testUnresolvedInclude  getTestResources
  , testSuccessCaseProcess getTestResources
  , testUnresolvedIncludeProcess
  ]

-- | Test that should complete successfully
testSuccessCase :: IO TestResources -> TestTree
testSuccessCase getTestResources = testCase "success does not throw" $ do
  let test =
        defaultTest "functions/simple_func"
          & #cStandard .~ c99
      noReport = const $ pure ()
  void $ runTestHsBindgenSuccess noReport getTestResources test getFinalDecls

-- | Test unresolved #include (issue #1197 scenario)
--
-- Should fail
testUnresolvedInclude :: IO TestResources -> TestTree
testUnresolvedInclude getTestResources = testCase "unresolved include throws exception" $ do
  withSystemTempDirectory "hs-bindgen-test" $ \tmpDir -> do
    let tempHeader = tmpDir </> "test-unresolved.h"
    writeFile tempHeader "#include <nonexistent/totally-bogus-header-12345.h>\n"

    let test =
          -- Tolerate all traces - we want to test exception propagation
          defaultFailingTest "test-unresolved"
            & #inputDir       .~ tmpDir
            & #tracePredicate .~ tolerateAll

        noReport :: a -> IO ()
        noReport = const $ pure ()

        expectLibclangException :: SomeException -> IO ()
        expectLibclangException e = case fromException e of
          Just (_ :: LibclangException) -> pure ()
          _                             -> throwIO e

    handle expectLibclangException $ do
      eRes <- runTestHsBindgen noReport getTestResources test
        SingleHeaderMode RealRun getFinalDecls
      assertFailure $ mconcat [
          "expected hs-bindgen to fail early, "
        , "but it finished with the following result:\n"
        , show eRes
        ]

-- | Test that actual process exit code
testSuccessCaseProcess :: IO TestResources -> TestTree
testSuccessCaseProcess getTestResources = testCase "success returns exit code 0" $ do
  withSystemTempDirectory "hs-bindgen-test" $ \tmpDir -> do
    root <- (.packageRoot) <$> getTestResources
    let headerPath = root </> "test-artefacts/headers/golden/functions/simple_func.h"
    (exitCode, _, _) <- readProcessWithExitCode "hs-bindgen-cli"
                                               [ "preprocess"
                                               , "--create-output-dirs"
                                               , "--overwrite-files"
                                               , "--hs-output-dir"
                                               , tmpDir
                                               , headerPath
                                               ]
                                               ""
    exitCode @?= ExitSuccess

-- | Test unresolved #include (the original issue scenario)
testUnresolvedIncludeProcess :: TestTree
testUnresolvedIncludeProcess = testCase "unresolved include returns non-zero" $ do
  withSystemTempDirectory "hs-bindgen-test" $ \tmpDir -> do
    -- Create a temporary header with unresolved include
    let tempHeader = tmpDir </> "test-unresolved-include.h"
    writeFile tempHeader "#include <nonexistent/totally-bogus-header-12345.h>\n"
    (exitCode, _, _) <- readProcessWithExitCode "hs-bindgen-cli"
                                               [ "preprocess"
                                               , "--create-output-dirs"
                                               , "--overwrite-files"
                                               , "--hs-output-dir"
                                               , tmpDir
                                               , tempHeader
                                               ]
                                               ""
    -- We specifically test for exit code 3 here; it means that the `hs-bindgen`
    -- invocation of `libclang` has failed.
    exitCode @?= ExitFailure 3
