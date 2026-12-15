-- | Golden test: generated binding specifications
module Test.HsBindgen.Golden.Infra.Check.BindingSpec (check) where

import Data.ByteString.UTF8 qualified as UTF8
import System.FilePath ((<.>), (</>))
import Test.Tasty (TestTree)

import HsBindgen
import HsBindgen.BindingSpec qualified as BindingSpec

import Test.Common.Util.Tasty
import Test.Common.Util.Tasty.Golden
import Test.HsBindgen.Golden.Infra.TestCase
import Test.HsBindgen.Resources

{-------------------------------------------------------------------------------
  Tests
-------------------------------------------------------------------------------}

check :: IO TestResources -> TestCase -> TestTree
check getTestResources test =
    goldenAnsiDiff "bindingspec" fixture $ \report -> do
      output <- runTestHsBindgenSuccess report getTestResources test $
        getBindingSpec BindingSpec.FormatYAML
      pure $ ActualValue (UTF8.toString output)
  where
    fixture :: FilePath
    fixture = test.outputDir </> "bindingspec" <.> "yaml"
