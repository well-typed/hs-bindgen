-- | Golden tests
module Test.HsBindgen.Golden (
    tests
  , allTestCases
  , allLibraryTests
  , module Test.HsBindgen.Golden.Infra.TestCase
    -- * Properties
  , prop_inputArtefacts
  , allInputArtefacts
  ) where

import Data.Set (Set)
import Data.Set qualified as Set
import System.FilePath (normalise, (</>))
import Test.Tasty
import Test.Tasty.QuickCheck qualified as QC

import Test.Common.Util.FS (listDirectoryRecursiveFiles)
import Test.HsBindgen.Golden.Arrays qualified as Arrays
import Test.HsBindgen.Golden.Attributes qualified as Attributes
import Test.HsBindgen.Golden.BindingSpecs qualified as BindingSpecs
import Test.HsBindgen.Golden.Comprehensive qualified as Comprehensive
import Test.HsBindgen.Golden.Declarations qualified as Declarations
import Test.HsBindgen.Golden.Documentation qualified as Documentation
import Test.HsBindgen.Golden.EdgeCases qualified as EdgeCases
import Test.HsBindgen.Golden.Functions qualified as Functions
import Test.HsBindgen.Golden.Globals qualified as Globals
import Test.HsBindgen.Golden.Infra.LibraryTest (LibraryTest)
import Test.HsBindgen.Golden.Infra.TestCase
import Test.HsBindgen.Golden.Infra.TestCaseTree
import Test.HsBindgen.Golden.Library qualified as Library
import Test.HsBindgen.Golden.Macros qualified as Macros
import Test.HsBindgen.Golden.Macros.Lang qualified as Macros.Lang
import Test.HsBindgen.Golden.Macros.Redeclaration qualified as Macros.Redeclaration
import Test.HsBindgen.Golden.Macros.Reparse qualified as Macros.Reparse
import Test.HsBindgen.Golden.ProgramAnalysis qualified as ProgramAnalysis
import Test.HsBindgen.Golden.Types qualified as Types
import Test.HsBindgen.Resources

{-------------------------------------------------------------------------------
  Tests
-------------------------------------------------------------------------------}

tests :: IO TestResources -> TestTree
tests getTestResources = testGroup "Test.HsBindgen.Golden" [
      QC.testProperty "prop_inputArtefacts" $ prop_inputArtefacts getTestResources
    , testTreeFor getTestResources testCaseTree
    ]

testCaseTree :: TestCaseTree
testCaseTree =
    TestCaseSection "Checks" [
        TestCases "arrays"          Arrays.testCases
      , TestCases "attributes"      Attributes.testCases
      , TestCases "bindingSpecs"    BindingSpecs.testCases
      , TestCases "comprehensive"   Comprehensive.testCases
      , TestCases "declarations"    Declarations.testCases
      , TestCases "documentation"   Documentation.testCases
      , TestCases "edgeCases"       EdgeCases.testCases
      , TestCases "functions"       Functions.testCases
      , TestCases "globals"         Globals.testCases
      , TestCaseSection "library" Library.testCases
      , TestCaseSection "macros" $ concat [
            TestCaseLeafs Macros.testCases
          , TestCaseLeafs Macros.fallbackTestCases
          , [ TestCaseSection "redeclaration" Macros.Redeclaration.testCases ]
          , [ TestCaseSection "reparse"       Macros.Reparse.testCases ]
          , [ TestCaseSection "languages"     Macros.Lang.testCases ]
          ]
      , TestCases "programAnalysis" ProgramAnalysis.testCases
      , TestCases "types"           Types.testCases
      ]

-- | All test cases, for use by TH fixture compilation
allTestCases :: [TestCase]
allTestCases = flatten testCaseTree

-- | All library tests, for use by PP fixture compilation
allLibraryTests :: [LibraryTest]
allLibraryTests = Library.libraryTests
{-------------------------------------------------------------------------------
  Properties
-------------------------------------------------------------------------------}

-- | Test that there are no unexpected or missing files in the input directory
-- for golden tests
--
-- An unexpected file is likely caused by deleting a golden test without also
-- deleting its input artefacts.
--
-- A missing file is likely caused by a misconfigured @otherHeaders@ field in a
-- 'TestCase'.
prop_inputArtefacts :: IO TestResources -> QC.Property
prop_inputArtefacts  getTestResources = QC.once $ QC.ioProperty $ do
    testResources <- getTestResources
    actualFiles <- Set.map normalise <$> listDirectoryRecursiveFiles (mkGoldenDir testResources)
    pure $ prop testResources actualFiles
  where
    -- NOTE: this test assumes all golden input artefacts live in @goldenDir@,
    -- but in reality each test case has a configurabe @inputDir@. In the
    -- future, if we ever use an @inputDir@ that is outside the @goldenDir@
    -- hierarchy, we will have to make some changes here
    mkGoldenDir testResources = testResources.packageRoot </>
        "test-artefacts" </> "headers" </> "golden"

    prop :: TestResources -> Set FilePath -> QC.Property
    prop testResources actualFiles =
        propMissing QC..&&. propUnexpected
      where
        expectedFiles   = Set.map normalise (Set.map (testResources.packageRoot </>) allInputArtefacts)
        missingFiles    = expectedFiles Set.\\ actualFiles
        unexpectedFiles = actualFiles   Set.\\ expectedFiles

        propMissing =
            counterexamples (\file -> "Missing expected file: " ++ file) missingFiles
          $ QC.counterexample
              "Is there a misconfigured otherHeaders field in a TestCase?"
          $ Set.null missingFiles

        propUnexpected =
            counterexamples (\file -> "Found unexpected file: " ++ file) unexpectedFiles
          $ QC.counterexample
              "Did you forget to delete input artefacts after deleting a golden test? \
              \If so, delete the unexpected files manually."
          $ Set.null unexpectedFiles

        counterexamples ::
             QC.Testable prop
          => (a -> String) -> Set a -> prop -> QC.Property
        counterexamples f xs p = foldr (QC.counterexample . f) (QC.property p) xs

allInputArtefacts :: Set FilePath
allInputArtefacts = Set.unions $ fmap inputArtefacts allTestCases
