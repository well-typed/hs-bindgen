-- | Does the C compiler reject bindings with the wrong memory layout?
--
-- See "Test.HsBindgen.Unit.LayoutAssertions" for which assertions we generate.
module Test.HsBindgen.Integration.LayoutAssertions (tests) where

import Data.Foldable qualified as Foldable
import Data.Text qualified as Text
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (readProcessWithExitCode)
import Test.Tasty
import Test.Tasty.HUnit

import HsBindgen
import HsBindgen.Backend.Hs.CallConv (getCWrappersSource)
import HsBindgen.Clang.Discover (Paths (..), getPaths)
import HsBindgen.Config.ClangArgs
import HsBindgen.Config.Internal
import HsBindgen.Imports
import HsBindgen.Util.Tracer (nullTracer)

import Test.HsBindgen.Golden.Infra.TestCase
import Test.HsBindgen.Resources

{-------------------------------------------------------------------------------
  Tests
-------------------------------------------------------------------------------}

tests :: IO TestResources -> TestTree
tests getTestResources = testGroup "Integration.LayoutAssertions" $
    map (testFailedAssertions getTestResources) [
        Test{
            name         = "same target and header"
          , assertLayout = AssertLayout
          , generate     = Input{target = x86_64, header = [record]}
          , compile      = Input{target = x86_64, header = [record]}
          , expected     = []
          }
      , Test{
            name         = "other target"
          , assertLayout = AssertLayout
          , generate     = Input{target = i686  , header = [record]}
          , compile      = Input{target = x86_64, header = [record]}
          , expected     = [
                "the size of 'struct rec'"
              , "the alignment of 'struct rec'"
              , "the size of 'id' in 'struct rec'"
              , "the offset of 'count' in 'struct rec'"
              ]
          }
      , Test{
            name         = "other header"
          , assertLayout = AssertLayout
          , generate     = Input{target = x86_64, header = [record]}
          , compile      = Input{target = x86_64, header = [longerRecord]}
          , expected     = [
                "the size of 'struct rec'"
              , "the offset of 'count' in 'struct rec'"
              ]
          }
        -- The wrapper of the function alone does not notice the mismatch.
      , Test{
            name         = "other target, without assertions"
          , assertLayout = DoNotAssertLayout
          , generate     = Input{target = i686  , header = [record, function]}
          , compile      = Input{target = x86_64, header = [record, function]}
          , expected     = []
          }
      , Test{
            name         = "deprecated declarations"
          , assertLayout = AssertLayout
          , generate     = Input{target = x86_64, header = deprecated}
          , compile      = Input{target = x86_64, header = deprecated}
          , expected     = []
          }
      , Test{
            name         = "deprecated declarations, other header"
          , assertLayout = AssertLayout
          , generate     = Input{target = x86_64, header = [deprecatedRecord "int"]}
          , compile      = Input{target = x86_64, header = [deprecatedRecord "char"]}
          , expected     = [
                "the size of 'struct old'"
              , "the alignment of 'struct old'"
              , "the size of 'x' in 'struct old'"
              ]
          }
        -- We silence only the warnings about the assertions.
      , Test{
            name         = "deprecated declaration used in the header"
          , assertLayout = AssertLayout
            -- Without the use, about which libclang would warn, too
          , generate     = Input{target = x86_64, header = [deprecatedRecord "int"]}
          , compile      = Input{target = x86_64, header = deprecatedUse}
          , expected     = [
                "'old' is deprecated [-Werror,-Wdeprecated-declarations]"
              ]
          }
      , Test{
            name         = "unavailable fields"
          , assertLayout = AssertLayout
          , generate     = Input{target = x86_64, header = unavailable}
          , compile      = Input{target = x86_64, header = unavailable}
          , expected     = []
          }
      ]
  where
    record, longerRecord, function :: String
    record       = "struct rec { long id; int count; };"
    longerRecord = "struct rec { long id; long total; int count; };"
    function     = "int total(struct rec *r);"

    deprecated, deprecatedUse :: [String]
    deprecated = [
        deprecatedRecord "int"
      , "struct partly_old { int x __attribute__((deprecated)); };"
      , "typedef struct { int x; } old_typedef __attribute__((deprecated));"
      , "enum __attribute__((deprecated)) old_enum { OLD };"
      ]
    deprecatedUse = [deprecatedRecord "int", "struct user { struct old o; };"]

    unavailable :: [String]
    unavailable = [
        "struct partly_unavailable {"
      , "  int x __attribute__((unavailable));"
      , "  struct { int y __attribute__((unavailable)); int z; };"
      , "};"
      ]

    -- The argument is the type of the field.
    deprecatedRecord :: String -> String
    deprecatedRecord typ =
        "struct __attribute__((deprecated)) old { " ++ typ ++ " x; };"

    -- Of the 32-bit targets, not ARM: the @clang@ of Nixpkgs passes an option
    -- by default that is not supported there.
    x86_64, i686 :: Target
    x86_64 = "x86_64-pc-linux-musl"
    i686   = "i686-pc-linux-musl"

{-------------------------------------------------------------------------------
  Execution
-------------------------------------------------------------------------------}

type Target = String

data Input = Input{
      target :: Target
      -- | Without @#include@s, so that we need no system headers of the target
    , header :: [String]
    }

data Test = Test{
      name         :: TestName
    , assertLayout :: AssertLayout
      -- | Generate the bindings with this input
    , generate     :: Input
      -- | Compile the C source of the bindings with this input
    , compile      :: Input
      -- | Descriptions of the assertions that fail, and any other errors
    , expected     :: [String]
    }

testFailedAssertions :: IO TestResources -> Test -> TestTree
testFailedAssertions getTestResources test = testCase test.name $
    withSystemTempDirectory "hs-bindgen-test" $ \tmpDir -> do
      let writeHeader :: Input -> IO ()
          writeHeader input =
            writeFile (tmpDir </> "layout.h") $ unlines input.header

      writeHeader test.generate
      cSource <-
        generateC getTestResources tmpDir test.assertLayout test.generate.target
      -- An empty source would always compile.
      assertBool "no C source" $ not (null cSource)

      writeHeader test.compile
      errors <- compileC tmpDir test.compile.target cSource
      map (Text.unpack . failedAssertion) errors @?= test.expected

-- | The C source that GHC compiles along with the bindings
generateC :: IO TestResources -> FilePath -> AssertLayout -> Target -> IO String
generateC getTestResources tmpDir assertLayout target =
    runTestHsBindgenSuccess (const $ pure ()) getTestResources test $ do
      directives    <- RootDirectives
      (wrappers, _) <- Foldable.fold <$> getFinalDecls
      pure $ getCWrappersSource directives wrappers
  where
    test :: TestCase
    test = defaultTest "layout"
      & #inputDir  .~ tmpDir
      & #cStandard .~ c11
        -- The last target wins.
      & #onBoot    .~ ( #clangArgs % #argsAfter %~ (++ ["-target", target]) )
      & #onBackend .~ ( #assertLayout .~ assertLayout )

-- | Compile the C source, and return the lines that report an error
compileC :: FilePath -> Target -> String -> IO [Text]
compileC tmpDir target cSource = do
    paths    <- getPaths nullTracer BuiltinIncDirDisable
    clangExe <- maybe (assertFailure "clang not found") pure paths.pClangExe
    writeFile cFile cSource
    (exitCode, _stdout, stderr) <- readProcessWithExitCode clangExe args ""
    let errors = filter ("error: " `Text.isInfixOf`) $ Text.lines (Text.pack stderr)
    case (exitCode, errors) of
      (ExitSuccess  , [] ) -> pure []
      (ExitFailure{}, _:_) -> pure errors
      _otherwise           -> assertFailure $
        "unexpected output of clang, " ++ show exitCode ++ ":\n" ++ stderr
  where
    cFile :: FilePath
    cFile = tmpDir </> "layout.c"

    args :: [String]
    args = [
        "-target", target
      , "-std=c11"
      , "-Werror=deprecated-declarations"
      , "-fsyntax-only"
      , "-I", tmpDir
      , cFile
      ]

-- | What the failed assertion is about; for any other error, its message
failedAssertion :: Text -> Text
failedAssertion err
    | Text.null message = textAfter "error: "
    | otherwise         = fst $ Text.breakOn " differs from the bindings" message
  where
    message :: Text
    message = textAfter "hs-bindgen: "

    textAfter :: Text -> Text
    textAfter prefix = Text.drop (Text.length prefix) $ snd $ Text.breakOn prefix err
