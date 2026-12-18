-- | @hs-bindgen-cli preprocess@ command
--
-- Intended for qualified import.
--
-- > import HsBindgen.Cli.Preprocess qualified as Preprocess
module HsBindgen.Cli.Preprocess (
    -- * CLI help
    info
    -- * Options
  , Opts(..)
  , parseOpts
  , ConfigCLI(..)
    -- * Execution
  , exec
  ) where

import Data.List.NonEmpty qualified as NonEmpty
import GHC.Exception (Exception (..))
import Options.Applicative hiding (info)
import System.Directory (doesDirectoryExist, doesFileExist)

import HsBindgen
import HsBindgen.App
import HsBindgen.App.Output (OutputMode (..), OutputOptions (..),
                             buildCategoryChoice, parseOutputOptions)
import HsBindgen.ArtefactM
import HsBindgen.Config
import HsBindgen.Config.Internal
import HsBindgen.Errors
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Macro

{-------------------------------------------------------------------------------
  CLI help
-------------------------------------------------------------------------------}

info :: InfoMod a
info = progDesc "Generate Haskell module from C headers"

{-------------------------------------------------------------------------------
  Options
-------------------------------------------------------------------------------}

data Opts = Opts {
      config              :: Config
    , configCLI           :: ConfigCLI
    }
  deriving (Generic)

parseOpts :: Parser Opts
parseOpts =
    Opts
      <$> parseConfig
      <*> parseConfigCLI

-- | CLI options; the TH equivalent of ConfigCLI' is 'HsBindgen.Config.ConfigTH'.
data ConfigCLI = ConfigCLI {
      uniqueId          :: UniqueId
    , baseModuleName    :: BaseModuleName
    , qualifiedStyle    :: QualifiedStyle
    , outputOptions     :: OutputOptions
    , hsOutputDir       :: FilePath
    , outputBindingSpec :: Maybe FilePath
    , bindingSpecDir    :: Maybe FilePath
    , dirPolicy         :: DirPolicy
    , filePolicy        :: FilePolicy
    , executionMode     :: ExecutionMode
    , libraryDirs       :: [FilePath]
    -- NOTE: Inputs (arguments) must be last, options must go before it.
    , inputs            :: [C.UncheckedRootDirective]
    }
  deriving (Generic)

parseConfigCLI :: Parser ConfigCLI
parseConfigCLI =
    ConfigCLI
      <$> parseUniqueId
      <*> parseBaseModuleName
      <*> parseQualifiedStyle
      <*> parseOutputOptions FilePerModule
      <*> parseHsOutputDir
      <*> optional parseGenBindingSpec
      <*> optional parseGenBindingSpecDir
      <*> parseDirPolicy
      <*> parseFilePolicy
      <*> parseExecutionMode
      <*> parseLibraryDirs
      <*> parseInputs

parseLibraryDirs :: Parser [FilePath]
parseLibraryDirs = many $ strOption $ mconcat [
      long "library"
    , metavar "DIR"
    , help (  "Generate modules for the headers under DIR that the input "
           ++ "headers include, directly or indirectly (repeatable). "
           ++ "By default, only the input headers on the command line "
           ++ "control the selection. Use --select-from-library-headers "
           ++ "to select the library headers directly"
           )
    ]

{-------------------------------------------------------------------------------
  Execution
-------------------------------------------------------------------------------}

exec :: GlobalOpts -> Opts -> IO ()
exec global opts =
    case NonEmpty.nonEmpty cli.libraryDirs of
      Nothing -> do
        forM_ cli.bindingSpecDir $ \_ ->
          throwIO GenBindingSpecDirWithoutLibrary
        let output = case cli.outputOptions of
              OutputOptions (SingleFile _) -> CombinedFile
              _                            -> CategoryFiles
        run SingleHeaderMode (output cli.hsOutputDir cli.outputBindingSpec)
      Just dirs -> do
        case cli.outputOptions of
          OutputOptions (SingleFile _) ->
            throwIO LibraryWithSingleFile
          _otherwise ->
            pure ()
        forM_ cli.outputBindingSpec $ \_ ->
          throwIO GenBindingSpecWithLibrary
        forM_ dirs $ \dir -> do
          isDir <- doesDirectoryExist dir
          unless isDir $ do
            isFile <- doesFileExist dir
            throwIO $
              if isFile then LibraryDirIsFile dir
                        else LibraryDirNotFound dir

        run (LibraryMode dirs) (LibraryFiles cli.hsOutputDir cli.bindingSpecDir)
  where
    cli = opts.configCLI

    bindgenConfig :: BindgenConfig
    bindgenConfig =
        toBindgenConfig
          opts.config
          cli.uniqueId
          cli.baseModuleName
          (buildCategoryChoice cli.outputOptions)

    mrc :: ModuleRenderConfig
    mrc = ModuleRenderConfig {
        qualifiedStyle = cli.qualifiedStyle
      }

    run :: forall m. ModeConfig m -> BindingOutput m -> IO ()
    run modeConfig request = do
      let write = writeBindings mrc cli.filePolicy cli.dirPolicy request
          invoke :: Artefact m CExpr a -> IO a
          invoke = hsBindgen global.unsafe global.safe bindgenConfig
                     modeConfig cli.executionMode cli.inputs
      case cli.executionMode of
        RealRun -> void $ invoke write
        DryRun  -> do
          listing <- invoke (write >>= getDryRunListing)
          mapM_ putStrLn $ renderDryRunListing listing

{-------------------------------------------------------------------------------
  Exception
-------------------------------------------------------------------------------}

-- | Options that @preprocess@ cannot combine, and early validation failures
-- for @--library@ directory arguments.
data PreprocessException =
    LibraryWithSingleFile
  | LibraryDirNotFound FilePath
  | LibraryDirIsFile   FilePath
  | GenBindingSpecWithLibrary
  | GenBindingSpecDirWithoutLibrary
  deriving Show

instance Exception PreprocessException where
    toException = hsBindgenExceptionToException
    fromException = hsBindgenExceptionFromException
    displayException LibraryWithSingleFile =
      "--library is not available with --single-file"
    displayException (LibraryDirNotFound path) =
      "--library: directory does not exist: " ++ path
    displayException (LibraryDirIsFile path) =
      "--library: not a directory (regular file): " ++ path
    displayException GenBindingSpecWithLibrary =
      "--gen-binding-spec is not available with --library; use --gen-binding-spec-dir"
    displayException GenBindingSpecDirWithoutLibrary =
      "--gen-binding-spec-dir is only available with --library; use --gen-binding-spec"
