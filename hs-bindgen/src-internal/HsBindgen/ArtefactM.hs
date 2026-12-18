module HsBindgen.ArtefactM (
    -- * Policies
    FilePolicy(..)
  , DirPolicy(..)
  , checkPlan
  , checkPolicy
    -- * File description
  , FileDescription(..)
  , FileContent(..)
    -- * ArtefactM monad
  , ArtefactM -- opaque
  , runArtefactM
  , askConfig
  , runCached
  , emitTrace
    -- ** Actions
  , delay
  , delayedSoFar
  , DelayedIO(..)
  , delayedFiles
  , ExecutionMode(..)
  , executeDelayedIOActions
    -- * Errors
  , DelayedIOError(..)
    -- * Traces
  , DelayedIOMsg(..)
  ) where

import Control.Monad.Except (ExceptT, MonadError (..))
import Control.Monad.Reader (MonadReader (..), ReaderT (..))
import Control.Monad.State (StateT (..), gets, modify)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BSS
import Data.ByteString.Builder qualified as BSB
import System.Directory qualified as Dir
import System.FilePath (takeDirectory, (</>))
import System.IO qualified as IO
import Text.SimplePrettyPrint ((<+>))
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Cache
import HsBindgen.Config.Internal
import HsBindgen.Imports
import HsBindgen.Output (FileLocation (..), PlanError, RelativeToOutputDir (..),
                         fileLocationToPath)
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Policies
-------------------------------------------------------------------------------}

data FilePolicy
  = AllowFileOverwrite
  | DoNotOverwriteFiles
  deriving (Show, Eq)

data DirPolicy
  = CreateOutputDirs
  | DoNotCreateOutputDirs
  deriving (Show, Eq)

-- | Check the entire queue before inspecting the file system. A failed
-- plan rules out every write, including those from earlier requests.
checkPlan :: [DelayedIO] -> Either PlanError ()
checkPlan actions = case [err | ReportPlanError err <- actions] of
    []      -> Right ()
    err : _ -> Left err

checkPolicy :: DelayedIO -> ExceptT DelayedIOError IO ()
checkPolicy = \case
  ReportPlanError{} -> pure ()
  WriteToStdOut{}   -> pure ()
  WriteToFile fd    -> case fd.location of
    UserSpecified path -> do
      let baseDir = takeDirectory path
      dirExists  <- liftIO $ Dir.doesDirectoryExist baseDir
      fileExists <- liftIO $ Dir.doesFileExist path
      unless (dirExists || fd.dirPolicy == CreateOutputDirs) $
        throwError $ DirectoryDoesNotExist baseDir
      when (fileExists && fd.filePolicy == DoNotOverwriteFiles) $
        throwError $ FileAlreadyExists path
    RelativeFileLocation relative -> do
      let path = relative.outputDir </> relative.localPath
      dirExists  <- liftIO $ Dir.doesDirectoryExist relative.outputDir
      fileExists <- liftIO $ Dir.doesFileExist path
      unless (dirExists || fd.dirPolicy == CreateOutputDirs) $
        throwError $ DirectoryDoesNotExist relative.outputDir
      when (fileExists && fd.filePolicy == DoNotOverwriteFiles) $
        throwError $ FileAlreadyExists path

{-------------------------------------------------------------------------------
  File description
-------------------------------------------------------------------------------}

data FileDescription = FileDescription {
      description :: String
    , location    :: FileLocation
    , filePolicy  :: FilePolicy
    , dirPolicy   :: DirPolicy
    , content     :: FileContent
    }

-- | Content to be written to a file
--
data FileContent =
    StringContent     String
  | ByteStringContent ByteString
  deriving Show

{-------------------------------------------------------------------------------
  ArtefactM monad
-------------------------------------------------------------------------------}

newtype ArtefactM a =
  WrapArtefactM (StateT [DelayedIO] (ReaderT BindgenConfig IO) a)
  deriving newtype (
      Functor
    , Applicative
    , Monad
    , MonadReader BindgenConfig
    )

runArtefactM :: ArtefactM a -> BindgenConfig -> IO (a, [DelayedIO])
runArtefactM (WrapArtefactM ma) = runReaderT (runStateT ma [])

askConfig :: ArtefactM BindgenConfig
askConfig = ask

-- | Private (i.e., /not public/) API :-).
unsafeIO :: IO a -> ArtefactM a
unsafeIO = WrapArtefactM . liftIO

-- | Emit a trace while running artefacts.
emitTrace :: Tracer a -> a -> ArtefactM ()
emitTrace t = unsafeIO . traceWith t . withCallStack

runCached :: Cached a -> ArtefactM a
runCached = unsafeIO . getCached

{-------------------------------------------------------------------------------
  Actions
-------------------------------------------------------------------------------}

-- | Register a delayed IO action. The driver checks for errors in the
--   plan and verifies the output policies before writing any files.
delay :: DelayedIO -> ArtefactM ()
delay a = WrapArtefactM $ modify (a :)

-- | The actions delayed so far, in the order of their delays
delayedSoFar :: ArtefactM [DelayedIO]
delayedSoFar = WrapArtefactM $ gets reverse

-- | Delayed IO action
data DelayedIO =
      WriteToStdOut   FileContent
    | WriteToFile     FileDescription
      -- | Let later requests run. The driver reports the first failure
      -- found by 'checkPlan', regardless of the user's log settings.
    | ReportPlanError PlanError

-- | The path of every file that the actions write, in their order
delayedFiles :: [DelayedIO] -> [FilePath]
delayedFiles actions = [
      fileLocationToPath fd.location
    | WriteToFile fd <- actions
    ]

-- | Whether an @hs-bindgen@ run writes its output files
--
-- Before writing, the driver runs 'checkPlan' and then 'checkPolicy'.
--
data ExecutionMode =
    RealRun
  | DryRun
  deriving stock (Show, Eq)

executeDelayedIOActions ::
     Tracer DelayedIOMsg
  -> ExecutionMode
  -> [DelayedIO]
  -> IO ()
executeDelayedIOActions tracer mode as =
  forM_ as $ \case
    ReportPlanError{} -> pure () -- Already handled by 'checkPlan'.
    WriteToStdOut x -> case x of
      StringContent     s  ->
        -- Always write UTF-8, not using locale settings
        BSB.hPutBuilder IO.stdout (BSB.stringUtf8 s <> BSB.charUtf8 '\n')
      ByteStringContent bs -> BSS.putStr bs
    WriteToFile  fd -> do
      let path = fileLocationToPath fd.location
      case mode of
        DryRun ->
          traceWith tracer $ withCallStack $
            DelayedIOWouldWriteToFile path fd.description
        RealRun -> do
          traceWith tracer $ withCallStack $
            DelayedIOWriteToFile path fd.description
          -- Creating the directory is justified by checking the policy first.
          Dir.createDirectoryIfMissing True (takeDirectory path)
          case fd.content of
            StringContent     s  ->
              -- Always write UTF-8, not using locale settings
              BSB.writeFile path (BSB.stringUtf8 s)
            ByteStringContent bs -> BSS.writeFile path bs

{-------------------------------------------------------------------------------
  Errors
-------------------------------------------------------------------------------}

data DelayedIOError =
      DirectoryDoesNotExist FilePath
    | FileAlreadyExists     FilePath
  deriving Show

instance PrettyForTrace DelayedIOError where
  prettyForTrace = \case
    DirectoryDoesNotExist fp -> PP.vsep [
        "Output directory does not exist:" <+> PP.string fp
      , "Use --create-output-dirs to create it automatically, or create the directory manually."
      ]
    FileAlreadyExists fp -> PP.vsep [
        "Output file already exists:" <+> PP.string fp
      , "Use --overwrite-files to allow overwriting existing files, or delete the file manually."
      ]

{-------------------------------------------------------------------------------
  Traces
-------------------------------------------------------------------------------}

data DelayedIOMsg =
      DelayedIOWriteToFile      FilePath String
      -- | Reported by a dry run in place of the write
    | DelayedIOWouldWriteToFile FilePath String
  deriving stock (Show, Generic)

instance PrettyForTrace DelayedIOMsg where
  prettyForTrace = \case
    DelayedIOWriteToFile path what ->
      "Writing" <+> PP.show what <+> "to file" <+> PP.show path
    DelayedIOWouldWriteToFile path what ->
      "Would write" <+> PP.show what <+> "to file" <+> PP.show path

instance IsTrace SafeLevel DelayedIOMsg where
  getDefaultLogLevel = \case
    DelayedIOWriteToFile{}      -> SafeInfo
    -- A dry run lists these files on standard output (see "HsBindgen.DryRun").
    DelayedIOWouldWriteToFile{} -> SafeInfo
  getSource = const HsBindgen
  getTraceId = \case
    DelayedIOWriteToFile{}      -> "delayedio-write-file"
    DelayedIOWouldWriteToFile{} -> "delayedio-would-write-file"
