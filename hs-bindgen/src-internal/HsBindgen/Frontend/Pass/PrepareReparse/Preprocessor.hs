-- | Run the @clang@ executable's preprocessor
--
-- This module is intended to be imported unqualified. It is also intended to
-- only be imported from within the "HsBindgen.Frontend.Pass.PrepareReparse"
-- module hierarchy.
--
-- > import HsBindgen.Frontend.Pass.PrepareReparse.Preprocessor
--
module HsBindgen.Frontend.Pass.PrepareReparse.Preprocessor (
    preprocess
  ) where

import Data.Text.Encoding.Error qualified as TEE
import Data.Text.Lazy qualified as TL
import Data.Text.Lazy.Encoding qualified as TLE
import System.Exit (ExitCode (ExitFailure, ExitSuccess))
import System.Process (showCommandForUser)
import System.Process.Typed qualified as TProc

import Clang.Args (ClangArgs (unClangArgs))
import Clang.Discover (ClangExe)

import HsBindgen.Clang (ClangSetup (args))
import HsBindgen.Frontend.Pass.PrepareReparse.IsPass (PrepareReparse)
import HsBindgen.Frontend.Pass.PrepareReparse.IsPass.Msg (PrepareReparseMsg (..))
import HsBindgen.Frontend.Pass.PrepareReparse.Tracer (traceImmediate)
import HsBindgen.Imports (Exception, catMaybes)
import HsBindgen.IR.Pass (PassMsg (Msg))
import HsBindgen.Util.Tracer (Tracer)

preprocess ::
     Tracer (Msg PrepareReparse)
  -> ClangExe
  -> ClangSetup
  -> FilePath
  -> IO (Either [PreprocessorError] String)
preprocess tr clangExe setup headerPath = do
    traceImmediate tr $
      PrepareReparsePreprocessorCommand (showCommandForUser clangExe args)
    (exitCode, outBS, errBS) <- TProc.readProcess
      $ TProc.setStdin TProc.nullStream
      $ TProc.proc clangExe args
    -- STDOUT must be UTF-8; STDERR does not matter
    let (outS, mOutE) = case TLE.decodeUtf8' outBS of
          Right t ->
            (TL.unpack t, Nothing)
          Left  e ->
            (TL.unpack (TLE.decodeUtf8With TEE.lenientDecode outBS), Just e)
        errS = TL.unpack $ TLE.decodeUtf8With TEE.lenientDecode errBS
    traceImmediate tr $ PrepareReparsePreprocessorExitCode exitCode
    traceImmediate tr $ PrepareReparsePreprocessorStdout   outS
    traceImmediate tr $ PrepareReparsePreprocessorStderr   errS
    let errs = catMaybes [
            PreprocessorNonUTF8 <$> mOutE
          , case exitCode of
              ExitSuccess   -> Nothing
              ExitFailure n -> Just $ PreprocessorError n errS
          ]
    return $ if null errs then Right outS else Left errs
  where
    args = setup.args.unClangArgs ++ ["-E", "-C",  headerPath]

data PreprocessorError =
    PreprocessorError Int String
  | PreprocessorNonUTF8 TEE.UnicodeException
  deriving stock Show
  deriving anyclass Exception
