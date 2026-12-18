module HsBindgen (
    hsBindgenMacroLang
  , Mode(..)
  , ModeConfig(..)
  , BindingOutput(..)
  , ExecutionMode(..)
  , DryRunListing(..)
  , ModuleHeaders(..)
  , renderDryRunListing

    -- * Artefacts
  , Artefact(..)

    -- ** High-level artefacts
  , writeIncludeGraph
  , writeUseDeclGraph
  , writeDoxygen
  , getFinalDecls
  , getBindingSpec
  , getBindingsMultiple
  , writeBindings
  , writeTests
  , getDryRunListing

    -- ** Low-level artefacts
  , getConfig
  , getIncludeGraph
  , getDeclDB
  , getUseDeclGraph
  , getDeclUseGraph
  , getDependencies

    -- * Errors
  , BindgenError(..)

    -- * Traces
  , SafeTraceMsg(..)

    -- * Test infrastructure
  , hsBindgenEMacroLang
  ) where

import Control.Exception (catch, try)
import Control.Monad.Except (liftEither, runExceptT, throwError, withExceptT)
import System.Exit (ExitCode (..), exitWith)
import Text.SimplePrettyPrint qualified as PP

import Clang.CStandard
import Clang.Paths (RealPath, getRealPathText)

import HsBindgen.Artefact
import HsBindgen.Artefact.Bindings
import HsBindgen.ArtefactM
import HsBindgen.Backend
import HsBindgen.Boot
import HsBindgen.Clang
import HsBindgen.Config.Internal
import HsBindgen.DryRun
import HsBindgen.Errors (throwPure_TODO)
import HsBindgen.Frontend
import HsBindgen.Frontend.Analysis.DeclUseGraph qualified as DeclUseGraph
import HsBindgen.Frontend.Analysis.IncludeGraph qualified as IncludeGraph
import HsBindgen.Frontend.Placement
import HsBindgen.Frontend.Predicate
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Macro.Interface qualified as Macro
import HsBindgen.Macro.Type qualified as Macro
import HsBindgen.Output (BindingOutput (..), FileLocation (..),
                         PlanError (PlacementFailed))
import HsBindgen.TraceMsg
import HsBindgen.Util.Tracer

-- | Main entry point to run @hs-bindgen@.
--
-- For a list of build artefacts, see the description and constructors of
-- 'Artefact'.
hsBindgenMacroLang ::
     Macro.HasTypes l
  => (ClangCStandard -> IO (Macro.Lang l))
  -> TracerConfig Level TraceMsg
  -> TracerConfig SafeLevel SafeTraceMsg
  -> BindgenConfig
  -> ModeConfig m
  -> ExecutionMode
  -> [C.UncheckedRootDirective]
  -> Artefact m l a
  -> IO a
hsBindgenMacroLang mkMacroLang tu ts config mode executionMode inputs req = do
    eRes <- hsBindgenEMacroLang mkMacroLang tu ts config
              mode executionMode inputs req
      `catch` \(LibclangException msg) -> do
        print $ PP.string msg
        -- We specifically use exit code 3 here; it means that the call to
        -- `libclang` has failed.
        exitWith (ExitFailure 3)
    case eRes of
      Left err -> do
        print $ prettyForTrace err
        -- We specifically use exit code 4 here; it means that `hs-bindgen` ran
        -- to completion, but an error has occurred.
        exitWith (ExitFailure 4)
      Right r -> pure r

-- | Like 'hsBindgen' but does not exit with failure when an error has occurred.
hsBindgenEMacroLang ::
     Macro.HasTypes l
  => (ClangCStandard -> IO (Macro.Lang l))
  -> TracerConfig Level TraceMsg
  -> TracerConfig SafeLevel SafeTraceMsg
  -> BindgenConfig
  -> ModeConfig m
  -> ExecutionMode
  -> [C.UncheckedRootDirective]
  -> Artefact m l a
  -> IO (Either BindgenError a)
hsBindgenEMacroLang
  mkMacroLang
  tracerConfigUnsafe
  tracerConfigSafe
  config
  mode
  executionMode
  uncheckedRootDirectives
  artefacts = do
    eRes <- withTracer tracerConfigUnsafe $ \tracerUnsafe -> do
      -- 1. Boot.
      let tracerBoot :: Tracer BootMsg
          tracerBoot = contramap TraceBoot tracerUnsafe
      bootArtefact <-
        runBoot tracerBoot mkMacroLang config uncheckedRootDirectives
      -- 2. Frontend.
      let tracerFrontend :: Tracer FrontendMsg
          tracerFrontend = contramap TraceFrontend tracerUnsafe
      frontendArtefact <-
        runFrontend tracerFrontend config.frontend mode bootArtefact
      -- 3. Backend.
      let tracerConfigBackend :: TracerConfig SafeLevel BackendMsg
          tracerConfigBackend = contramap SafeBackendMsg tracerConfigSafe
      backendArtefact <-
        withTracerSafe tracerConfigBackend $ \tracerSafe ->
          runBackend tracerSafe config.backend bootArtefact frontendArtefact
      -- 4. Artefacts.
      let tracerConfigArtefact :: TracerConfig SafeLevel ArtefactMsg
          tracerConfigArtefact = contramap SafeArtefactMsg tracerConfigSafe
      -- The frontend runs on demand. Catch placement failures inside
      -- 'withTracer' so that an earlier error trace still takes precedence.
      try $ withTracerSafe tracerConfigArtefact $ \tracerSafe ->
        runArtefacts
          tracerSafe
          config
          bootArtefact
          frontendArtefact
          backendArtefact
          artefacts

    let tracerConfigDelayedIO :: TracerConfig SafeLevel DelayedIOMsg
        tracerConfigDelayedIO = contramap SafeDelayedIOMsg tracerConfigSafe
    runExceptT $ withTracerSafe tracerConfigDelayedIO $ \tracerSafe ->
      case eRes of
        Left er               -> throwError $ BindgenErrorReported er
        Right (Left err)      ->
          throwError $ BindgenPlanError (PlacementFailed err)
        Right (Right (r, as)) -> do
          liftEither $ first BindgenPlanError (checkPlan as)
          withExceptT BindgenDelayedIOError $ mapM_ checkPolicy as
          liftIO $ executeDelayedIOActions tracerSafe executionMode as
          pure r

{-------------------------------------------------------------------------------
  High-level artefacts
-------------------------------------------------------------------------------}

-- | Write the include graph to @STDOUT@ or a file.
writeIncludeGraph ::
     Boolean Regex
  -> IncludeGraph.HeaderLabelStyle
  -> IncludeGraph.IncludeGraphFormat
  -> FilePolicy
  -> DirPolicy
  -> Maybe FilePath
  -> Artefact m l ()
writeIncludeGraph regex labelStyle format filePolicy dirPolicy mPath = do
    includeGraph <- getIncludeGraph
    let predicateUser :: RealPath -> Bool
        predicateUser rp = eval (\r -> matchTest r (getRealPathText rp)) regex
        opts = IncludeGraph.VisOpts{
            predicate  = predicateUser
          , labelStyle = labelStyle
          }
        rendered = case format of
          IncludeGraph.SortedList -> IncludeGraph.renderSortedList opts includeGraph
          IncludeGraph.Mermaid    -> IncludeGraph.renderMermaid    opts includeGraph
    case mPath of
      Nothing   ->
        Lift $ delay $ WriteToStdOut $ StringContent rendered
      Just path ->
        write filePolicy dirPolicy "include graph" (UserSpecified path) rendered

-- | Write @use-decl@ graph to file.
writeUseDeclGraph :: FilePolicy -> DirPolicy -> Maybe FilePath -> Artefact m l ()
writeUseDeclGraph filePolicy dirPolicy mPath = do
    useDeclGraph <- getUseDeclGraph
    let rendered = DeclUseGraph.renderMermaid useDeclGraph
    case mPath of
      Nothing   ->
        Lift $ delay $ WriteToStdOut $ StringContent rendered
      Just path ->
        write filePolicy dirPolicy "use-decl graph" (UserSpecified path) rendered

-- | Write the parsed doxygen state to @STDOUT@ or a file.
writeDoxygen :: FilePolicy -> DirPolicy -> Maybe FilePath -> Artefact m l ()
writeDoxygen filePolicy dirPolicy mPath = do
    doxy <- DoxygenA
    let rendered = show doxy
    case mPath of
      Nothing   ->
        Lift $ delay $ WriteToStdOut $ StringContent rendered
      Just path ->
        write filePolicy dirPolicy "doxygen" (UserSpecified path) rendered

write
  :: FilePolicy
  -> DirPolicy
  -> String
  -> FileLocation
  -> String
  -> Artefact m l ()
write filePolicy dirPolicy what loc str
  | null str =
    EmitTrace $ SkipWriteToFileNoBindings loc
  | otherwise =
    Lift $ delay $
      WriteToFile $ FileDescription what loc filePolicy dirPolicy (StringContent str)

-- | Create test suite in directory.
writeTests :: FilePath -> Artefact m l ()
writeTests _testDir =
    throwPure_TODO 22 "Test generation integrated into the artefact API"

{-------------------------------------------------------------------------------
  Errors
-------------------------------------------------------------------------------}

data BindgenError =
      BindgenErrorReported  AnErrorHappened
    | BindgenDelayedIOError DelayedIOError
    | BindgenPlanError      PlanError
    deriving stock (Show)

instance PrettyForTrace BindgenError where
  prettyForTrace = \case
    BindgenErrorReported  e -> prettyForTrace e
    BindgenDelayedIOError e -> prettyForTrace e
    BindgenPlanError      e -> prettyForTrace e

{-------------------------------------------------------------------------------
  Traces
-------------------------------------------------------------------------------}

data SafeTraceMsg =
      SafeBackendMsg   BackendMsg
    | SafeArtefactMsg  ArtefactMsg
    | SafeDelayedIOMsg DelayedIOMsg
  deriving (Show, Generic, PrettyForTrace, IsTrace SafeLevel)
