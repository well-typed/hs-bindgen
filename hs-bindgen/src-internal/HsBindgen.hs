module HsBindgen (
    hsBindgenMacroLang
  , hsBindgenLibraryMacroLang
  , ExecutionMode(..)

    -- * Artefacts
  , Artefact(..)

    -- ** High-level artefacts
  , writeIncludeGraph
  , writeUseDeclGraph
  , writeDoxygen
  , getBindings
  , getBindingsMultiple
  , writeBindings
  , writeBindingsSingle
  , writeBindingsMultiple
  , writeBindingSpec
  , writeTests
  , ModuleHeaders(..)
  , moduleHeaders
  , getModuleHeaders

    -- ** Low-level artefacts
  , getConfig
  , getIncludeGraph
  , getDeclDB
  , getUseDeclGraph
  , getDeclUseGraph
  , getOmittedTypes
  , getReifiedC
  , getSquashedTypes
  , getDependencies
  , getGetMainHeaders

    -- * Errors
  , BindgenError(..)

    -- * Traces
  , SafeTraceMsg(..)

    -- * Test infrastructure
  , hsBindgenEMacroLang
  , hsBindgenLibraryEMacroLang
  ) where

import Control.Exception (Exception (..), catch)
import Control.Monad.Except (MonadError (..), withExceptT)
import Control.Monad.Trans.Except (runExceptT)
import Data.Containers.ListUtils (nubOrdOn)
import Data.Map qualified as Map
import Data.Set qualified as Set
import System.Exit (ExitCode (..), exitWith)
import Text.SimplePrettyPrint qualified as PP

import Clang.CStandard
import Clang.HighLevel.Types (singleLocPath)
import Clang.Paths

import HsBindgen.Artefact
import HsBindgen.ArtefactM
import HsBindgen.Backend
import HsBindgen.Backend.Category
import HsBindgen.Backend.HsModule.Render
import HsBindgen.Backend.HsModule.Translation
import HsBindgen.Backend.HsModule.Translation.Doxygen (ExportTags,
                                                       computeExportTags,
                                                       resolveExports)
import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.BindingSpec.Gen
import HsBindgen.Boot
import HsBindgen.Clang
import HsBindgen.Config.Internal
import HsBindgen.Errors (panicPure, throwPure_TODO)
import HsBindgen.Frontend
import HsBindgen.Frontend.Analysis.DeclUseGraph (DeclUseGraph)
import HsBindgen.Frontend.Analysis.DeclUseGraph qualified as DeclUseGraph
import HsBindgen.Frontend.Analysis.IncludeGraph (IncludeGraph)
import HsBindgen.Frontend.Analysis.IncludeGraph qualified as IncludeGraph
import HsBindgen.Frontend.Analysis.UseDeclGraph (UseDeclGraph)
import HsBindgen.Frontend.Analysis.UseDeclGraph qualified as UseDeclGraph
import HsBindgen.Frontend.DeclDB (DeclDB)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.Final
import HsBindgen.Frontend.Predicate
import HsBindgen.Frontend.ProcessIncludes qualified as ProcessIncludes
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Translation
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Library (OutputFile (..), OutputOrigin (..), OutputRoot (..),
                          PlanError)
import HsBindgen.Library.Runner (GeneratedFile (..), resultFiles, runLibrary)
import HsBindgen.Macro.Interface qualified as Macro
import HsBindgen.Macro.Type qualified as Macro
import HsBindgen.TraceMsg
import HsBindgen.Util.Tracer

-- | Main entry point to run @hs-bindgen@.
--
-- For a list of build artefacts, see the description and constructors of
-- 'Artefact'.
hsBindgenMacroLang ::
     Macro.HasTypes l
  => (ClangCStandard -> IO (Macro.Lang l))
  -> TracerConfig Level     TraceMsg
  -> TracerConfig SafeLevel SafeTraceMsg
  -> BindgenConfig
  -> ExecutionMode
  -> [C.UncheckedRootDirective]
  -> Artefact l a
  -> IO a
hsBindgenMacroLang mkMacroLang tu ts b m i a = do
    eRes <- hsBindgenEMacroLang mkMacroLang tu ts b m i a `catch` \e ->
      case fromException e of
        Just (LibclangException msg) -> do
          print $ PP.string msg
          -- We specifically use exit code 3 here; it means that the call to
          -- `libclang` has failed.
          exitWith (ExitFailure 3)
        _ -> throwIO e
    case eRes of
      Left err -> do
        print $ prettyForTrace err
        -- We specifically use exit code 4 here; it means that `hs-bindgen` ran
        -- to completion, but an error has occurred.
        exitWith (ExitFailure 4)
      Right r -> pure r

-- | Like 'hsBindgen' but does not exit with failure when an error has occurred.
hsBindgenEMacroLang ::
     forall a l. Macro.HasTypes l
  => (ClangCStandard -> IO (Macro.Lang l))
  -> TracerConfig Level     TraceMsg
  -> TracerConfig SafeLevel SafeTraceMsg
  -> BindgenConfig
  -> ExecutionMode
  -> [C.UncheckedRootDirective]
  -> Artefact l a
  -> IO (Either BindgenError a)
hsBindgenEMacroLang
  mkMacroLang
  tracerConfigUnsafe
  tracerConfigSafe
  config
  executionMode
  uncheckedRootDirectives
  artefacts = do
    eRes <- withTracer tracerConfigUnsafe $ \tracerUnsafe -> do
      -- 1. Boot.
      let tracerBoot :: Tracer BootMsg
          tracerBoot = contramap TraceBoot tracerUnsafe
      bootArtefact <-
        runBoot tracerBoot mkMacroLang config uncheckedRootDirectives
      -- 2. Frontend. Single-header mode has no library directories.
      let tracerFrontend :: Tracer FrontendMsg
          tracerFrontend = contramap TraceFrontend tracerUnsafe
      frontendArtefact <-
        runFrontend tracerFrontend config.frontend [] bootArtefact
      -- 3. Backend.
      let tracerConfigBackend :: TracerConfig SafeLevel BackendMsg
          tracerConfigBackend = contramap SafeBackendMsg tracerConfigSafe
      backendArtefact <-
        withTracerSafe tracerConfigBackend  $ \tracerSafe ->
          runBackend tracerSafe config bootArtefact frontendArtefact
      -- 4. Artefacts.
      let tracerConfigArtefact :: TracerConfig SafeLevel ArtefactMsg
          tracerConfigArtefact = contramap SafeArtefactMsg tracerConfigSafe
      withTracerSafe tracerConfigArtefact $ \tracerSafe ->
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
        Left er       -> throwError $ BindgenErrorReported er
        Right (r, as) -> do
          -- Before creating directories or writing output files, we verify
          -- adherence to the provided policies.
          withExceptT BindgenDelayedIOError $ mapM_ checkPolicy as
          liftIO $ executeDelayedIOActions tracerSafe executionMode as
          pure r

{-------------------------------------------------------------------------------
  Library mode
-------------------------------------------------------------------------------}

-- | Entry point for library mode, parallel to 'hsBindgenMacroLang'.
--
-- Runs boot and the frontend once, plans the header units, and runs the
-- backend once per unit (see "HsBindgen.Library").
--
hsBindgenLibraryMacroLang ::
     Macro.HasTypes l
  => (ClangCStandard -> IO (Macro.Lang l))
  -> TracerConfig Level     TraceMsg
  -> TracerConfig SafeLevel SafeTraceMsg
  -> BindgenConfig
  -> ExecutionMode
  -> [C.UncheckedRootDirective]
  -> [FilePath]
  -> ModuleRenderConfig
  -> FilePolicy
  -> DirPolicy
  -> FilePath
  -> Maybe FilePath
  -> IO [OutputFile]
hsBindgenLibraryMacroLang
  mkMacroLang tu ts b m i dirs mrc fp dp out mBsDir = do
    eRes <- hsBindgenLibraryEMacroLang mkMacroLang tu ts b m i dirs mrc fp dp out mBsDir
      `catch` \e ->
        case fromException e of
          Just (LibclangException msg) -> do
            print $ PP.string msg
            exitWith (ExitFailure 3)
          _ -> throwIO e
    case eRes of
      Left err -> do
        print $ prettyForTrace err
        exitWith (ExitFailure 4)
      Right r -> pure r

hsBindgenLibraryEMacroLang ::
     forall l. Macro.HasTypes l
  => (ClangCStandard -> IO (Macro.Lang l))
  -> TracerConfig Level     TraceMsg
  -> TracerConfig SafeLevel SafeTraceMsg
  -> BindgenConfig
  -> ExecutionMode
  -> [C.UncheckedRootDirective]
  -> [FilePath]
  -> ModuleRenderConfig
  -> FilePolicy
  -> DirPolicy
  -> FilePath
  -> Maybe FilePath
  -> IO (Either BindgenError [OutputFile])
hsBindgenLibraryEMacroLang
  mkMacroLang
  tracerConfigUnsafe
  tracerConfigSafe
  config
  executionMode
  uncheckedRootDirectives
  libraryDirs
  mrc
  filePolicy
  dirPolicy
  outputDir
  mBindingSpecDir = do
    eRes <- withTracer tracerConfigUnsafe $ \tracerUnsafe -> do
      -- Boot.
      let tracerBoot :: Tracer BootMsg
          tracerBoot = contramap TraceBoot tracerUnsafe
      bootArtefact <-
        runBoot tracerBoot mkMacroLang config uncheckedRootDirectives
      -- Frontend. FromLibraryHeaders matches the headers under the library
      -- directories.
      let tracerFrontend :: Tracer FrontendMsg
          tracerFrontend = contramap TraceFrontend tracerUnsafe
      frontendArtefact <-
        runFrontend tracerFrontend config.frontend libraryDirs bootArtefact
      -- Library.
      let tracerLibrary :: Tracer LibraryMsg
          tracerLibrary = contramap TraceLibrary tracerUnsafe
      eOutputs <-
        runLibrary tracerLibrary tracerFrontend config bootArtefact
                   frontendArtefact mrc libraryDirs
                   (BindingSpec.getFormat <$> mBindingSpecDir)
      case eOutputs of
        Left planErr ->
          pure (Left (BindgenPlanError planErr), [])
        Right result -> do
          let allFiles = resultFiles result

              outputRootDir :: OutputRoot -> FilePath
              outputRootDir HsOutputDir    = outputDir
              outputRootDir BindingSpecDir = case mBindingSpecDir of
                Just dir -> dir
                Nothing  -> panicPure
                  "binding specification file without a directory"

              actions =
                [ WriteToFile FileDescription {
                      description = descriptionOf gf.file.origin
                    , location    = RelativeFileLocation RelativeToOutputDir {
                          outputDir = outputRootDir gf.file.root
                        , localPath = gf.file.path
                        }
                    , filePolicy  = filePolicy
                    , dirPolicy   = dirPolicy
                    , content     = gf.content
                    }
                | gf <- allFiles
                ]

          pure (Right (map (.file) allFiles), actions)

    let tracerConfigDelayedIO :: TracerConfig SafeLevel DelayedIOMsg
        tracerConfigDelayedIO = contramap SafeDelayedIOMsg tracerConfigSafe
    runExceptT $ withTracerSafe tracerConfigDelayedIO $ \tracerSafe ->
      case eRes of
        Left er                    -> throwError $ BindgenErrorReported er
        Right (Left bindgenErr, _) -> throwError bindgenErr
        Right ( Right outputFiles
              , delayedActions )   -> do
          withExceptT BindgenDelayedIOError $ mapM_ checkPolicy delayedActions
          liftIO $ executeDelayedIOActions tracerSafe executionMode delayedActions
          pure outputFiles

-- | The description string for a 'DelayedIO' action, based on the origin of
-- the generated file
descriptionOf :: OutputOrigin -> String
descriptionOf = \case
    HeaderModule _ _     -> "Bindings"
    HeaderBootFile _     -> "Boot file"
    GlobalCallbackModule -> "Global callback module"
    BindingSpecFile _    -> "Binding specification"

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
  -> Artefact l ()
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
writeUseDeclGraph :: FilePolicy -> DirPolicy -> Maybe FilePath -> Artefact l ()
writeUseDeclGraph filePolicy dirPolicy mPath = do
    useDeclGraph <- getUseDeclGraph
    let rendered = UseDeclGraph.renderMermaid useDeclGraph
    case mPath of
      Nothing   ->
        Lift $ delay $ WriteToStdOut $ StringContent rendered
      Just path ->
        write filePolicy dirPolicy "use-decl graph" (UserSpecified path) rendered

-- | Write the parsed doxygen state to @STDOUT@ or a file.
writeDoxygen :: FilePolicy -> DirPolicy -> Maybe FilePath -> Artefact l ()
writeDoxygen filePolicy dirPolicy mPath = do
    doxy <- DoxygenA
    let rendered = show doxy
    case mPath of
      Nothing   ->
        Lift $ delay $ WriteToStdOut $ StringContent rendered
      Just path ->
        write filePolicy dirPolicy "doxygen" (UserSpecified path) rendered

-- | Get bindings (single module).
getBindings :: ModuleRenderConfig -> Artefact l String
getBindings mrc = do
    name   <- ModuleBaseName
    dirs   <- RootDirectives
    decls  <- FinalDecls
    tags   <- getExportTags
    when (all nullDecls decls) $ EmitTrace $ NoBindingsSingleModule name
    config <- getConfig
    let fns = config.frontend.fieldNamingStrategy
    pure $ render $
      translateModuleSingle fns mrc dirs name (resolveExports tags) decls

-- | Write bindings to file.
writeBindings ::
     ModuleRenderConfig
  -> FilePolicy
  -> DirPolicy
  -> FilePath
  -> Artefact l ()
writeBindings mrc filePolicy dirPolicy path = do
    bindings <- getBindings mrc
    write filePolicy dirPolicy "bindings" (UserSpecified path) bindings

-- | Write bindings to a directory (single module combining all categories).
--
-- Unlike 'writeBindings', this writes to a directory and automatically
-- constructs the file path from the module name, similar to
-- 'writeBindingsMultiple' but generating only one file.
writeBindingsSingle ::
     ModuleRenderConfig
  -> FilePolicy
  -> DirPolicy
  -> FilePath
  -> Artefact l ()
writeBindingsSingle mrc filePolicy dirPolicy hsOutputDir = do
    moduleBaseName <- ModuleBaseName
    bindings       <- getBindings mrc
    let localPath :: FilePath
        localPath = Hs.moduleNamePath $
            fromBaseModuleName moduleBaseName Nothing

        location :: FileLocation
        location = RelativeFileLocation RelativeToOutputDir{
              outputDir = hsOutputDir
            , localPath = localPath
            }

    write filePolicy dirPolicy "bindings" location bindings

-- | Get bindings (one module per binding category)
getBindingsMultiple :: ModuleRenderConfig -> Artefact l (ByCategory_ (Maybe String))
getBindingsMultiple mrc = do
    name   <- ModuleBaseName
    dirs   <- RootDirectives
    decls  <- FinalDecls
    tags   <- getExportTags
    when (all nullDecls decls) $
      EmitTrace $ NoBindingsMultipleModules name
    config <- getConfig
    let fns = config.frontend.fieldNamingStrategy
    pure $ fmap (render . fst) <$>
      translateModuleMultiple
        fns
        mrc
        DoNotGenerateHsBoot
        dirs
        name
        []
        (resolveExports tags)
        decls

-- | Write bindings to files in provided output directory.
--
-- Each file contains a different binding category.
--
-- If no file is given, print to standard output.
writeBindingsMultiple ::
     ModuleRenderConfig
  -> FilePolicy
  -> DirPolicy
  -> FilePath
  -> Artefact l ()
writeBindingsMultiple mrc filePolicy dirPolicy hsOutputDir = do
    moduleBaseName     <- ModuleBaseName
    bindingsByCategory <- getBindingsMultiple mrc
    writeByCategory
      filePolicy
      dirPolicy
      "Bindings"
      hsOutputDir
      moduleBaseName
      bindingsByCategory

-- | Write binding specifications to file.
writeBindingSpec ::
     FilePolicy
  -> DirPolicy
  -> FilePath
  -> Artefact l ()
writeBindingSpec filePolicy dirPolicy path = do
    moduleBaseName <- ModuleBaseName
    includeGraph   <- getIncludeGraph
    declDB         <- getDeclDB
    getMainHeaders <- getGetMainHeaders
    omittedTypes   <- getOmittedTypes
    squashedTypes  <- getSquashedTypes
    hsDecls        <- HsDecls
    -- Binding specifications only specify types.
    let bs =
          genBindingSpec
            (BindingSpec.getFormat path)
            (fromBaseModuleName moduleBaseName (Just CType))
            includeGraph
            declDB
            getMainHeaders
            omittedTypes
            squashedTypes
            (view (lensForCategory CType) hsDecls)
        fileDescription = FileDescription {
              description = "Binding specifications"
            , location    = UserSpecified path
            , filePolicy  = filePolicy
            , dirPolicy   = dirPolicy
            , content     = ByteStringContent bs
            }
    Lift $ delay $ WriteToFile fileDescription

-- | Create test suite in directory.
writeTests :: FilePath -> Artefact l ()
writeTests _testDir = do
    -- moduleBaseName  <- ModuleBaseName
    -- rootDirectives  <- RootDirectives
    -- hsDecls         <- HsDecls
    -- liftIO $
    --   genTests
    --     rootDirectives
    --     hsDecls
    --     moduleBaseName
    --     testDir
    throwPure_TODO 22 "Test generation integrated into the artefact API"

-- | A base module and the headers its bindings come from
--
-- The base module names the family of modules that hold the bindings, one
-- per binding category (see 'HsBindgen.Config.Prelims.fromBaseModuleName').
data ModuleHeaders = ModuleHeaders {
      baseModule :: BaseModuleName
      -- | Each header as it was @#include@d, ordered by its first binding
    , headers    :: [C.HashIncludeArg]
    }
  deriving stock (Show, Eq)

-- | The headers of a base module, from the declarations it has bindings for
--
-- The caller decides which declarations make up the base module, and passes
-- them in the order of their bindings. Each header that contains one of them
-- is listed once, spelled as it was @#include@d, where its first binding is.
-- Macros defined by root directives or @-D@ options are in no header, so the
-- list can be empty.
moduleHeaders :: BaseModuleName -> [C.Decl l Final] -> ModuleHeaders
moduleHeaders name decls = ModuleHeaders{
      baseModule = name
    , headers    = map snd $ nubOrdOn fst headerArgs
    }
  where
    -- All declarations in a header have the same include argument, so it does
    -- not matter which one 'nubOrdOn' keeps.
    headerArgs :: [(RealPath, C.HashIncludeArg)]
    headerArgs = [
        (path, info.includeArg)
      | decl <- decls
      , C.InHeader path   <- [singleLocPath decl.info.loc]
      , C.FromHeader info <- [decl.info.origin]
      ]

-- | The base module of this @hs-bindgen@ run and its headers
--
-- Passes every reified declaration to 'moduleHeaders', since each one has a
-- binding in one of the modules: the CLI always generates at least one
-- category of binding for every kind of declaration. 'Nothing' if there is
-- nothing to bind.
getModuleHeaders :: Artefact l (Maybe ModuleHeaders)
getModuleHeaders = do
    name  <- ModuleBaseName
    decls <- getReifiedC
    pure $
      if null decls
        then Nothing
        else Just $ moduleHeaders name decls

{-------------------------------------------------------------------------------
  Low-level artefacts
-------------------------------------------------------------------------------}

getConfig :: Artefact l BindgenConfig
getConfig = Lift askConfig

getGetMainHeaders :: Artefact l ProcessIncludes.GetMainHeaders
getGetMainHeaders = (.getMainHeaders) <$> ParseInfoA

getIncludeGraph :: Artefact l IncludeGraph
getIncludeGraph = (.includeGraph) <$> ParseInfoA

getDeclDB :: Artefact l (DeclDB l Final)
getDeclDB = (.db) <$> FrontendPassA FinalPass

getUseDeclGraph :: Artefact l UseDeclGraph
getUseDeclGraph = UseDeclGraph.fromDeclUseGraph <$> getDeclUseGraph

getDeclUseGraph :: Artefact l DeclUseGraph
getDeclUseGraph = (.declUseGraph) <$> getDeclDB

getOmittedTypes :: Artefact l [(C.DeclId, RealPath)]
getOmittedTypes =
    Map.toList . DeclDB.getOmitted <$> getDeclDB

-- | In the order of the generated bindings (see 'HsBindgen.Backend.runBackend')
getReifiedC :: Artefact l [C.Decl l Final]
getReifiedC = do
    final <- FrontendPassA FinalPass
    pure $
      DeclDB.active (DeclUseGraph.outputOrder final.includeGraph) final.db

-- TODO <https://github.com/well-typed/hs-bindgen/issues/1549>
-- When we properly record aliases, we may not need this anymore.
getSquashedTypes :: Artefact l [(C.DeclId, (RealPath, Hs.Name Hs.NsTypeConstr))]
getSquashedTypes = do
  declDB <- getDeclDB
  let translatedDeclIds =
        Set.fromList $ map (.id.cName) $ DeclDB.active DeclDB.AnyOrder declDB
  pure $ Map.toList $ DeclDB.getSquashed declDB translatedDeclIds

getDependencies :: Artefact l [RealPath]
getDependencies = IncludeGraph.toSortedList <$> getIncludeGraph

{-------------------------------------------------------------------------------
  Helpers
-------------------------------------------------------------------------------}

write :: FilePolicy -> DirPolicy -> String -> FileLocation -> String -> Artefact l ()
write filePolicy dirPolicy what loc str
  | null str =
    EmitTrace $ SkipWriteToFileNoBindings loc
  | otherwise =
    Lift $ delay $
      WriteToFile $ FileDescription what loc filePolicy dirPolicy (StringContent str)

writeByCategory ::
     FilePolicy
  -> DirPolicy
  -> String
  -> FilePath
  -> BaseModuleName
  -> ByCategory_ (Maybe String)
  -> Artefact l ()
writeByCategory filePolicy dirPolicy what dir moduleBaseName =
    sequence_ . mapWithCategory_ writeCategory
  where
    writeCategory :: Category -> Maybe String -> Artefact l ()
    writeCategory _    Nothing   = pure ()
    writeCategory cat (Just str) =
        write filePolicy dirPolicy whatWithCategory location str
      where
        localPath :: FilePath
        localPath = Hs.moduleNamePath $
            fromBaseModuleName moduleBaseName (Just cat)

        whatWithCategory :: String
        whatWithCategory = what ++ " (" ++ show cat ++ ")"

        location :: FileLocation
        location = RelativeFileLocation RelativeToOutputDir{
              outputDir = dir
            , localPath = localPath
            }

nullDecls :: ([a], [b]) -> Bool
nullDecls (xs, ys) = null xs && null ys

{-------------------------------------------------------------------------------
  Export tags
-------------------------------------------------------------------------------}

-- | Fetch doxygen data and final C declarations, then precompute export tags.
getExportTags :: Artefact l ExportTags
getExportTags = do
    doxy   <- DoxygenA
    declDB <- getDeclDB
    pure $ computeExportTags doxy $ DeclDB.active DeclDB.AnyOrder declDB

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
