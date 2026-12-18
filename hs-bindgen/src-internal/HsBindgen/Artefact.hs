module HsBindgen.Artefact (
    -- * Frontend passes
    FrontendPass(..)
    -- * Artefacts
  , Artefact(..)
  , runArtefacts
  , getConfig
  , getIncludeGraph
  , getDeclDB
  , getUseDeclGraph
  , getDeclUseGraph
  , getDependencies
  , ArtefactMsg(..)
  )
where

import Control.Monad (liftM)
import Control.Monad.Except (ExceptT (..), runExceptT, throwError)
import Control.Monad.Trans.Class (lift)
import Text.SimplePrettyPrint ((<+>), (><))
import Text.SimplePrettyPrint qualified as PP

import Clang.Paths (RealPath)

import HsBindgen.ArtefactM
import HsBindgen.Backend
import HsBindgen.Boot
import HsBindgen.Cache (Cached)
import HsBindgen.Config.Internal
import HsBindgen.Frontend
import HsBindgen.Frontend.Analysis.DeclUseGraph (DeclUseGraph, UseDeclGraph)
import HsBindgen.Frontend.Analysis.DeclUseGraph qualified as DeclUseGraph
import HsBindgen.Frontend.Analysis.IncludeGraph (IncludeGraph)
import HsBindgen.Frontend.Analysis.IncludeGraph qualified as IncludeGraph
import HsBindgen.Frontend.DeclDB (DeclDB (..))
import HsBindgen.Frontend.Pass.ApplyMacroFallback.IsPass (ApplyMacroFallback)
import HsBindgen.Frontend.Pass.ConstructTranslationUnit.IsPass
import HsBindgen.Frontend.Pass.EnrichComments.IsPass (EnrichComments)
import HsBindgen.Frontend.Pass.FillUnnamedIds.IsPass (FillUnnamedIds)
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Frontend.Pass.MangleNames.IsPass (MangleNames)
import HsBindgen.Frontend.Pass.Parse.IsPass (Parse)
import HsBindgen.Frontend.Pass.Parse.Result (ParseResult)
import HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass (ReparseMacroExpansions)
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass (ResolveBindingSpecs)
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass (ResolveInstances)
import HsBindgen.Frontend.Pass.Select.IsPass (Select)
import HsBindgen.Frontend.Pass.SimplifyAST.IsPass (SimplifyAST)
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass (TranslateTypes)
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass (TypecheckMacros)
import HsBindgen.Frontend.Placement
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Output (FileLocation, LibraryMsg, PlanError (..))
import HsBindgen.Util.Tracer

import Doxygen.Parser (Doxygen)

{-------------------------------------------------------------------------------
  Frontend passes
-------------------------------------------------------------------------------}

-- | Frontend passes
--
-- Each constructor corresponds to a frontend pass carrying the result type of
-- that pass. See "HsBindgen.Frontend" for the pass ordering and descriptions.
data FrontendPass (l :: Star) (result :: Star) where
  ParsePass
    :: FrontendPass l [ParseResult       l Parse]
  SimplifyASTPass
    :: FrontendPass l [ParseResult       l SimplifyAST]
  FillUnnamedIdsPass
    :: FrontendPass l [ParseResult       l FillUnnamedIds]
  EnrichCommentsPass
    :: FrontendPass l [ParseResult       l EnrichComments]
  ConstructTranslationUnitPass
    :: FrontendPass l (C.TranslationUnit l ConstructTranslationUnit)
  TypecheckMacrosPass
    :: FrontendPass l (C.TranslationUnit l TypecheckMacros)
  ApplyMacroFallbackPass
    :: FrontendPass l (C.TranslationUnit l ApplyMacroFallback)
  ReparseMacroExpansionsPass
    :: FrontendPass l (C.TranslationUnit l ReparseMacroExpansions)
  ResolveBindingSpecsPass
    :: FrontendPass l (C.TranslationUnit l ResolveBindingSpecs)
  MangleNamesPass
    :: FrontendPass l (C.TranslationUnit l MangleNames)
  TranslateTypesPass
    :: FrontendPass l (C.TranslationUnit l TranslateTypes)
  ResolveInstancesPass
    :: FrontendPass l (C.TranslationUnit l ResolveInstances)
  SelectPass
    :: FrontendPass l (C.TranslationUnit l Select)
  FinalPass
    :: FrontendPass l (C.TranslationUnit l Final)

{-------------------------------------------------------------------------------
  Artefact
-------------------------------------------------------------------------------}

-- | A request for a pipeline result or an action that uses one.
-- 'ModeConfig' fixes @m@, so requests combined with 'Bind' share one mode.
-- Only the primitive pipeline results are cached.
data Artefact (m :: Mode) l a where
  -- * Boot
  RootDirectives :: Artefact m l [C.RootDirective C.HashIncludeArg]
  ModuleBaseName :: Artefact m l BaseModuleName
  IncludeDirs    :: Artefact m l [FilePath]
  -- * Frontend
  ParseInfoA     :: Artefact m l ParseInfo
  DoxygenA       :: Artefact m l Doxygen
  FrontendPassA  :: FrontendPass l a -> Artefact m l a
  -- * Backend
  BindingsA      :: Artefact m l (ByUnit m (Bindings l))
  -- * Control flow
  EmitTrace      :: ArtefactMsg -> Artefact m l ()
  RejectPlan     :: PlanError -> Artefact m l a
  Lift           :: ArtefactM a -> Artefact m l a
  Bind           :: Artefact m l b -> (b -> Artefact m l a) -> Artefact m l a

instance Functor (Artefact m l) where
  fmap :: (a -> b) -> Artefact m l a -> Artefact m l b
  fmap = liftM

instance Applicative (Artefact m l) where
  pure :: a -> Artefact m l a
  pure = Lift . pure

  (<*>) :: Artefact m l (a -> b) -> Artefact m l a -> Artefact m l b
  (<*>) = ap

instance Monad (Artefact m l) where
  (>>=) :: Artefact m l a -> (a -> Artefact m l b) -> Artefact m l b
  (>>=) = Bind

{-------------------------------------------------------------------------------
  Run artefacts
-------------------------------------------------------------------------------}

-- | Interpret requests against the caches of one run. We cache primitive
-- pipeline results. Computations built with 'fmap' or 'Lift' run each time
-- the caller requests them.
runArtefacts :: forall a m l.
     Tracer ArtefactMsg
  -> BindgenConfig
  -> BootArtefact l
  -> FrontendArtefact m l
  -> BackendArtefact m l
  -> Artefact m l a
  -> IO (Either PlanError (a, [DelayedIO]))
runArtefacts tracer config boot frontend backend artefact = do
    (result, actions) <- runArtefactM (runExceptT (runArtefact artefact)) config
    pure $ (, reverse actions) <$> result
  where
    cached :: Cached x -> ExceptT PlanError ArtefactM x
    cached = lift . runCached

    -- Only passes from name mangling onwards depend on placement. An
    -- earlier query can succeed even when the library has no headers.
    placed :: ExceptT PlacementError Cached x -> ExceptT PlanError ArtefactM x
    placed action = ExceptT $ first PlacementFailed <$> runCached (runExceptT action)

    runArtefact :: Artefact m l x -> ExceptT PlanError ArtefactM x
    runArtefact = \case
        -- Boot
        RootDirectives  -> cached boot.rootDirectives
        ModuleBaseName  -> pure boot.baseModule
        IncludeDirs     -> cached boot.includeDirs
        -- Frontend
        ParseInfoA      -> cached frontend.parseMeta
        DoxygenA        -> cached frontend.doxygen
        FrontendPassA p -> runFrontendPass p
        -- Backend
        BindingsA       -> placed backend.bindings
        -- Control flow
        EmitTrace x     -> lift $ emitTrace tracer x
        RejectPlan err  -> throwError err
        Lift f          -> lift f
        Bind x f        -> runArtefact x >>= runArtefact . f

    runFrontendPass :: FrontendPass l x -> ExceptT PlanError ArtefactM x
    runFrontendPass = \case
        ParsePass                    -> cached frontend.parse
        SimplifyASTPass              -> cached frontend.simplifyAST
        FillUnnamedIdsPass           -> cached frontend.fillUnnamedIds
        EnrichCommentsPass           -> cached frontend.enrichComments
        ConstructTranslationUnitPass -> cached frontend.constructTranslationUnit
        TypecheckMacrosPass          -> cached frontend.typecheckMacros
        ApplyMacroFallbackPass       -> cached frontend.applyMacroFallback
        ReparseMacroExpansionsPass   -> cached frontend.reparseMacroExpansions
        ResolveBindingSpecsPass      -> cached frontend.resolveBindingSpecs
        MangleNamesPass              -> placed frontend.mangleNames
        TranslateTypesPass           -> placed frontend.translateTypes
        ResolveInstancesPass         -> placed frontend.resolveInstances
        SelectPass                   -> placed frontend.select
        FinalPass                    -> placed frontend.final

getConfig :: Artefact m l BindgenConfig
getConfig = Lift askConfig

getIncludeGraph :: Artefact m l IncludeGraph
getIncludeGraph = (.includeGraph) <$> ParseInfoA

getDeclDB :: Artefact m l (DeclDB l Final)
getDeclDB = (.db) <$> FrontendPassA FinalPass

getUseDeclGraph :: Artefact m l UseDeclGraph
getUseDeclGraph = DeclUseGraph.fromDeclUseGraph <$> getDeclUseGraph

getDeclUseGraph :: Artefact m l DeclUseGraph
getDeclUseGraph = (.declUseGraph) <$> getDeclDB

getDependencies :: Artefact m l [RealPath]
getDependencies = IncludeGraph.toSortedList <$> getIncludeGraph

{-------------------------------------------------------------------------------
  Traces
-------------------------------------------------------------------------------}

data ArtefactMsg =
      NoBindingsSingleModule BaseModuleName
    | NoBindingsMultipleModules BaseModuleName
    | SkipWriteToFileNoBindings FileLocation
    | LibraryMsg LibraryMsg
  deriving stock (Show, Generic)

instance PrettyForTrace ArtefactMsg where
  prettyForTrace = \case
    -- Unlike the per-category modules, the single module is written even when
    -- it is empty. The build may expect the file if the module is listed in the
    -- .cabal file, and the literate preprocessor must produce it.
    NoBindingsSingleModule md ->
      "Module" <+> PP.show md <+> "is empty: there are no declarations to bind"
    NoBindingsMultipleModules md ->
      "No module for" <+> PP.show md >< ": there are no declarations to bind"
    SkipWriteToFileNoBindings fp ->
      "Skipping 'write file' operation (" >< PP.show fp >< "): file is empty"
    LibraryMsg msg -> prettyForTrace msg

instance IsTrace SafeLevel ArtefactMsg where
  getDefaultLogLevel = \case
    NoBindingsSingleModule{}    -> SafeNotice
    NoBindingsMultipleModules{} -> SafeNotice
    SkipWriteToFileNoBindings{} -> SafeNotice
    LibraryMsg msg              -> getDefaultLogLevel msg
  getSource = const HsBindgen
  getTraceId = \case
    NoBindingsSingleModule{}    -> "artefact-no-bindings-single"
    NoBindingsMultipleModules{} -> "artefact-no-bindings-multiple"
    SkipWriteToFileNoBindings{} -> "artefact-skip-write-file"
    LibraryMsg msg              -> getTraceId msg
