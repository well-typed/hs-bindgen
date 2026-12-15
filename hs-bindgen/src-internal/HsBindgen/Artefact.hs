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
import Text.SimplePrettyPrint ((<+>), (><))
import Text.SimplePrettyPrint qualified as PP

import Clang.Paths (RealPath)

import HsBindgen.ArtefactM
import HsBindgen.Backend
import HsBindgen.Backend.Category
import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Backend.Hs.CallConv (CWrapper)
import HsBindgen.Backend.SHs.AST qualified as SHs
import HsBindgen.Boot
import HsBindgen.Config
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
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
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

-- | Build artefact.
data Artefact l (a :: Star) where
  -- * Boot
  RootDirectives  :: Artefact l [C.RootDirective C.HashIncludeArg]
  ModuleBaseName  :: Artefact l BaseModuleName
  -- * Frontend
  ParseInfoA      :: Artefact l ParseInfo
  DoxygenA        :: Artefact l Doxygen
  FrontendPassA   :: FrontendPass l result -> Artefact l result
  -- * Backend
  HsDecls         :: Artefact l (ByCategory_ [Hs.Decl l])
  FinalDecls      :: Artefact l (ByCategory_ ([CWrapper], [SHs.SDecl]))
  -- * Control flow
  EmitTrace       :: ArtefactMsg -> Artefact l ()
  Lift            :: ArtefactM a -> Artefact l a
  Bind            :: Artefact l b -> (b -> Artefact l c) -> Artefact l c

instance Functor (Artefact l) where
  fmap :: (a -> b) -> Artefact l a -> Artefact l b
  fmap = liftM

instance Applicative (Artefact l) where
  pure :: a -> Artefact l a
  pure = Lift . pure

  (<*>) :: Artefact l (a -> b) -> Artefact l a -> Artefact l b
  (<*>) = ap

instance Monad (Artefact l) where
  (>>=) :: Artefact l a -> (a -> Artefact l b) -> Artefact l b
  (>>=) = Bind

{-------------------------------------------------------------------------------
  Run artefacts
-------------------------------------------------------------------------------}

-- | Compute the results of a list of artefacts.
--
-- All top-level artefacts will be cached (this is not true for computed
-- artefacts, using, for example, the 'Functor' interface, or 'Lift').
runArtefacts :: forall a l.
     Tracer ArtefactMsg
  -> BindgenConfig
  -> BootArtefact l
  -> FrontendArtefact l
  -> BackendArtefact l
  -> Artefact l a
  -> IO (a, [DelayedIO])
runArtefacts tracer config boot frontend backend artefact =
    second reverse <$> (runArtefactM (runArtefact artefact) config)
  where
    runArtefact :: forall x. Artefact l x -> ArtefactM x
    runArtefact = \case
        --Boot.
        RootDirectives  -> runCached boot.rootDirectives
        ModuleBaseName  -> pure boot.baseModule
        -- Frontend.
        ParseInfoA      -> runCached frontend.parseMeta
        DoxygenA        -> runCached frontend.doxygen
        FrontendPassA p -> runFrontendPass p
        -- Backend.
        HsDecls         -> runCached backend.hsDecls
        FinalDecls      -> runCached backend.finalDecls
        -- Control flow
        (EmitTrace x)   -> emitTrace tracer x
        (Lift   f)      -> f
        (Bind x f)      -> runArtefact x >>= runArtefact . f

    runFrontendPass :: FrontendPass l result -> ArtefactM result
    runFrontendPass = \case
        ParsePass                    -> runCached frontend.parse
        SimplifyASTPass              -> runCached frontend.simplifyAST
        FillUnnamedIdsPass           -> runCached frontend.fillUnnamedIds
        EnrichCommentsPass           -> runCached frontend.enrichComments
        ConstructTranslationUnitPass -> runCached frontend.constructTranslationUnit
        TypecheckMacrosPass          -> runCached frontend.typecheckMacros
        ApplyMacroFallbackPass       -> runCached frontend.applyMacroFallback
        ReparseMacroExpansionsPass   -> runCached frontend.reparseMacroExpansions
        ResolveBindingSpecsPass      -> runCached frontend.resolveBindingSpecs
        MangleNamesPass              -> runCached frontend.mangleNames
        TranslateTypesPass           -> runCached frontend.translateTypes
        ResolveInstancesPass         -> runCached frontend.resolveInstances
        SelectPass                   -> runCached frontend.select
        FinalPass                    -> runCached frontend.final

getConfig :: Artefact l BindgenConfig
getConfig = Lift askConfig

getIncludeGraph :: Artefact l IncludeGraph
getIncludeGraph = (.includeGraph) <$> ParseInfoA

getDeclDB :: Artefact l (DeclDB l Final)
getDeclDB = (.db) <$> FrontendPassA FinalPass

getUseDeclGraph :: Artefact l UseDeclGraph
getUseDeclGraph = DeclUseGraph.fromDeclUseGraph <$> getDeclUseGraph

getDeclUseGraph :: Artefact l DeclUseGraph
getDeclUseGraph = (.declUseGraph) <$> getDeclDB

getDependencies :: Artefact l [RealPath]
getDependencies = IncludeGraph.toSortedList <$> getIncludeGraph

{-------------------------------------------------------------------------------
  Traces
-------------------------------------------------------------------------------}

data ArtefactMsg =
      NoBindingsSingleModule BaseModuleName
    | NoBindingsMultipleModules BaseModuleName
    | SkipWriteToFileNoBindings FileLocation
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

instance IsTrace SafeLevel ArtefactMsg where
  getDefaultLogLevel = \case
    NoBindingsSingleModule{}    -> SafeNotice
    NoBindingsMultipleModules{} -> SafeNotice
    SkipWriteToFileNoBindings{} -> SafeNotice
  getSource = const HsBindgen
  getTraceId = \case
    NoBindingsSingleModule{}    -> "artefact-no-bindings-single"
    NoBindingsMultipleModules{} -> "artefact-no-bindings-multiple"
    SkipWriteToFileNoBindings{} -> "artefact-skip-write-file"
