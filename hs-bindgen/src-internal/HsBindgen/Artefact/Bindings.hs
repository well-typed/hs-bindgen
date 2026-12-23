-- | Read bindings in memory or render and queue the files that
-- "HsBindgen.Output" plans for this request.
module HsBindgen.Artefact.Bindings (
    getFinalDecls
  , getBindingsMultiple
  , getBindingSpec
  , writeBindings
  , getDryRunListing
  ) where

import Data.ByteString (ByteString)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import HsBindgen.Artefact
import HsBindgen.ArtefactM
import HsBindgen.Backend
import HsBindgen.Backend.Category
import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Backend.Hs.CallConv (CWrapper)
import HsBindgen.Backend.Hs.Haddock.Documentation qualified as HsDoc
import HsBindgen.Backend.HsBoot.Translation (translateHsBoot)
import HsBindgen.Backend.HsModule.Render (render, renderHsBoot)
import HsBindgen.Backend.HsModule.Translation
import HsBindgen.Backend.HsModule.Translation.Doxygen
import HsBindgen.Backend.Plan
import HsBindgen.Backend.SHs.AST qualified as SHs
import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.BindingSpec.Gen (genBindingSpec)
import HsBindgen.Config.Internal
import HsBindgen.DryRun
import HsBindgen.Frontend (ParseInfo (..))
import HsBindgen.Frontend.Placement
import HsBindgen.Frontend.ProcessIncludes (GetMainHeaders)
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Translation (DeclIdPair (..))
import HsBindgen.Output

-- | Template Haskell consumes the simplified declarations directly.
getFinalDecls :: Artefact Single l (ByCategory_ ([CWrapper], [SHs.SDecl]))
getFinalDecls = do
    bindings <- singleBindings
    Lift $ runCached bindings.finalDecls

-- Single-header requests can use the root bindings without planning files.
singleBindings :: Artefact Single l (Bindings l)
singleBindings = do
    byUnit <- BindingsA
    case byUnit of
      SingleUnit bindings -> pure bindings

-- | Render each nonempty category of the single unit.
getBindingsMultiple ::
     ModuleRenderConfig -> Artefact Single l (ByCategory_ (Maybe String))
getBindingsMultiple mrc = do
    -- Report include notices before Clang setup in single mode.
    dirs     <- RootDirectives
    bindings <- singleBindings
    modules  <- categoryModules mrc dirs RootUnit bindings
    when (all isNothing modules) $
      EmitTrace $ NoBindingsMultipleModules bindings.plan.baseModule
    pure (fmap render <$> modules)

-- | Combine a unit's selected binding categories into one module.
combinedModule ::
     ModuleRenderConfig
  -> Bindings l
  -> Artefact m l HsModule
combinedModule mrc bindings = do
    dirs    <- RootDirectives
    decls   <- Lift $ runCached bindings.finalDecls
    exports <- unitExports bindings.plan
    let base = bindings.plan.baseModule
    when (all nullDecls decls) $ EmitTrace $ NoBindingsSingleModule base
    config <- getConfig
    pure $ translateModuleSingle config.frontend.fieldNamingStrategy
      mrc dirs base exports decls
  where
    nullDecls :: ([a], [b]) -> Bool
    nullDecls (xs, ys) = null xs && null ys

-- | Build one module for each nonempty binding category of a unit.
categoryModules ::
     ModuleRenderConfig
  -> [C.RootDirective C.HashIncludeArg]
  -> Unit m
  -> Bindings l
  -> Artefact m l (ByCategory_ (Maybe HsModule))
categoryModules mrc dirs unit bindings = do
    let plan = bindings.plan
    exports <- unitExports plan
    decls   <- Lift $ runCached bindings.finalDecls
    config  <- getConfig
    let modules = translateModuleMultiple config.frontend.fieldNamingStrategy
          mrc dirs plan.baseModule plan.sourcePeers exports decls
    pure $ case unit of
      VendorUnit -> over (lensForCategory CType)
                      (fmap (withModuleDoc vendorModuleDoc)) modules
      _          -> modules

-- | Encode a standalone spec without forcing module rendering.
getBindingSpec :: BindingSpec.Format -> Artefact Single l ByteString
getBindingSpec format = singleBindings >>= standaloneSpec format

standaloneSpec :: BindingSpec.Format -> Bindings l -> Artefact m l ByteString
standaloneSpec format bindings = do
    types <- specTypes bindings
    encodeSpec format [] bindings.plan types

specTypes :: Bindings l -> Artefact m l [Hs.Decl l]
specTypes bindings =
    view (lensForCategory CType) <$> Lift (runCached bindings.hsDecls)

-- | In a library, prefer an include path relative to a user-supplied
-- directory. A standalone spec records the original main headers.
encodeSpec ::
     BindingSpec.Format
  -> [FilePath]
  -> BindingPlan l
  -> [Hs.Decl l]
  -> Artefact m l ByteString
encodeSpec format includeDirs plan types = do
    db   <- getDeclDB
    meta <- ParseInfoA
    let headers :: GetMainHeaders
        headers header = case headerIncludeArgs includeDirs header of
          name : names -> Right (name NonEmpty.:| names)
          []           -> meta.getMainHeaders header
    pure $ genBindingSpec format
      (fromBaseModuleName plan.baseModule (Just CType))
      meta.includeGraph db headers
      (Map.toList plan.omitted) (Map.toList plan.squashedIn) types

-- | Plan the whole request, then render and queue each file. A dry run
-- follows the same steps and reads the paths from the queue. The driver
-- checks the file policies before it executes any writes.
writeBindings ::
     ModuleRenderConfig
  -> FilePolicy
  -> DirPolicy
  -> BindingOutput m
  -> Artefact m l [BindingPlan l]
writeBindings mrc fp dp request = do
    checkRootDirectivesEarly request
    byUnit <- BindingsA
    -- Leave the error for the driver and skip rendering both sides of
    -- the collision. Later requests can still use the cached bindings.
    outputs <- case planOutput request byUnit of
      Left err -> do
        Lift $ delay $ ReportPlanError err
        pure []
      Right planned -> pure planned
    reportPlanDiagnostics request outputs

    rendered <- concat <$> traverse (renderUnitFiles mrc) outputs
    let generated = [(file, bytes) | (file, Just bytes) <- rendered]
    checkGeneratedFiles request rendered generated

    forM_ generated $ \(file, bytes) ->
      Lift $ delay $ WriteToFile $ FileDescription
        file.description file.location fp dp bytes
    pure [
        output.bindings.plan
      | output <- outputs, includeInModuleListing output
      ]

-- | Single-header mode reports @#include@ notices even if Clang setup
-- fails. Request 'RootDirectives' before 'BindingsA' and let the parser
-- reuse the cached result. Library mode defers this check until parsing.
checkRootDirectivesEarly :: BindingOutput m -> Artefact m l ()
checkRootDirectivesEarly = \case
    LibraryFiles{} -> pure ()
    _              -> void RootDirectives

-- | Report which modules the plan adds or omits. A binding spec can be
-- the only file left when no category produces a module. Combined output
-- always has a module, so 'combinedModule' reports when it is empty.
reportPlanDiagnostics :: BindingOutput m -> [UnitOutput m l] -> Artefact m l ()
reportPlanDiagnostics request outputs = case request of
    LibraryFiles{}  -> reportLibraryDiagnostics outputs
    CategoryFiles{} -> forM_ outputs $ \output ->
      when (all ((== SpecFile) . (.kind)) output.files) $
        EmitTrace $ NoBindingsMultipleModules output.bindings.plan.baseModule
    _ -> pure ()

-- The module listing pairs base modules with their declaring headers.
-- The shared callback file has no header, so only the file listing shows it.
includeInModuleListing :: UnitOutput m l -> Bool
includeInModuleListing output = case output.unit of
    RootUnit     -> not (null output.bindings.plan.decls)
    CallbackUnit -> False
    _            -> not (null output.files)

-- Report these before rendering, even on a dry run. Empty headers explain
-- gaps in the listing, while the vendor message explains an extra module.
reportLibraryDiagnostics :: [UnitOutput Library l] -> Artefact Library l ()
reportLibraryDiagnostics outputs = do
    let emitting = filter includeInModuleListing outputs
    unless (all (Set.null . (.bindings.plan.sourcePeers)) emitting) $
      EmitTrace $ LibraryMsg LibraryAutoBootFiles
    forM_ [bindings.plan | UnitOutput VendorUnit bindings _ <- emitting] $
      \plan -> forM_ (NonEmpty.nonEmpty plan.decls) $ \decls -> do
        EmitTrace $ LibraryMsg $
          LibraryVendorModule plan.baseModule (length decls)
        EmitTrace $ LibraryMsg $
          LibraryVendorDecls plan.baseModule (fmap (.id.declId) decls)
    sequence_
      [ EmitTrace $ LibraryMsg $
          LibraryEmptyUnit bindings.plan.baseModule header
      | UnitOutput (LibraryUnit header) bindings [] <- outputs
      ]

-- | Library mode relies on the planned paths to detect collisions.
-- Each generated file keeps its planned path, so the lists can differ
-- only when a renderer returns 'Nothing' for a planned file.
checkGeneratedFiles ::
     BindingOutput m
  -> [(OutputFile, Maybe FileContent)]
  -> [(OutputFile, FileContent)]
  -> Artefact m l ()
checkGeneratedFiles request rendered generated = case request of
    LibraryFiles{} ->
      when (length generated /= length rendered) $
        EmitTrace $ LibraryMsg $
          LibraryOutputMismatch (paths rendered) (paths generated)
    _ -> pure ()
  where
    paths :: [(OutputFile, a)] -> [FilePath]
    paths files = List.sort [
        relative.localPath
      | (OutputFile{location = RelativeFileLocation relative}, _) <- files
      ]

-- The file kind selects the renderer. Keep the planned file even if the
-- renderer supplies no content so 'checkGeneratedFiles' can report it.
renderUnitFiles ::
     ModuleRenderConfig
  -> UnitOutput m l
  -> Artefact m l [(OutputFile, Maybe FileContent)]
renderUnitFiles mrc (UnitOutput unit bindings files) = do
    -- A squashed typedef can warrant a spec without a types module.
    -- Only category modules and boot files demand the category renderer.
    moduleFor <- if any (needsCategories . (.kind)) files
      then do
        dirs <- RootDirectives
        modules <- categoryModules mrc dirs unit bindings
        pure $ \cat -> view (lensForCategory cat) modules
      else pure (const Nothing)
    forM files $ \file -> do
      content <- case file.kind of
        CombinedModule ->
          Just . StringContent . render <$> combinedModule mrc bindings
        CategoryModule cat -> pure $
          StringContent . render <$> moduleFor cat
        BootFile -> pure $
          StringContent . renderHsBoot . translateHsBoot <$> moduleFor CType
        SpecFile -> fmap ByteStringContent <$> renderSpec file.location bindings
      pure (file, content)
  where
    needsCategories = \case
      CombinedModule   -> False
      CategoryModule{} -> True
      BootFile         -> True
      SpecFile         -> False

-- | Compute Doxygen tags from the unit's C declarations. The returned
-- function takes the Haskell declarations of one module and groups its
-- exports using those tags.
unitExports ::
     BindingPlan l -> Artefact m l ([SHs.SDecl] -> [ExportEntry])
unitExports plan = do
    doxy <- DoxygenA
    pure $ resolveExports $ computeExportTags doxy plan.decls

renderSpec :: FileLocation -> Bindings l -> Artefact m l (Maybe ByteString)
renderSpec location bindings = case location of
    UserSpecified path ->
      Just <$> standaloneSpec (BindingSpec.getFormat path) bindings
    RelativeFileLocation relative -> do
      types <- specTypes bindings
      if null types && Map.null bindings.plan.squashedIn
        then pure Nothing
        else do
          dirs <- IncludeDirs
          let format = BindingSpec.getFormat relative.outputDir
          Just <$> encodeSpec format dirs bindings.plan types

-- | Report the files queued so far and the headers contributing to each unit.
getDryRunListing :: [BindingPlan l] -> Artefact m l DryRunListing
getDryRunListing plans = do
    actions <- Lift delayedSoFar
    case checkPlan actions of
      Left _   -> pure DryRunListing{modules = [], files = []}
      Right () -> do
        dirs <- IncludeDirs
        db   <- getDeclDB
        pure DryRunListing {
            modules = [
                moduleHeaders dirs db plan.baseModule plan.decls | plan <- plans
              ]
          , files   = delayedFiles actions
          }

-- | The Haddock of the vendor module (see "HsBindgen.Frontend.Placement")
--
-- Its declarations keep the usual Haddocks, as in single-header mode.
vendorModuleDoc :: HsDoc.Comment
vendorModuleDoc = mconcat [
      HsDoc.title [
          HsDoc.TextContent "Copies of declarations from outside the"
        , HsDoc.monospace "--library"
        , HsDoc.TextContent "directories"
        ]
    , HsDoc.paragraph [
          HsDoc.TextContent
            "The selection keeps them, usually because program slicing pulls in what the library uses."
        ]
    , HsDoc.paragraph [
          HsDoc.TextContent
            "To share them between libraries, generate their bindings once, and pass that binding specification with"
        , HsDoc.monospace "--external-binding-spec"
        , HsDoc.TextContent "to each library run."
        ]
    ]
