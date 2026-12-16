module HsBindgen.Artefact.Bindings (
    getFinalDecls
  , getBindingsMultiple
  , getBindingSpec
  , getBindings
  , vendorModuleDoc
  ) where

import Data.ByteString (ByteString)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map

import HsBindgen.Artefact
import HsBindgen.ArtefactM
import HsBindgen.Backend
import HsBindgen.Backend.Category
import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Backend.Hs.CallConv (CWrapper)
import HsBindgen.Backend.Hs.Haddock.Documentation qualified as HsDoc
import HsBindgen.Backend.HsModule.Render (render)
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

-- | Get bindings (single module).
getBindings :: ModuleRenderConfig -> Artefact Single l String
getBindings mrc = do
    void RootDirectives
    bindings <- singleBindings
    render <$> combinedModule mrc bindings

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

-- | Compute Doxygen tags from the unit's C declarations. The returned
-- function takes the Haskell declarations of one module and groups its
-- exports using those tags.
unitExports ::
     BindingPlan l -> Artefact m l ([SHs.SDecl] -> [ExportEntry])
unitExports plan = do
    doxy <- DoxygenA
    pure $ resolveExports $ computeExportTags doxy plan.decls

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
