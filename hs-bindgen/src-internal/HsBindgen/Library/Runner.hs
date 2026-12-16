-- | Library runner: orchestrate the full library-mode pipeline
--
-- Processes all library headers in a single frontend run. Places each
-- declaration in the unit of its header, or in the unit of the vendor
-- declarations, runs the frontend passes from name mangling to selection, plans
-- the units on the result (see "HsBindgen.Library"), then generates the files
-- of each unit.
module HsBindgen.Library.Runner (
    runLibrary
  , LibraryResult(..)
  , LibraryUnitOutput(..)
  , GeneratedFile(..)
  , resultFiles
  ) where

import Control.Monad (forM, guard, unless, when)
import Control.Monad.Except (runExceptT)
import Data.ByteString (ByteString)
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Optics.Core (over, view)

import HsBindgen.Artefact.Bindings (vendorModuleDoc)
import HsBindgen.ArtefactM (FileContent (..))
import HsBindgen.Backend (BackendArtefact (..), Bindings (..))
import HsBindgen.Backend.Category (Category (..), lensForCategory,
                                   mapWithCategory_)
import HsBindgen.Backend.Hs.AST qualified as HsAST
import HsBindgen.Backend.HsBoot.Translation (translateHsBoot)
import HsBindgen.Backend.HsModule.Render (render, renderHsBoot)
import HsBindgen.Backend.HsModule.Translation (translateModuleMultiple,
                                               withModuleDoc)
import HsBindgen.Backend.HsModule.Translation.Doxygen (computeExportTags,
                                                       resolveExports)
import HsBindgen.Backend.Plan (BindingPlan (..))
import HsBindgen.BindingSpec.Gen qualified as BindingSpec
import HsBindgen.BindingSpec.Private.Common (Format)
import HsBindgen.Boot (BootArtefact (..))
import HsBindgen.Cache (getCached)
import HsBindgen.Config.Internal (BindgenConfig (..), FrontendConfig (..))
import HsBindgen.Config.Prelims (ModuleRenderConfig, fromBaseModuleName)
import HsBindgen.DryRun (ModuleHeaders, headerIncludeArgs, moduleHeaders)
import HsBindgen.Frontend (FrontendArtefact (..), ParseInfo (..))
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Frontend.Pass.FunPtrInstances qualified as FunPtrInstances
import HsBindgen.Frontend.Placement
import HsBindgen.Frontend.ProcessIncludes (GetMainHeaders)
import HsBindgen.Frontend.TranslationUnit (TranslationUnit (..))
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Translation (DeclIdPair (..))
import HsBindgen.Library qualified as Library
import HsBindgen.Output (LibraryMsg (..))
import HsBindgen.Output qualified as Output
import HsBindgen.Util.Tracer

import Doxygen.Parser (Doxygen)

{-------------------------------------------------------------------------------
  Output
-------------------------------------------------------------------------------}

-- | Everything an @hs-bindgen@ run in library mode generates
data LibraryResult = LibraryResult {
      -- | The generated files of each unit
      units          :: [LibraryUnitOutput]
      -- | Each unit of the plan with the headers its bindings come from, in
      -- plan order
    , modules        :: [ModuleHeaders]
    }

-- | The generated files of one unit (see "HsBindgen.Library")
data LibraryUnitOutput = LibraryUnitOutput {
      unit  :: Unit Library
      -- | Each planned output file paired with its rendered content
    , files :: [GeneratedFile]
    }

-- | A planned output file paired with its rendered content
data GeneratedFile = GeneratedFile {
      file    :: Output.OutputFile
    , content :: FileContent
    }

-- | Every generated file in a library result
resultFiles :: LibraryResult -> [GeneratedFile]
resultFiles result =
    concatMap (.files) result.units

{-------------------------------------------------------------------------------
  Runner
-------------------------------------------------------------------------------}

runLibrary ::
     forall l. Tracer LibraryMsg
  -> BindgenConfig
  -> BootArtefact l
  -> FrontendArtefact Library l
  -> BackendArtefact Library l
  -> ModuleRenderConfig
  -> Maybe Format
  -> IO (Either Output.PlanError LibraryResult)
runLibrary
  tracer
  config
  boot
  frontend
  backend
  mrc
  mBindingSpecFormat
  = do
    canonicalIncludeDirs <- getCached boot.includeDirs
    result <- getCached $ runExceptT $
      (,) <$> backend.bindings <*> frontend.funPtrInstances
    case result of
      Left err -> pure (Left (Output.PlacementFailed err))
      Right (bindings, funPtrResult) -> do
        -- Planning rejects name and path collisions before the backend runs,
        -- so a rejected @hs-bindgen@ run writes nothing.
        case Library.planLibrary mBindingSpecFormat bindings of
          Left err   -> pure (Left err)
          Right plan ->
            Right <$>
              generate canonicalIncludeDirs bindings funPtrResult.unit plan
  where
    fns = config.frontend.fieldNamingStrategy

    generate ::
         [FilePath]
         -- ^ Include directories of the @hs-bindgen@ run (canonicalized)
      -> ByUnit Library (Bindings l)
      -> TranslationUnit l Final
      -> [Output.UnitPlan l]
      -> IO LibraryResult
    generate includeDirs bindings tuFinal plan = do
        -- Inform the user when cycles are present and boot files will be
        -- generated for the affected modules.
        unless (all (Set.null . (.bindings.plan.sourcePeers)) plan) $
          traceWith tracer $ withCallStack LibraryAutoBootFiles

        -- Report what the vendor module holds: the count at the default
        -- verbosity, the declarations at a lower level.
        sequence_
          [ do traceWith tracer $ withCallStack $
                 LibraryVendorModule unitPlan.bindings.plan.baseModule (length decls)
               traceWith tracer $ withCallStack $
                 LibraryVendorDecls unitPlan.bindings.plan.baseModule (fmap (.id.declId) decls)
          | unitPlan@Output.UnitPlan{unit = VendorUnit} <- plan
          , Just decls <- [NonEmpty.nonEmpty unitPlan.bindings.plan.decls]
          ]

        -- Trace the headers whose units write nothing.
        let plannedUnits = Set.fromList (map (.unit) plan)
        sequence_
          [ traceWith tracer $ withCallStack $ LibraryEmptyUnit binding.plan.baseModule header
          | LibraryUnits bases <- [bindings]
          , (unit@(LibraryUnit header), binding) <- Map.toList bases
          , not (Set.member unit plannedUnits)
          ]

        rootDirs  <- getCached boot.rootDirectives
        doxygen   <- getCached frontend.doxygen

        -- The format and the parse metadata, when the @hs-bindgen@ run writes
        -- binding specifications
        mSpecInputs <- forM mBindingSpecFormat $ \format -> do
          parseMeta <- getCached frontend.parseMeta
          pure (format, parseMeta)

        let -- Encode the binding specification of a unit. A unit gets one if
            -- it has at least one CType declaration or squashed typedef;
            -- omitted types alone do not get one.
            encodeBindingSpec ::
                 Output.UnitPlan l -> [HsAST.Decl l] -> Maybe ByteString
            encodeBindingSpec unitPlan ctypeDecls = do
              (format, parseMeta) <- mSpecInputs
              guard $ not (null ctypeDecls && Map.null unitPlan.bindings.plan.squashedIn)
              pure $ BindingSpec.genBindingSpec
                format
                (fromBaseModuleName unitPlan.bindings.plan.baseModule (Just CType))
                tuFinal.includeGraph
                tuFinal.db
                (specHeaders parseMeta.getMainHeaders)
                (Map.toList unitPlan.bindings.plan.omitted)
                (Map.toList unitPlan.bindings.plan.squashedIn)
                ctypeDecls

            specHeaders :: GetMainHeaders -> GetMainHeaders
            specHeaders getMainHeaders header =
              case headerIncludeArgs includeDirs header of
                name : names -> Right (name NonEmpty.:| names)
                []           -> getMainHeaders header

        unitOutputs <- forM plan $
          processUnit rootDirs doxygen encodeBindingSpec

        let result = LibraryResult {
                units          = unitOutputs
              , modules        = [
                    moduleHeaders includeDirs tuFinal.db
                      unitPlan.bindings.plan.baseModule unitPlan.bindings.plan.decls
                  | unitPlan <- plan
                  , unitPlan.unit /= CallbackUnit
                  ]
              }

        -- The plan decides output path collisions, so it must predict exactly
        -- the files the @hs-bindgen@ run generates. Compare the generated file
        -- paths with the planned ones.
        let plannedPaths = List.sort
              [ file.path | file <- Output.planOutputs plan ]
            generatedPaths = List.sort
              [ gf.file.path | gf <- resultFiles result ]

        when (plannedPaths /= generatedPaths) $
          traceWith tracer $ withCallStack $
            LibraryOutputMismatch plannedPaths generatedPaths

        pure result

    -- | A unit in an import cycle has source peers in the plan. Its types module
    -- imports them with @SOURCE@, and gets a boot file, which the @SOURCE@
    -- imports of its peers read. The binding specification comes from the
    -- unit's types, after the user's category choice.
    --
    -- Each rendered output is paired with its planned 'Output.OutputFile' by
    -- matching origin keys. A planned file whose origin has no content is
    -- dropped; 'generate' detects this through the mismatch check. Content
    -- whose origin has no planned file is silently discarded.
    processUnit ::
         [C.RootDirective C.HashIncludeArg]
      -> Doxygen
      -> (Output.UnitPlan l -> [HsAST.Decl l] -> Maybe ByteString)
         -- ^ Encode the binding specification of a unit, given its types
      -> Output.UnitPlan l
      -> IO LibraryUnitOutput
    processUnit rootDirs doxygen encodeBindingSpec unitPlan = do
      filteredDecls <- getCached unitPlan.bindings.hsDecls
      finalDecls <- getCached unitPlan.bindings.finalDecls
      let
        exportTags = computeExportTags doxygen unitPlan.bindings.plan.decls

        modulesByCategory = documentVendorModule $ translateModuleMultiple
          fns
          mrc
          rootDirs
          unitPlan.bindings.plan.baseModule
          unitPlan.bindings.plan.sourcePeers
          (case unitPlan.unit of
             CallbackUnit -> const []
             _            -> resolveExports exportTags)
          finalDecls

        -- The types module of the vendor declarations explains what they are
        documentVendorModule = case unitPlan.unit of
          VendorUnit ->
            over (lensForCategory CType) (fmap (withModuleDoc vendorModuleDoc))
          _          -> id

        -- The boot file of the types module of a unit in an import cycle,
        -- which the SOURCE imports of its peers read
        typesBoot = do
          guard $ not (Set.null unitPlan.bindings.plan.sourcePeers)
          translateHsBoot <$> view (lensForCategory CType) modulesByCategory

        renderedModules = fmap render <$> modulesByCategory

        -- CType declarations for binding spec generation, after applying
        -- the user's binding category choice.
        ctypeDecls = view (lensForCategory CType) filteredDecls

        -- Build a map from each output origin to its rendered content.
        -- Module files come from the rendered categories. The boot file comes
        -- from the types module, and binding spec files from the encoding.
        contentByOrigin :: Map.Map Output.OutputOrigin FileContent
        contentByOrigin = Map.fromList $ concat $
            Foldable.toList (mapWithCategory_ (categoryContent unitPlan.unit) renderedModules)
            ++ [ [ ( Output.UnitBootFile unitPlan.unit
                   , StringContent (renderHsBoot hsBoot)
                   )
                 ]
               | Just hsBoot <- [typesBoot]
               ]
            ++ [ [ ( Output.BindingSpecFile unitPlan.unit
                   , ByteStringContent bs
                   )
                 ]
               | Just bs <- [encodeBindingSpec unitPlan ctypeDecls]
               ]

        -- Pair each planned output file with its rendered content, keeping
        -- only files whose origin has content.
        pairedFiles :: [GeneratedFile]
        pairedFiles =
          [ GeneratedFile { file = outputFile, content = c }
          | outputFile <- NonEmpty.toList unitPlan.outputs
          , Just c <- [Map.lookup outputFile.origin contentByOrigin]
          ]

      pure LibraryUnitOutput {
             unit  = unitPlan.unit
           , files = pairedFiles
           }

    -- | The rendered content for one binding category of a unit
    categoryContent ::
         Unit Library
      -> Category
      -> Maybe String
      -> [(Output.OutputOrigin, FileContent)]
    categoryContent _    _   Nothing       = []
    categoryContent unit cat (Just source) =
        [(Output.UnitModule unit cat, StringContent source)]
