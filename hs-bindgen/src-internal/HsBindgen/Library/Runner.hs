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
  , LibraryMsg(..)
  ) where

import Control.Monad (forM, guard, unless, when)
import Data.ByteString (ByteString)
import Data.Foldable (forM_)
import Data.Foldable qualified as Foldable
import Data.List qualified as List
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe (maybeToList)
import Data.Set qualified as Set
import Optics.Core (over, view)
import System.Directory (canonicalizePath)
import Text.SimplePrettyPrint (hsep, nest, string, text, vcat, ($$))

import Clang.Paths (RealPath, getRealPath)

import HsBindgen.ArtefactM (FileContent (..))
import HsBindgen.Backend.Category (Category (..), TermCategory (..),
                                   lensForCategory, mapWithCategory_)
import HsBindgen.Backend.Category.ApplyChoice (applyBindingCategoryChoice)
import HsBindgen.Backend.Hs.AST qualified as HsAST
import HsBindgen.Backend.Hs.Haddock.Documentation qualified as HsDoc
import HsBindgen.Backend.Hs.Translation qualified as Hs
import HsBindgen.Backend.Hs.Translation.ToFromFunPtr qualified as ToFromFunPtr
import HsBindgen.Backend.HsBoot.Translation (translateHsBoot)
import HsBindgen.Backend.HsModule.Render (render, renderHsBoot)
import HsBindgen.Backend.HsModule.Translation (translateModuleMultiple,
                                               withModuleDoc)
import HsBindgen.Backend.HsModule.Translation.Doxygen (computeExportTags,
                                                       resolveExports)
import HsBindgen.Backend.SHs.Simplify (simplifySHs)
import HsBindgen.Backend.SHs.Translation qualified as SHs
import HsBindgen.BindingSpec.Gen qualified as BindingSpec
import HsBindgen.BindingSpec.Private.Common (Format)
import HsBindgen.Boot (BootArtefact (..))
import HsBindgen.Cache (getCached)
import HsBindgen.Config.ClangArgs (ClangArgsConfig (..))
import HsBindgen.Config.Internal (BackendConfig (..), BindgenConfig (..),
                                  BootConfig (..), FrontendConfig (..))
import HsBindgen.Config.Prelims (BaseModuleName, ModuleRenderConfig,
                                 baseModuleNameToString, fromBaseModuleName)
import HsBindgen.DryRun (ModuleHeaders, headerIncludeArgs, moduleHeaders)
import HsBindgen.Frontend (FrontendArtefact (..), FrontendMsg (..),
                           ParseInfo (..))
import HsBindgen.Frontend.Analysis.IncludeGraph qualified as IncludeGraph
import HsBindgen.Frontend.DeclDB
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Frontend.Pass.FunPtrInstances qualified as FunPtrInstances
import HsBindgen.Frontend.Pass.MangleNames (mangleNames)
import HsBindgen.Frontend.Pass.ResolveInstances (resolveInstances)
import HsBindgen.Frontend.Pass.Select (selectDecls)
import HsBindgen.Frontend.Pass.Select.IsPass (SelectConfig (..))
import HsBindgen.Frontend.Pass.TranslateTypes (translateTypes)
import HsBindgen.Frontend.Pass.TranslateTypes.SugarInfo (SugarInfos)
import HsBindgen.Frontend.ProcessIncludes (GetMainHeaders)
import HsBindgen.Frontend.SortMsgs (sortMsgs)
import HsBindgen.Frontend.TranslationUnit (TranslationUnit (..))
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.FunPtrInstance (FunPtrInstance)
import HsBindgen.IR.Translation (DeclIdPair (..))
import HsBindgen.Library qualified as Library
import HsBindgen.Macro.Interface qualified as Macro
import HsBindgen.Macro.Type qualified as Macro
import HsBindgen.Util.Tracer

import Doxygen.Parser (Doxygen)

{-------------------------------------------------------------------------------
  Trace messages
-------------------------------------------------------------------------------}

-- | Trace messages emitted by the library runner.
data LibraryMsg =
    -- | A library header whose unit writes no file: the selection kept none of
    -- its declarations, or they only have bindings in categories the user
    -- excluded. Carries the base module of the unit.
    LibraryEmptyUnit BaseModuleName RealPath
    -- | Some types modules form an import cycle, so they get boot files.
    -- Emitted once per @hs-bindgen@ run in library mode.
  | LibraryAutoBootFiles
    -- | The vendor module holds this many declarations (see
    -- "HsBindgen.Library"). Emitted once per @hs-bindgen@ run in library
    -- mode, when the module is written. Carries the base module of the vendor
    -- unit.
  | LibraryVendorModule BaseModuleName Int
    -- | The declarations of the vendor module, at a lower level than
    -- 'LibraryVendorModule', since there can be hundreds of them
  | LibraryVendorDecls BaseModuleName (NonEmpty C.DeclId)
    -- | The files the @hs-bindgen@ run writes differ from the files the plan
    -- predicted.
    -- Carries the planned paths and the written paths. This is a bug in
    -- @hs-bindgen@: the plan decides output path collisions, so it must predict
    -- the files that are written.
  | LibraryOutputMismatch [FilePath] [FilePath]
  deriving stock (Show)

instance PrettyForTrace LibraryMsg where
  prettyForTrace = \case
    LibraryEmptyUnit base path -> hsep [
        "Library module"
      , string (baseModuleNameToString base)
      , "for header"
      , string (getRealPath path)
      , "has no declarations after filtering"
      ]
    LibraryAutoBootFiles -> hsep [
        "Some types modules form an import cycle."
      , "Generating boot files for them automatically"
      ]
    LibraryVendorModule base count -> hsep [
        "Library module"
      , string (baseModuleNameToString base)
      , "holds"
      , string (show count)
      , if count == 1 then "declaration" else "declarations"
      , "from outside the --library directories"
      ]
    LibraryVendorDecls base declIds ->
      hsep [
          "Library module"
        , string (baseModuleNameToString base)
        , "holds:"
        ]
      $$ nest 2 (vcat (map (text . C.renderDeclId) (NonEmpty.toList declIds)))
    LibraryOutputMismatch planned written ->
      "The files written differ from the library plan"
      $$ nest 2 (vcat [
          title $$ nest 2 (vcat (map string paths))
        | (title, paths) <- [
              ("planned, not written:", planned List.\\ written)
            , ("written, not planned:", written List.\\ planned)
            ]
        , not (null paths)
        ])

instance IsTrace Level LibraryMsg where
  getDefaultLogLevel = \case
    LibraryEmptyUnit{}              -> Notice
    LibraryAutoBootFiles            -> Info
    LibraryVendorModule{}           -> Notice
    LibraryVendorDecls{}            -> Info
    LibraryOutputMismatch{}         -> Bug
  getSource = const HsBindgen
  getTraceId = const "library"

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
      -- | The global callback module, paired with its planned output file
    , globalCallback :: Maybe GeneratedFile
    }

-- | The generated files of one unit (see "HsBindgen.Library")
data LibraryUnitOutput = LibraryUnitOutput {
      unit  :: Library.Unit
      -- | Each planned output file paired with its rendered content
    , files :: [GeneratedFile]
    }

-- | A planned output file paired with its rendered content
data GeneratedFile = GeneratedFile {
      file    :: Library.OutputFile
    , content :: FileContent
    }

-- | Every generated file in a library result: the files of each unit, then the
-- global callback module
resultFiles :: LibraryResult -> [GeneratedFile]
resultFiles result =
    concatMap (.files) result.units
    ++ maybeToList result.globalCallback

{-------------------------------------------------------------------------------
  Runner
-------------------------------------------------------------------------------}

-- | Run the full library-mode pipeline.
--
-- The caller is responsible for running @runFrontend@ and @runBoot@ and
-- passing their results here. The runner forces the @resolveBindingSpecs@
-- result from the frontend artefact, then takes over from @mangleNames@
-- through the backend.
--
-- The caller passes the same library directories to @runFrontend@ and here.
-- The frontend builds the @FromLibraryHeaders@ check from them. The selection,
-- the macro fallback and the choice of headers for Doxygen all use that check.
-- The runner places declarations by its own copy of the directories. If the
-- two copies differed, @FromLibraryHeaders@ would disagree with the placement.
runLibrary ::
     forall l. Macro.HasTypes l
  => Tracer LibraryMsg
  -> Tracer FrontendMsg
  -> BindgenConfig
  -> BootArtefact l
  -> FrontendArtefact l
  -> ModuleRenderConfig
  -> [FilePath]
  -> Maybe Format
  -> IO (Either Library.PlanError LibraryResult)
runLibrary
  tracer
  tracerFrontend
  config
  boot
  frontend
  mrc
  libraryDirs
  mBindingSpecFormat
  = do
    canonicalLibraryDirs <- mapM canonicalizePath libraryDirs
    canonicalIncludeDirs <-
      mapM canonicalizePath config.boot.clangArgs.extraIncludeDirs

    tuResolveBindingSpecs <- getCached frontend.resolveBindingSpecs

    -- The include order sorts trace messages so that their order matches the
    -- order runFrontend uses. Without it, traces from the runner appear in
    -- processing order, which can differ from include order.
    parseMeta <- getCached frontend.parseMeta
    let includeOrder = IncludeGraph.toIncludeOrder parseMeta.includeGraph

        -- Sorted trace emission, matching runFrontend's traceSorted.
        traceSorted ::
             Tracer (C.WithLocationInfo msg)
          -> [WithCallStack (C.WithLocationInfo msg)]
          -> IO ()
        traceSorted tracer' msgs = do
          let (bugMsgs, sorted) = sortMsgs includeOrder msgs
          forM_ bugMsgs $ traceWith (contramap FrontendSortMsgs tracerFrontend)
          forM_ sorted  $ traceWith tracer'

    case Library.placeDecls canonicalLibraryDirs baseModule (DeclDB.active AnyOrder tuResolveBindingSpecs.db) of
      Left err        -> pure (Left err)
      Right placement -> do
        -- mangleNames with the placement.
        --
        -- The TU still contains every vendor declaration, also those that the
        -- selection drops later. For name mangling they all share the base
        -- module of the vendor unit.
        --
        -- Two units with the same base module do share it here, so their
        -- names can still clash (known limitation, see 'Library.Placement').
        let (tuMangleNames, mangleMsgs) =
              mangleNames
                (Library.lookupBaseModule placement)
                fns
                tuResolveBindingSpecs

        traceSorted (contramap FrontendMangleNames tracerFrontend) mangleMsgs

        -- translateTypes, resolveInstances, selectDecls on the mangled TU.
        --
        -- Selection uses the same header predicates as single-header mode:
        -- the CLI headers are the main headers, and isLibraryHeader checks
        -- whether a header is under a --library directory. The user opts
        -- into whole-library selection with --select-from-library-headers.
        macroLang <- getCached boot.macroLang
        headerPreds <- getCached frontend.headerPredicates
        let (tuTranslateTypes, sugars) = translateTypes macroLang tuMangleNames
            tuResolveInstances = resolveInstances sugars tuTranslateTypes

            selectCfg = SelectConfig {
                programSlicing     = config.frontend.programSlicing
              , selectionPredicate = config.frontend.selectionPredicate
              }
            -- Selection and placement are independent: the header predicates
            -- and selectionPredicate control which declarations are roots for
            -- program slicing, while the placement covers all library
            -- headers. If a user excludes header H via selectionPredicate,
            -- H's declarations can still be pulled in as transitive
            -- dependencies of another library header's roots, and they land
            -- in H's unit. Every vendor declaration that the selection keeps
            -- lands in the vendor module, as in single-header mode, which
            -- generates whatever the selection keeps.
            (tuSelect, selectMsgs) =
              selectDecls headerPreds selectCfg tuResolveInstances

        traceSorted (contramap FrontendSelect tracerFrontend) selectMsgs

        -- The ToFunPtr and FromFunPtr instances of the whole library. The plan
        -- decides the module of each.
        let (funPtrResult, funPtrMsgs) = FunPtrInstances.funPtrInstances sugars tuSelect
            tuFinal = funPtrResult.unit
            insts   = funPtrResult.instances

        traceSorted (contramap FrontendFunPtrInstances tracerFrontend) funPtrMsgs

        let planConfig = Library.PlanConfig {
                baseModule        = baseModule
              , categoryChoice    = config.backend.categoryChoice
              , bindingSpecFormat = mBindingSpecFormat
              }

        -- Planning rejects name and path collisions before the backend runs,
        -- so a rejected @hs-bindgen@ run writes nothing.
        case Library.planLibrary planConfig placement tuFinal insts of
          Left err   -> pure (Left err)
          Right plan ->
            Right <$>
              generate canonicalIncludeDirs placement tuFinal sugars insts plan
  where
    fns = config.frontend.fieldNamingStrategy

    -- The base module of the @hs-bindgen@ run, @--module@
    baseModule :: BaseModuleName
    baseModule = boot.baseModule

    -- | Run the backend on the plan.
    generate ::
         [FilePath]
         -- ^ Include directories of the @hs-bindgen@ run (canonicalized)
      -> Library.Placement
      -> TranslationUnit l Final
      -> SugarInfos
      -> [FunPtrInstance] -- ^ In output order
      -> Library.Plan l
      -> IO LibraryResult
    generate includeDirs placement tuFinal sugars insts plan = do
        -- Inform the user when cycles are present and boot files will be
        -- generated for the affected modules.
        unless (all (Set.null . (.sourcePeers)) plan.units) $
          traceWith tracer $ withCallStack LibraryAutoBootFiles

        -- Report what the vendor module holds: the count at the default
        -- verbosity, the declarations at a lower level.
        sequence_
          [ do traceWith tracer $ withCallStack $
                 LibraryVendorModule unitPlan.baseModule (length decls)
               traceWith tracer $ withCallStack $
                 LibraryVendorDecls unitPlan.baseModule (fmap (.id.cName) decls)
          | unitPlan@Library.UnitPlan{unit = Library.VendorUnit} <- plan.units
          , Just decls <- [NonEmpty.nonEmpty unitPlan.decls]
          ]

        -- Trace the headers whose units write nothing.
        let plannedUnits = Set.fromList (map (.unit) plan.units)
        sequence_
          [ traceWith tracer $ withCallStack $ LibraryEmptyUnit base header
          | unit@(Library.LibraryUnit header base)
              <- Set.toList (Library.placedUnits placement)
          , not (Set.member unit plannedUnits)
          ]

        macroLang <- getCached boot.macroLang
        rootDirs  <- getCached boot.rootDirectives
        doxygen   <- getCached frontend.doxygen

        -- The format and the parse metadata, when the @hs-bindgen@ run writes
        -- binding specifications
        mSpecInputs <- forM mBindingSpecFormat $ \format -> do
          parseMeta <- getCached frontend.parseMeta
          pure (format, parseMeta)

        -- The instance map covers every active declaration, and so the
        -- declarations of every unit.
        let activeDecls =
              DeclDB.active
                (DeclDB.outputOrder tuFinal.includeGraph)
                tuFinal.db

            -- TODO <https://github.com/well-typed/hs-bindgen/issues/1447>
            -- An instance resolution pass in the frontend would record the
            -- instances on the C declarations, so this extra translation would
            -- go away.
            (_allDecls, fullInstanceMap) =
              Hs.generateDeclarations
                config.backend.uniqueId
                baseModule
                sugars
                Set.empty
                mempty
                insts
                activeDecls

            -- Encode the binding specification of a unit. A unit gets one if
            -- it has at least one CType declaration or squashed typedef;
            -- omitted types alone do not get one.
            encodeBindingSpec ::
                 Library.UnitPlan l -> [HsAST.Decl l] -> Maybe ByteString
            encodeBindingSpec unitPlan ctypeDecls = do
              (format, parseMeta) <- mSpecInputs
              guard $ not (null ctypeDecls && Map.null unitPlan.squashedIn)
              pure $ BindingSpec.genBindingSpec
                format
                (fromBaseModuleName unitPlan.baseModule (Just CType))
                tuFinal.includeGraph
                tuFinal.db
                (specHeaders parseMeta.getMainHeaders)
                (Map.toList unitPlan.omitted)
                (Map.toList unitPlan.squashedIn)
                ctypeDecls

            specHeaders :: GetMainHeaders -> GetMainHeaders
            specHeaders getMainHeaders header =
              case headerIncludeArgs includeDirs header of
                name : names -> Right (name NonEmpty.:| names)
                []           -> getMainHeaders header

            unitOutputs =
              [ processUnit
                  macroLang rootDirs doxygen sugars fullInstanceMap
                            encodeBindingSpec unitPlan
              | unitPlan <- plan.units
              ]

        -- Render the global callback module when the plan has one. This module
        -- collects ToFunPtr/FromFunPtr instances for raw function-pointer
        -- types that would otherwise be duplicated across per-header callback
        -- sub-modules.
        let globalCallbackFile :: Maybe GeneratedFile
            globalCallbackFile = do
              (_callbackModName, callbackInsts) <- plan.globalCallback
              outputFile <- Library.globalCallbackOutput plan
              let -- Put the callback declarations in the CCallback slot
                  -- so they land in a Callback sub-module.
                  globalCallbackDecls =
                    over (lensForCategory (CTerm CCallback))
                         (++ concatMap (ToFromFunPtr.forInstance baseModule)
                               (NonEmpty.toList callbackInsts))
                         mempty

                  globalSHsDecls = SHs.translateDecls
                    macroLang baseModule globalCallbackDecls
                  globalFinalDecls = simplifySHs globalSHsDecls

                  globalModules = translateModuleMultiple
                    fns mrc rootDirs baseModule
                    Set.empty -- no source peers
                    (const []) -- no export tags
                    globalFinalDecls

              case view (lensForCategory (CTerm CCallback)) globalModules of
                Just m  -> Just GeneratedFile {
                    file    = outputFile
                  , content = StringContent (render m)
                  }
                Nothing -> Nothing

            result = LibraryResult {
                units          = unitOutputs
              , modules        = [
                    moduleHeaders includeDirs tuFinal.db
                      unitPlan.baseModule unitPlan.decls
                  | unitPlan <- plan.units
                  ]
              , globalCallback = globalCallbackFile
              }

        -- The plan decides output path collisions, so it must predict exactly
        -- the files the @hs-bindgen@ run generates. Compare the generated file
        -- paths with the planned ones.
        let plannedPaths = List.sort
              [ file.path | file <- Library.planOutputs plan ]
            generatedPaths = List.sort
              [ gf.file.path | gf <- resultFiles result ]

        when (plannedPaths /= generatedPaths) $
          traceWith tracer $ withCallStack $
            LibraryOutputMismatch plannedPaths generatedPaths

        pure result

    -- | Run the backend pipeline for a single unit.
    --
    -- A unit in an import cycle has source peers in the plan. Its types module
    -- imports them with @SOURCE@, and gets a boot file, which the @SOURCE@
    -- imports of its peers read. The binding specification comes from the
    -- unit's types, after the user's category choice.
    --
    -- Each rendered output is paired with its planned 'Library.OutputFile' by
    -- matching origin keys. A planned file whose origin has no content is
    -- dropped; 'generate' detects this through the mismatch check. Content
    -- whose origin has no planned file is silently discarded.
    processUnit ::
         Macro.Lang l
      -> [C.RootDirective C.HashIncludeArg]
      -> Doxygen
      -> SugarInfos
      -> Hs.InstanceMap
      -> (Library.UnitPlan l -> [HsAST.Decl l] -> Maybe ByteString)
         -- ^ Encode the binding specification of a unit, given its types
      -> Library.UnitPlan l
      -> LibraryUnitOutput
    processUnit
      macroLang rootDirs doxygen sugars instanceMap encodeBindingSpec unitPlan =
      let
        -- The instance map this backend run returns is discarded: 'generate'
        -- already built the map for all active declarations and passes it in.
        (hsDecls, _) =
          Hs.generateDeclarations
            config.backend.uniqueId
            unitPlan.baseModule
            sugars
            unitPlan.sourcePeers
            instanceMap
            unitPlan.instances
            unitPlan.decls

        filteredDecls =
          applyBindingCategoryChoice config.backend.categoryChoice hsDecls

        sHsDecls   = SHs.translateDecls
          macroLang unitPlan.baseModule filteredDecls
        finalDecls = simplifySHs sHsDecls

        exportTags = computeExportTags doxygen unitPlan.decls

        modulesByCategory = documentVendorModule $ translateModuleMultiple
          fns
          mrc
          rootDirs
          unitPlan.baseModule
          unitPlan.sourcePeers
          (resolveExports exportTags)
          finalDecls

        -- The types module of the vendor declarations explains what they are
        documentVendorModule = case unitPlan.unit of
          Library.LibraryUnit _ _ -> id
          Library.VendorUnit      ->
            over (lensForCategory CType) (fmap (withModuleDoc vendorModuleDoc))

        -- The boot file of the types module of a unit in an import cycle,
        -- which the SOURCE imports of its peers read
        typesBoot = do
          guard $ not (Set.null unitPlan.sourcePeers)
          translateHsBoot <$> view (lensForCategory CType) modulesByCategory

        renderedModules = fmap render <$> modulesByCategory

        -- CType declarations for binding spec generation, after applying
        -- the user's binding category choice.
        ctypeDecls = view (lensForCategory CType) filteredDecls

        -- Build a map from each output origin to its rendered content.
        -- Module files come from the rendered categories. The boot file comes
        -- from the types module, and binding spec files from the encoding.
        contentByOrigin :: Map.Map Library.OutputOrigin FileContent
        contentByOrigin = Map.fromList $ concat $
            Foldable.toList (mapWithCategory_ (categoryContent unitPlan.unit) renderedModules)
            ++ [ [ ( Library.UnitBootFile unitPlan.unit
                   , StringContent (renderHsBoot hsBoot)
                   )
                 ]
               | Just hsBoot <- [typesBoot]
               ]
            ++ [ [ ( Library.BindingSpecFile unitPlan.unit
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

      in LibraryUnitOutput {
             unit  = unitPlan.unit
           , files = pairedFiles
           }

    -- | The rendered content for one binding category of a unit
    categoryContent ::
         Library.Unit
      -> Category
      -> Maybe String
      -> [(Library.OutputOrigin, FileContent)]
    categoryContent _    _   Nothing       = []
    categoryContent unit cat (Just source) =
        [(Library.UnitModule unit cat, StringContent source)]

-- | The Haddock of the vendor module (see "HsBindgen.Library")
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
