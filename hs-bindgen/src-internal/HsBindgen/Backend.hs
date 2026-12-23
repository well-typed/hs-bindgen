-- | Cache translation separately for each planned unit. A file request can
-- check module names and paths before it forces any of these computations.
module HsBindgen.Backend
  ( runBackend
  , BackendArtefact(..)
  , Bindings(..)
  , BackendMsg(..)
  ) where

import HsBindgen.Backend.Category
import HsBindgen.Backend.Category.ApplyChoice
import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Backend.Hs.CallConv
import HsBindgen.Backend.Hs.Translation qualified as Hs
import HsBindgen.Backend.LayoutAssertions
import HsBindgen.Backend.Plan
import HsBindgen.Backend.SHs.AST qualified as SHs
import HsBindgen.Backend.SHs.Simplify qualified as SHs
import HsBindgen.Backend.SHs.Translation qualified as SHs
import HsBindgen.Boot
import HsBindgen.Cache
import HsBindgen.Config.Internal
import HsBindgen.Frontend
import HsBindgen.Frontend.DeclDB (DeclDB)
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Frontend.Pass.FunPtrInstances qualified as FunPtrInstances
import HsBindgen.Frontend.Placement
import HsBindgen.Frontend.TranslationUnit (TranslationUnit (..))
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Macro.Type qualified as Macro
import HsBindgen.Util.Tracer

-- | A binding plan and the results that callers can request for it.
-- File planning reads only the plan. A binding spec needs the filtered
-- Haskell declarations. Rendering modules and Template Haskell also need
-- the simplified declarations and C wrappers.
data Bindings l = Bindings {
      plan       :: BindingPlan l
    , hsDecls    :: Cached (ByCategory_ [Hs.Decl l])
    , finalDecls :: Cached (ByCategory_ ([CWrapper], [SHs.SDecl]))
    }

-- | All binding requests in one run share these caches.
newtype BackendArtefact (m :: Mode) l = BackendArtefact {
      bindings :: Cached (ByUnit m (Bindings l))
    }

-- | Plan the entire run before translating the units independently.
runBackend ::
     forall m l. Macro.HasTypes l
  => Tracer BackendMsg
  -> BackendConfig
  -> BootArtefact l
  -> FrontendArtefact m l
  -> IO (BackendArtefact m l)
runBackend tracer config boot frontend = do
    bindings <- cache "units" $ do
      placement <- frontend.placement
      result    <- frontend.funPtrInstances
      sugars    <- frontend.sugars
      let plans = planBindings boot.baseModule config.categoryChoice
                      placement result.unit result.instances
      liftIO $ forM plans $ \plan -> do
        let allDecls = Hs.generateDeclarations
              config.uniqueId plan.baseModule sugars plan.callbackCategory
              plan.instances plan.decls
        hsDecls <- cache "hsDecls" $
          pure (applyBindingCategoryChoice plan.categoryChoice allDecls)
        finalDecls <- cache "finalDecls" $ do
          macroLang <- boot.macroLang
          decls     <- SHs.simplifySHs
                     . SHs.translateDecls macroLang plan.baseModule
                   <$> hsDecls
          wrappers  <- liftIO $ getLayoutAssertions result.unit.db plan
          pure $ over (lensForCategory CType) (first (wrappers ++)) decls
        pure Bindings{plan = plan, hsDecls = hsDecls, finalDecls = finalDecls}
    pure BackendArtefact{bindings = bindings}
  where
    cache :: String -> Cached a -> IO (Cached a)
    cache = cacheWith (contramap BackendCache tracer) . Just

    -- None without the types: the assertions are about their instances.
    getLayoutAssertions :: DeclDB l Final -> BindingPlan l -> IO [CWrapper]
    getLayoutAssertions db plan =
        case (config.assertLayout, plan.categoryChoice.cType) of
          (DoNotAssertLayout, _)              -> pure []
          (AssertLayout, ExcludeCategory)     -> pure []
          (AssertLayout, IncludeTypeCategory) -> do
            let layout = layoutAssertions db plan.decls
            forM_ layout.skipped $
              traceWith tracer . withCallStack . BackendSkippedAssertions
            pure layout.assertions

{-------------------------------------------------------------------------------
  Trace
-------------------------------------------------------------------------------}

data BackendMsg =
    BackendCache CacheMsg
  | BackendSkippedAssertions (C.WithLocationInfo SkippedAssertions)
  deriving stock    (Show, Generic)
  deriving anyclass (PrettyForTrace, IsTrace SafeLevel)
