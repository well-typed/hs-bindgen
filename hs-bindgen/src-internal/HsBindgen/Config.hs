-- | Configuration of @hs-bindgen@.
module HsBindgen.Config (
    Config_(..)
  , UniqueId(..)
  , BaseModuleName(..)
  , BackendConfig(..)
  , FieldNamingStrategy(..)
  , AssertLayout(..)
  , QualifiedStyle(..)
  , ModuleRenderConfig(..)
  , toBindgenConfig
    -- * Template Haskell
  , ConfigTH(..)
  )
where

import HsBindgen.Backend.Category
import HsBindgen.BindingSpec
import HsBindgen.Config.ClangArgs
import HsBindgen.Config.Internal
import HsBindgen.Frontend.Pass.ApplyMacroFallback.IsPass (MacroFallback)
import HsBindgen.Frontend.Pass.Parse.IsPass (EmptyMacros)
import HsBindgen.Frontend.Pass.Select.IsPass
import HsBindgen.Frontend.Predicate
import HsBindgen.Imports
import HsBindgen.TraceMsg
import HsBindgen.Util.Tracer

import Doxygen.Parser (defaultConfig)

{-------------------------------------------------------------------------------
  Common
-------------------------------------------------------------------------------}

-- NOTE: Stable public API.

-- | User-provided configuration shared between client commands and
--   Template-Haskell mode
data Config_ path = Config {
    -- * Boot
    clang       :: ClangArgsConfig path
  , bindingSpec :: BindingSpecConfig

    -- * Frontend
  , selectionPredicate  :: Boolean SelectionPredicate
  , programSlicing      :: ProgramSlicing
  , fieldNamingStrategy :: FieldNamingStrategy
  , emptyMacros         :: EmptyMacros
  , macroFallback       :: MacroFallback

    -- * Backend
  , assertLayout :: AssertLayout
  }
  deriving stock (Eq, Show, Generic)
  deriving stock (Functor, Foldable, Traversable)
  deriving anyclass (Default)

toBindgenConfig ::
     Config_ FilePath
  -> UniqueId
  -> BaseModuleName
  -> ByCategory Choice
  -> BindgenConfig
toBindgenConfig config uniqueId baseModuleName choice =
  BindgenConfig{
      boot = BootConfig {
          clangArgs   = config.clang
        , baseModule  = baseModuleName
        , bindingSpec = config.bindingSpec
        }
    , frontend = FrontendConfig {
          selectionPredicate  = config.selectionPredicate
        , programSlicing      = config.programSlicing
        , fieldNamingStrategy = config.fieldNamingStrategy
        , emptyMacros         = config.emptyMacros
        , macroFallback       = config.macroFallback
        , doxygenConfig       = defaultConfig
        }
    , backend = BackendConfig {
          uniqueId       = uniqueId
        , categoryChoice = choice
        , assertLayout   = config.assertLayout
        }
    }

{-------------------------------------------------------------------------------
  Template Haskell
-------------------------------------------------------------------------------}

-- NOTE: Stable public API.

-- | Configuration specific to Template-Haskell mode
data ConfigTH = ConfigTH {
    -- | Some identifiers (e.g., identifiers of @safe@ and @unsafe@ foreign
    -- imports) are identical, so we have to choose which ones to generate
    -- bindings for.
    --
    -- We can also include all declarations, carefully renaming identifiers to
    -- avoid name clashes.
    --
    -- Default: 'useSafeCategory'.
    categoryChoice :: ByCategory Choice

    -- | Show trace messages of the provided 'Level' or higher.
    --
    -- Default:
    --
    -- >>> def :: Verbosity
    -- Notice
  , verbosity :: Verbosity

    -- | Custom log level settings
    --
    -- For example, use 'EnableMacroWarnings' to warn on macro parse/reparse
    -- errors.
  , customLogLevels :: [CustomLogLevelSetting]
  }
  deriving stock (Generic)

instance Default ConfigTH where
  def = ConfigTH{
        categoryChoice  = useSafeCategory
      , verbosity       = def
      , customLogLevels = []
      }
