-- | @hs-bindgen-cli internal frontend@ command
--
-- Intended for qualified import.
--
-- > import HsBindgen.Cli.Internal.Frontend qualified as Frontend
module HsBindgen.Cli.Internal.Frontend (
    -- * CLI help
    info
    -- * Options
  , Opts(..)
  , parseOpts
    -- * Execution
  , exec
  ) where

import Data.List (intercalate)
import Options.Applicative hiding (info)

import HsBindgen
import HsBindgen.App
import HsBindgen.Artefact
import HsBindgen.ArtefactM
import HsBindgen.Config
import HsBindgen.Config.Internal
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Macro

{-------------------------------------------------------------------------------
  Existential wrapper
-------------------------------------------------------------------------------}

-- | Existential wrapper pairing 'FrontendPass' with a 'Show' constraint.
data SomeFrontendPass where
  SomeFrontendPass :: Show result => FrontendPass CExpr result -> SomeFrontendPass

-- | Parse a frontend pass name (inverse of 'frontendPassName').
--
-- Returns 'Left' with an error message listing valid names on failure.
parseFrontendPassName :: String -> Either String SomeFrontendPass
parseFrontendPassName s = case lookup s knownPasses of
    Just d  -> Right d
    Nothing -> Left $
      "unknown pass " ++ show s ++ "; valid passes: "
        ++ intercalate ", " (map fst knownPasses)
  where
    knownPasses :: [(String, SomeFrontendPass)]
    knownPasses = [
          mk ParsePass
        , mk SimplifyASTPass
        , mk FillUnnamedIdsPass
        , mk EnrichCommentsPass
        , mk ConstructTranslationUnitPass
        , mk TypecheckMacrosPass
        , mk ApplyMacroFallbackPass
        , mk ReparseMacroExpansionsPass
        , mk ResolveBindingSpecsPass
        , mk MangleNamesPass
        , mk TranslateTypesPass
        , mk ResolveInstancesPass
        , mk SelectPass
        , mk FinalPass
        ]

    mk :: Show result => FrontendPass CExpr result -> (String, SomeFrontendPass)
    mk d = (frontendPassName d, SomeFrontendPass d)

-- Ensure that we handle all 'FrontendPass' constructors.
frontendPassName :: FrontendPass CExpr result -> String
frontendPassName = \case
  ParsePass                    -> "parse"
  SimplifyASTPass              -> "simplify-ast"
  FillUnnamedIdsPass           -> "fill-unnamed-ids"
  EnrichCommentsPass           -> "enrich-comments"
  ConstructTranslationUnitPass -> "construct-translation-unit"
  TypecheckMacrosPass          -> "typecheck-macros"
  ApplyMacroFallbackPass       -> "apply-macro-fallback"
  ReparseMacroExpansionsPass   -> "reparse-macro-expansions"
  ResolveBindingSpecsPass      -> "resolve-binding-specs"
  MangleNamesPass              -> "mangle-names"
  TranslateTypesPass           -> "translate-types"
  ResolveInstancesPass         -> "resolve-instances"
  SelectPass                   -> "select"
  FinalPass                    -> "final"

{-------------------------------------------------------------------------------
  CLI help
-------------------------------------------------------------------------------}

info :: InfoMod a
info = progDesc "Dump the result of a frontend pass"

{-------------------------------------------------------------------------------
  Options
-------------------------------------------------------------------------------}

data Opts = Opts {
      dump           :: SomeFrontendPass
    , config         :: Config
    , uniqueId       :: UniqueId
    , baseModuleName :: BaseModuleName
    , dirPolicy      :: DirPolicy
    , inputs         :: [C.UncheckedRootDirective]
    , filePolicy     :: FilePolicy
    }

parseOpts :: Parser Opts
parseOpts =
    Opts
      <$> parseDump
      <*> parseConfig
      <*> parseUniqueId
      <*> parseBaseModuleName
      <*> parseDirPolicy
      <*> parseInputs
      <*> parseFilePolicy

parseDump :: Parser SomeFrontendPass
parseDump = option (eitherReader parseFrontendPassName) $ mconcat [
      long "pass"
    , value (SomeFrontendPass TranslateTypesPass)
    , showDefaultWith (\(SomeFrontendPass d) -> frontendPassName d)
    , help "Frontend pass to dump"
    , metavar "PASS"
    ]

{-------------------------------------------------------------------------------
  Execution
-------------------------------------------------------------------------------}

exec :: GlobalOpts -> Opts -> IO ()
exec global opts = do
    case opts.dump of
      SomeFrontendPass pass ->
        hsBindgen
          global.unsafe
          global.safe
          bindgenConfig
          SingleHeaderMode
          RealRun
          opts.inputs
          (artefact pass)
  where
    artefact :: Show result => FrontendPass CExpr result -> Artefact Single CExpr ()
    artefact pass = do
        result <- FrontendPassA pass
        Lift $ delay . WriteToStdOut . StringContent $ show result

    bindgenConfig :: BindgenConfig
    bindgenConfig =
        toBindgenConfig
          opts.config
          opts.uniqueId
          opts.baseModuleName
          def
