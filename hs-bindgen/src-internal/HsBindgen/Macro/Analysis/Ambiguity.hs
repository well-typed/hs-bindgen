-- | Ambiguity analysis for macro (un)definitions
--
-- Intended for qualified import:
--
-- > import HsBindgen.Macro.Analysis.Ambiguity as Ambiguity
module HsBindgen.Macro.Analysis.Ambiguity (
    -- * Parse
    ParseResult (..)
  , Error (..)
  , isFailure
  , liftDefinition
  , liftInvocation
  , parseDefinition
  , parseUndefinition
  , parseInvocation
    -- * Analysis
  , Analysis
  , analyse
  , redefinition
  , ambiguity
  , ambiguous
    -- * Unique expansion
  , isExpansionUnique
  ) where

import Control.Monad.Except (MonadError (throwError))
import Data.Digraph (Digraph)
import Data.Digraph qualified as Digraph
import Data.Either (partitionEithers, rights)
import Data.Foldable qualified as Foldable
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)
import Text.Parsec (eof)

import Clang.HighLevel.Types (SourcePath, Token, TokenSpelling)

import HsBindgen.Runtime.Macro qualified as Runtime.Macro

import HsBindgen.Frontend.Pass.Parse.Monad.Decl (MacroUndefinition (..))
import HsBindgen.Macro.Analysis.Ambiguity.Parse qualified as P
import HsBindgen.Macro.Analysis.Ambiguity.Types
import HsBindgen.Macro.Error (MacroParseError)
import HsBindgen.Macro.Parse (isIdentifierOrKeyword, runParser, spelling)
import HsBindgen.Macro.Syntax (MacroDefinition (macro, name),
                               MacroInvocation (name, tokens))

{-------------------------------------------------------------------------------
  Parse
-------------------------------------------------------------------------------}

data ParseResult a = ParseResult {
    macroName :: Name
  , result    :: Either Error a
  }

isFailure :: ParseResult a -> Maybe Text
isFailure pres =
    either (const (Just pres.macroName.unwrap)) (const Nothing) pres.result

liftDefinition :: Definition -> ParseResult Definition
liftDefinition def = ParseResult def.name (Right def)

liftInvocation :: Invocation -> ParseResult Invocation
liftInvocation inv = ParseResult inv.name (Right inv)

data Error =
    ParseError MacroParseError
  | NameMismatch Text Text
  deriving stock (Eq, Show)

-- | Project the raw macro onto its spelling and the names it depends on
--
-- Reading the definition into a raw macro already happened during parsing; see
-- 'HsBindgen.Macro.Syntax.readRawMacro'.
--
-- We keep checking the name against the one @libclang@ reported for the cursor:
-- reading does not subsume that comparison.
parseDefinition :: MacroDefinition -> ParseResult Definition
parseDefinition def =
    ParseResult (Name def.name) $
    case def.macro of
      Left e -> throwError $ ParseError e
      Right m
        | def.name == def'.name.unwrap
        -> pure def'
        | otherwise
        -> throwError $ NameMismatch def.name def'.name.unwrap
        where
          def' = definition m

parseUndefinition :: MacroUndefinition loc -> Undefinition
parseUndefinition undef = Undefinition { name = Name undef.name }

-- | Reduce a macro definition to its spelling and the names it depends on
--
-- The dependencies cannot be recovered from the spelling: which tokens are
-- names depends on each token's kind.
--
-- Everything in the body that is not a name is dropped, as is every name that
-- is a parameter of this macro. A keyword that is not a local parameter is a
-- normal name: @#define B bool@ refers to @bool@ whether or not the C standard
-- in force makes @bool@ a keyword, and a reference we fail to harvest is an
-- ambiguity we fail to see.
--
-- @__VA_ARGS__@ and @__VA_OPT__@ are reserved identifiers only in variadic
-- macro definitions. We treat them as parameters there, to emphasise that their
-- expansion relies on the parameters. In the GNU named-variadic form the name
-- that stands for the trailing arguments is a parameter like any other.
definition :: Runtime.Macro.Raw (Token SourcePath TokenSpelling) -> Definition
definition m = Definition{
      name    = toName m.name
    , deps    = Set.fromList
        [ n
        | t <- m.body
        , isIdentifierOrKeyword t
        , let n = toName t
        , not (isParam n)
        ]
    , spelled = fmap spelling m
    }
  where
    toName :: Token SourcePath TokenSpelling -> Name
    toName = Name . spelling

    isParam :: Name -> Bool
    isParam n = case m.params of
        Runtime.Macro.NoParams              -> False
        Runtime.Macro.Params names variadic ->
          n `elem` map toName names || isVariadicParam n variadic

    isVariadicParam :: Name -> Runtime.Macro.Variadic (Token SourcePath TokenSpelling) -> Bool
    isVariadicParam n = \case
        Runtime.Macro.NotVariadic                -> False
        Runtime.Macro.NamedEllipsis ellipsisName -> n == toName ellipsisName
        Runtime.Macro.Ellipsis                   ->
          n `elem` ["__VA_ARGS__", "__VA_OPT__"]

parseInvocation :: MacroInvocation -> ParseResult Invocation
parseInvocation inv =
    ParseResult (Name inv.name) $
    case runParser (P.parseInvocation <* eof) inv.tokens of
      Left e -> throwError $ ParseError e
      Right inv'
        | inv.name == inv'.name.unwrap
        -> pure inv'
        | otherwise
        -> throwError $ NameMismatch inv.name inv'.name.unwrap

{-------------------------------------------------------------------------------
  Analysis
-------------------------------------------------------------------------------}

-- | Result of the ambiguity analysis of all macro (un)definitions
--
-- A macro is /ambiguous/ iff its expansion depends on where it is invoked. The
-- analysis starts from the /seed/: the macros that are ambiguous on their own.
-- This can happen because a macro...
--
-- * has multiple definitions and they are not all identical (see
--   'Redefinition').
-- * could not be parsed (which should never happen and is a bug. reported to
--   the user), so that we cannot see what it depends on.
-- * is undefined at some point using an @#undef@.
--
-- Every macro that (transitively) depends on a macro in the seed is ambiguous
-- too, since the tokens of a replacement list are rescanned at the invocation
-- site. For example,
--
-- @
-- #define A Foo
-- #define B A
-- #define A Bar
-- #define B A
-- @
--
-- The two definitions of @B@ are identical, but an invocation of @B@ expands to
-- @Foo@ above line 3 and to @Bar@ below it. @A@ is in the seed; @B@ is not, but
-- inherits @A@'s ambiguity. @B@ is ambiguous even without its second
-- definition.
--
-- Ambiguity decides whether an invocation may be pre-expanded (see
-- 'isExpansionUnique') and whether a macro that is defined (and/or undefined)
-- more than once is a conflict (see 'redefinition'). In the example, both @A@
-- and @B@ conflict: the definitions of @B@ are identical, but no single binding
-- for @B@ is right for all its invocations.
--
-- The exact check would expand both definitions recursively and compare the
-- results. We cannot drive the Clang preprocessor for that, so we approximate:
-- a macro is unambiguous only if none of its dependencies is ambiguous.
--
-- The approximation also ignores where definitions are: a macro whose only
-- definition follows an invocation counts as unambiguous, although the
-- invocation expands differently at the end of the translation unit. The
-- resulting mismatches are caught later: the reparsed declaration is checked
-- against Clang's AST (see
-- "HsBindgen.Frontend.Pass.ReparseMacroExpansions.Zip"), and a name that is
-- both a macro and another declaration is a conflict.
--
-- A replacement list consisting of literals only needs no special treatment:
-- it depends on nothing, so it is ambiguous only if it is in the seed.
newtype Analysis = Analysis {
      ambiguous :: Set Name
    }

analyse :: [ParseResult Definition] -> [Undefinition] -> Analysis
analyse defs undefs = Analysis{
      ambiguous = seed <> Digraph.reaches seed graph
    }
  where
    undefs' = Set.fromList (map (.name) undefs)

    byName :: Map Name [Either Error Definition]
    byName = Map.fromListWith (++) [ (d.macroName, [d.result]) | d <- defs ]

    seed :: Set Name
    seed = Set.unions [
          Map.keysSet $ Map.filter (not . identical) byName
        , undefs'
        ]

    graph :: DependentsGraph
    graph = mkDependentsGraph $ rights $ map (.result) defs

-- | Are all definitions of a macro identical?
--
-- We compare the raw macros: name, parameter list and replacement list, token
-- by token by spelling. The token spellings of the whole definitions would not
-- do: @#define F(x) x@ and @#define F (x) x@ have the same token spellings, but
-- only the first is function-like.
--
-- We ignore white space within the replacement list, which C does not (C23
-- 6.10.5p1): @1-1@ and @1 - 1@ differ, and stringification can observe the
-- difference. Clang only warns about such a redefinition; we treat it as
-- benign.
identical :: [Either Error Definition] -> Bool
identical results = case partitionEithers results of
    ([], d : ds) -> all (\d' -> d'.spelled == d.spelled) ds
    _otherwise   -> False

-- | Is the redefinition of a macro benign?
--
-- Only meaningful for macros that are defined more than once.
redefinition :: Analysis -> Name -> Redefinition
redefinition analysis name = case ambiguity analysis name of
    Ambiguous   -> NotBenign
    Unambiguous -> Benign

ambiguity :: Analysis -> Name -> Ambiguity
ambiguity analysis name
    | name `Set.member` analysis.ambiguous = Ambiguous
    | otherwise                            = Unambiguous

-- | The names of all ambiguous macros
ambiguous :: Analysis -> Set Name
ambiguous analysis = analysis.ambiguous

{-------------------------------------------------------------------------------
  Unique expansion
-------------------------------------------------------------------------------}

-- | Check whether a macro invocation has a unique expansion
--
-- A macro invocation has a /unique/ expansion if it can be moved to any
-- location further down the source file without changing the expansion result.
-- We deem an expansion unique iff the invoked macro and all names in the
-- arguments are unambiguous; see 'Analysis' for how that approximates the
-- definition. Names that are not macros are unambiguous.
isExpansionUnique :: (Name -> Ambiguity) -> ParseResult Invocation -> Bool
isExpansionUnique ambiguityOf pInv =
    case pInv.result of
      Left _    -> False
      Right inv -> all ((== Unambiguous) . ambiguityOf) (inv.name : inv.args)

{-------------------------------------------------------------------------------
  Dependents graph
-------------------------------------------------------------------------------}

-- | Partial map of macro names to names of /dependent/ macros
--
-- Each macro name @A@ is mapped to a set of names of macros that depend on @A@;
-- see 'definition'.
--
-- For example, for these macro definitions:
--
-- > #define A B C D
-- > #define F(B) A B C D
--
-- The mapping would be:
--
-- > A -> [   F]
-- > B -> [A   ]
-- > C -> [A, F]
-- > D -> [A, F]
--
-- NOTE: this type is similar to the 'UseDeclGraph', but it includes *all* macro
-- definitions, not just the ones that we parsed successfully.
type DependentsGraph = Digraph () Name

mkDependentsGraph :: [Definition] -> DependentsGraph
mkDependentsGraph defs = Foldable.foldl' addDefinition Digraph.empty defs

addDefinition :: DependentsGraph -> Definition -> DependentsGraph
addDefinition g0 d = Foldable.foldl' f g0 d.deps
  where
    f :: DependentsGraph -> Name -> DependentsGraph
    f g dep = Digraph.insertEdge dep () d.name g
