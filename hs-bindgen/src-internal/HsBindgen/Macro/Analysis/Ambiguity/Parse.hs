-- | Parsers for ambiguity analysis
--
-- Intended for qualified import:
--
-- > import HsBindgen.Macro.Analysis.Ambiguity.Parse as Ambiguity
module HsBindgen.Macro.Analysis.Ambiguity.Parse (
    parseInvocation
  ) where

import Text.Parsec (anyToken, choice, manyTill, try)

import Clang.HighLevel.Types (SourcePath, Token, TokenSpelling)

import HsBindgen.Macro.Analysis.Ambiguity.Types (Invocation (..), Name (Name))
import HsBindgen.Macro.Parse (Parser, identifierOrKeyword, punctuation,
                              spelling)

{-------------------------------------------------------------------------------
  Invocation
-------------------------------------------------------------------------------}

parseInvocation :: Parser Invocation
parseInvocation = do
    macroName <- toName <$> identifierOrKeyword
    let
        functionLike :: Parser Invocation
        functionLike = do
          args <- parseArgs
          pure $ Invocation { name = macroName, args = args }

        objectLike :: Parser Invocation
        objectLike = do
          pure $ Invocation { name = macroName, args = [] }
    choice [try functionLike, objectLike]

{-------------------------------------------------------------------------------
  Arguments
-------------------------------------------------------------------------------}

-- | Collect the names an argument list mentions
parseArgs :: Parser [Name]
parseArgs = fmap concat $ do
    punctuation "("
    manyTill
      (choice [
          -- try to parse a name; a keyword counts as a name
          try ((:[]) . toName <$> try identifierOrKeyword)
          -- try to parse recursively inside nested matching parentheses
        , try parseArgs
          -- otherwise skip the next token
        , [] <$ anyToken
        ]
      )
      (try (punctuation ")"))

{-------------------------------------------------------------------------------
  Identifiers
-------------------------------------------------------------------------------}

toName :: Token SourcePath TokenSpelling -> Name
toName = Name . spelling
