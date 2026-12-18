-- | Parse functions related to macro @#undef@'s
module HsBindgen.Frontend.Pass.Parse.Decl.MacroUndef (
    macroUndefDecls
  ) where

import Control.Applicative (asum)
import Control.Monad (guard)
import Control.Monad.IO.Class (MonadIO (liftIO))
import Control.Monad.IO.Unlift (MonadUnliftIO (withRunInIO))
import Data.Maybe (catMaybes)
import Foreign.C (CUInt)
import Text.Parsec qualified as Parsec

import Clang.HighLevel qualified as HighLevel
import Clang.HighLevel.Types (SourcePath, Token, TokenSpelling)
import Clang.LowLevel.Core (CXFile, CXSourceLocationArray, CXSourceRange,
                            CXTranslationUnit, clang_getFileName,
                            clang_getFileSize, clang_getInclusions,
                            clang_getLocationForOffset, clang_getRange)

import HsBindgen.Frontend.Pass.Parse.Monad.Decl (MacroUndefinition (MacroUndefinition),
                                                 ParseDecl,
                                                 recordMacroUndefinitions,
                                                 traceImmediateGlobal)
import HsBindgen.Frontend.Pass.Parse.Msg (ImmediateParseMsg (ParseMacroUndefs),
                                          ParseMacroUndefsMsg (ParseMacroUndefsNoSourceRangeForFile))
import HsBindgen.Macro.Parse (Parser, isIdentifier, isIdentifierOrKeyword,
                              isOfSpellingNormal, isPreprocessingDirective,
                              isPunctuation, runParser, spelling, token)

-- | Parse all macro @#undef@'s in the given translation unit
--
-- This parser does /not/ take into account conditional blocks. Using the
-- example below as input, the parser will parse both @A@ and @B@ regardless of
-- the @C@ conditional.
--
-- > #ifdef C
-- > #undef A
-- > #else
-- > #undef B
-- > #endif
--
-- The parse results are stored as state in the 'ParseDecl' monad. Use
-- 'getMacroUndefinitions' to retrieve the parse results.
macroUndefDecls :: CXTranslationUnit -> ParseDecl ()
macroUndefDecls tu = withRunInIO $ \runInIO -> do
    let visitor' x y z = runInIO (visitor x y z)
    clang_getInclusions tu visitor'
  where
    visitor :: CXFile -> CXSourceLocationArray -> CUInt -> ParseDecl ()
    visitor includedFile _inclusionStack _includeLen = do
        fileName <- liftIO $ clang_getFileName includedFile
        getFileRange tu includedFile >>= \case
          Nothing -> do
            traceImmediateGlobal (ParseMacroUndefs (ParseMacroUndefsNoSourceRangeForFile fileName))
          Just range -> do
            tokens <- HighLevel.clang_tokenize tu range
            let undefs = runParser (parseAllMacroUndefs <* Parsec.eof) tokens
            recordMacroUndefinitions fileName undefs

-- | Construct the full source location range for a file in a translation unit
--
-- Returns 'Nothing' if the file is not loaded in the translation unit.
getFileRange :: MonadIO m => CXTranslationUnit -> CXFile -> m (Maybe CXSourceRange)
getFileRange tu file = do
    -- There is no @libclang@ function that gives us the source range. We
    -- construct it manually using the byte-size of the file instead.
    sizeMay <- clang_getFileSize tu file
    case sizeMay of
      Nothing   -> pure Nothing
      Just size -> do
        start <- clang_getLocationForOffset tu file 0
        end   <- clang_getLocationForOffset tu file (fromIntegral size)
        range <- clang_getRange start end
        pure $ Just range

-- | Exhaustively parse all macro @#undef@'s
--
-- @#undef@'s are parsed and other tokens are discarded. This parser consumes all
-- input from the token stream.
--
-- Note that this parser does /not/ take into account conditional blocks. Using
-- the example below as input, the parser will parse both @A@ and @B@ regardless
-- of the @C@ conditional.
--
-- > #ifdef C
-- > #undef A
-- > #else
-- > #undef B
-- > #endif
parseAllMacroUndefs :: Parser [MacroUndefinition]
parseAllMacroUndefs = fmap catMaybes $ Parsec.many $ asum [
      Just <$> Parsec.try parseMacroUndef
    , Nothing <$ Parsec.anyToken
    ]

-- | Parse a single macro @#undef@
--
-- A simple example:
--
-- > #undef A
--
-- This parser also supports multiline @#undef@'s. Note that a multiline
-- character (@\@) can appear almost anywhere in an @#undef@. A contrived
-- example:
--
-- > #\
-- >  unde\
-- > f AB\
-- > C
--
parseMacroUndef :: Parser MacroUndefinition
parseMacroUndef = MacroUndefinition . spelling <$> (hash *> undef *> identifier)
  where
    hash, undef, identifier :: Parser (Token SourcePath TokenSpelling)
    hash       = token $ \t -> t <$ guard (isHash  t)
    undef      = token $ \t -> t <$ guard (isUndef t)
    identifier = token $ \t -> t <$ guard (isName  t)

    -- These composite predicates check token kinds, cursor kinds, and (in most
    -- cases) spelling, so that we truly only match tokens that are part of an
    -- @#undef@ preprocessing directive.
    --
    -- Most importantly, we check that the cursor kind is /preprocessing
    -- directive/, because @#undef@ may also be written in comments, which we do
    -- not want to match on.
    isHash, isUndef, isName :: Token SourcePath TokenSpelling -> Bool
    isHash  t = and [
          isPreprocessingDirective t
        , isPunctuation            t
        , isOfSpellingNormal "#"   t
        ]
    isUndef t = and [
          isPreprocessingDirective   t
        , isIdentifier               t
        , isOfSpellingNormal "undef" t
        ]
    isName  t = and [
          isPreprocessingDirective t
        , isIdentifierOrKeyword    t
        ]
