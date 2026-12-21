{-# LANGUAGE OverloadedLabels #-}

-- | Parse the clang AST
--
-- Each declaration cursor yields at most one parse result for itself, and each
-- declaration is returned only by the traversal of its semantic parent: the
-- top-level traversal for file-scope declarations, the struct or union for its
-- members. A variable or function returns no nested declarations: a tag defined
-- in one is a file-scope declaration, unless it is defined in the parameter
-- list of the function, which fails the function.
--
-- Hence 'parseDecls' returns two results with the same identifier at the same
-- location only for a header included twice.
module HsBindgen.Frontend.Pass.Parse (
    parseDecls
  ) where

import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as Map

import Clang.HighLevel qualified as HighLevel
import Clang.HighLevel.Types
import Clang.LowLevel.Core

import HsBindgen.Frontend.Pass.Parse.Decl
import HsBindgen.Frontend.Pass.Parse.Decl.MacroUndef (macroUndefDecls)
import HsBindgen.Frontend.Pass.Parse.IsPass
import HsBindgen.Frontend.Pass.Parse.Monad.Decl qualified as ParseDecl
import HsBindgen.Frontend.Pass.Parse.Msg
import HsBindgen.Frontend.Pass.Parse.Result
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass
import HsBindgen.Macro.Analysis.Ambiguity qualified as Ambiguity
import HsBindgen.Macro.Analysis.Locations qualified as Locs
import HsBindgen.Macro.Interface qualified as Macro

{-------------------------------------------------------------------------------
  Construction
-------------------------------------------------------------------------------}

parseDecls ::
     forall l.
     Macro.Lang l
  -> ParseDecl.Env
  -> IO ([ParseResult l Parse], Ambiguity.Analysis, Locs.Analysis)
parseDecls macroLang parseEnv = do
    root <- clang_getTranslationUnitCursor parseEnv.unit
    ParseDecl.run parseEnv $ do
      macroUndefDecls parseEnv.unit
      resultsWithLocs <- map (fmap flatten) <$>
        HighLevel.clang_visitChildren root (topLevelDecl macroLang)
      let resultsOriginalOrder :: [ParseResult l Parse]
          resultsOriginalOrder = concatMap snd resultsWithLocs
      ambiguityAnalysis <- analyseMacroAmbiguity
      locsAnalysis <- analyseMacroLocations
      -- 'resultsOriginalOrder' is in sequence order (see the orderings in
      -- "HsBindgen.Frontend.DeclDB"). We additionally record the source
      -- order of each declaration in its 'sourceOrderIndex', obtained by
      -- sorting the declarations by source position.
      --
      -- Comparing source positions across the translation unit requires
      -- 'clang_isBeforeInTranslationUnit', available only with Clang >= 20.1.
      -- On older versions we leave 'sourceOrderIndex' as 'Nothing' and return
      -- the declarations in sequence order, unchanged.
      (,ambiguityAnalysis, locsAnalysis) <$> case clang_isBeforeInTranslationUnit of
        Just isBeforeInUnit -> do
          let isBefore (a, _) (b, _) = isBeforeInUnit a b
          resultsSourceOrder :: [ParseResult l Parse] <-
            liftIO $ concatMap snd <$> sortByM isBefore resultsWithLocs
          let -- The map is keyed on @('Id' 'Parse', 'SingleLoc')@ rather than
              -- just @'Id' 'Parse'@ to handle forward declarations at different
              -- locations with the same name.
              sourceOrderMap :: Map (Id Parse, SingleLoc C.DeclPath) Natural
              sourceOrderMap = Map.fromList
                [ ((parseResultId r, (parseResultInfo r).loc), i)
                | (i, r) <- zip [0..] resultsSourceOrder
                ]
          ParseDecl.traceImmediateGlobal ParseSourceOrderPopulated
          -- We only add source-order indices to successful parses here. We
          -- /could/ also populate them for non-successful parses.
          pure $ map (setSourceOrderIndex sourceOrderMap) resultsOriginalOrder
        Nothing -> do
          ParseDecl.traceImmediateGlobal ParseSourceOrderUnavailable
          pure resultsOriginalOrder

-- | Analyse all macro (un)definitions for ambiguity
analyseMacroAmbiguity :: ParseDecl.ParseDecl Ambiguity.Analysis
analyseMacroAmbiguity = do
    definitions   <- map Ambiguity.parseDefinition   <$> ParseDecl.getMacroDefinitions
    undefinitions <- map Ambiguity.parseUndefinition <$> ParseDecl.getMacroUndefinitions
    forM_ (NE.nonEmpty $ mapMaybe Ambiguity.isFailure definitions) $
      ParseDecl.traceImmediateGlobal . ParseMacroDefinitionAnalysisFailed
    pure $ Ambiguity.analyse definitions undefinitions

-- | Analyse all macro (un)definition locations
analyseMacroLocations :: ParseDecl.ParseDecl Locs.Analysis
analyseMacroLocations = do
    definitions   <- ParseDecl.getMacroDefinitions
    undefinitions <- ParseDecl.getMacroUndefinitions
    pure $ Locs.analyse definitions undefinitions

-- | Stable merge sort using a monadic strict-less-than predicate.
--
-- @isBefore x y@ should return 'True' iff @x@ strictly precedes @y@. When
-- neither element strictly precedes the other, ties are broken in favour of
-- the left input (stable).
sortByM :: Monad m => (a -> a -> m Bool) -> [a] -> m [a]
sortByM isBefore = go
  where
    go []  = pure []
    go [x] = pure [x]
    go xs  = do
      let (l, r) = splitAt (length xs `div` 2) xs
      l' <- go l
      r' <- go r
      merge l' r'

    merge []     ys     = pure ys
    merge xs     []     = pure xs
    merge (x:xs) (y:ys) = do
      yBeforeX <- isBefore y x
      if yBeforeX
        then (y :) <$> merge (x:xs) ys
        else (x :) <$> merge xs     (y:ys)

{-------------------------------------------------------------------------------
  Internal helpers
-------------------------------------------------------------------------------}

-- | Populate the source-order index in the 'DeclInfo' of a successful
--   'ParseResult'
setSourceOrderIndex ::
     Map (Id Parse, SingleLoc C.DeclPath) Natural
  -> ParseResult l Parse
  -> ParseResult l Parse
setSourceOrderIndex sourceOrderMap result =
    result
      &  #_ParseResultSuccess % #decl % #info % #sourceOrderIndex
      .~ Map.lookup
           (parseResultId result, (parseResultInfo result).loc)
           sourceOrderMap
