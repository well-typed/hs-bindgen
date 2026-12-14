-- | A declaration identifier paired with its Haskell identifier
--
-- Below "HsBindgen.IR.Hs.Type", whose references carry a 'DeclIdPair'. From
-- outside the @HsBindgen.IR@ hierarchy, use "HsBindgen.IR.Translation", which
-- re-exports it.
--
-- Intended for unqualified import.
module HsBindgen.IR.DeclIdPair (
    DeclIdPair(..)
  ) where

import HsBindgen.IR.C.Naming qualified as C
import HsBindgen.IR.Hs.Naming qualified as Hs

-- | A t'C.DeclId' paired with its Haskell identifier: its Haskell name, and the
-- base module that defines it
--
-- Only a declaration without an external binding has one. A declaration that
-- an external binding replaces gets no Haskell name in this @hs-bindgen@ run:
-- a reference to it holds the binding instead
-- ('HsBindgen.IR.Pass.ExtBinding.RefExt').
data DeclIdPair = DeclIdPair {
      cName   :: C.DeclId
    , hsIdent :: Hs.Identifier
    }
  deriving stock (Eq, Ord, Show)
