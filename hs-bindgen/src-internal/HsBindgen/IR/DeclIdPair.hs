-- | Declaration identifiers from name mangling on
--
-- This module should only be used within the @HsBindgen.IR@ hierarchy. From
-- outside the @HsBindgen.IR@ hierarchy, "HsBindgen.IR.Translation" should be
-- used.
--
-- Intended for unqualified import.
module HsBindgen.IR.DeclIdPair (
    DeclIdPair(..)
  ) where

import HsBindgen.IR.C.Naming qualified as C
import HsBindgen.IR.Hs.Naming qualified as Hs

-- | The identifier of a declaration from
-- 'HsBindgen.Frontend.Pass.MangleNames.IsPass.MangleNames' on, which assigns the
-- Haskell identifier
data DeclIdPair = DeclIdPair {
      declId  :: C.DeclId
    , hsIdent :: Hs.Identifier
    }
  deriving stock (Eq, Ord, Show)
