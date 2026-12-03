-- | Definitions for the @PrepareReparse@ pass
--
-- This module is intended to be imported unqualified.
--
-- > import HsBindgen.Frontend.Pass.PrepareReparse.IsPass
--
module HsBindgen.Frontend.Pass.PrepareReparse.IsPass (
    PrepareReparse
    -- * Tokens
  , FlatTokens (..)
  ) where

import Clang.HighLevel.Types (MultiLoc, SourcePath)

import HsBindgen.Frontend.Pass.ApplyMacroFallback.IsPass
import HsBindgen.Frontend.Pass.Parse.IsPass
import HsBindgen.Frontend.Pass.PrepareReparse.IsPass.Msg (PrepareReparseMsg)
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

type PrepareReparse :: Pass
data PrepareReparse a

type family AnnPrepareReparse (ix :: Symbol) :: Star where
  AnnPrepareReparse "Function"      = ReparseInfo FlatTokens
  AnnPrepareReparse "Global"        = ReparseInfo FlatTokens
  AnnPrepareReparse "IndirectField" = ReparseInfo FlatTokens
  AnnPrepareReparse "RegularField"  = ReparseInfo FlatTokens
  AnnPrepareReparse "Typedef"       = ReparseInfo FlatTokens
  AnnPrepareReparse _               = NoAnn

instance IsPass PrepareReparse

instance PassId PrepareReparse

instance PassScopedName PrepareReparse

instance PassTypes PrepareReparse

instance PassMacro PrepareReparse where
  type MacroId   PrepareReparse = Id PrepareReparse
  type MacroBody PrepareReparse = TypecheckedMacro PrepareReparse

  macroIdId _ = id

instance PassExtBinding PrepareReparse

instance PassCommentDecl PrepareReparse where
  type CommentDecl PrepareReparse = Maybe (C.Comment PrepareReparse)

instance PassInstances PrepareReparse

instance PassAnn PrepareReparse where
  type Ann ix PrepareReparse = AnnPrepareReparse ix

instance PassMsg PrepareReparse where
  type Msg PrepareReparse = PrepareReparseMsg

{-------------------------------------------------------------------------------
  Tokens
-------------------------------------------------------------------------------}

-- | @libclang@ tokens flattened into a single string
data FlatTokens = FlatTokens {
      -- | Location of the first token before flattening
      locStart :: MultiLoc SourcePath
      -- | Tokens flattened into a single string
    , flatten  :: String
    }
  deriving stock (Show, Eq)

{-------------------------------------------------------------------------------
  CoercePass: ApplyMacroFallback → PrepareReparse
-------------------------------------------------------------------------------}

instance CoercePassId                  ApplyMacroFallback PrepareReparse
instance CoercePassMacroId             ApplyMacroFallback PrepareReparse
instance CoercePassTypes               ApplyMacroFallback PrepareReparse
instance CoercePassTypeFunArg          ApplyMacroFallback PrepareReparse
instance CoercePassAnn "FunctionArg"   ApplyMacroFallback PrepareReparse
instance CoercePassAnn "FunctionRes"   ApplyMacroFallback PrepareReparse
instance CoercePassAnn "TypeFunArg"    ApplyMacroFallback PrepareReparse

instance CoercePassCommentDecl ApplyMacroFallback PrepareReparse where
  coercePassCommentDecl _ = fmap coercePass

instance CoercePassMacroUnderlying ApplyMacroFallback PrepareReparse
