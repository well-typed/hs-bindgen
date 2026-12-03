module HsBindgen.Frontend.Pass.FillUnnamedIds.IsPass (
    FillUnnamedIds
  , ImmediateFillUnnamedIdsMsg(..)
  ) where

import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Frontend.MacroFallback
import HsBindgen.Frontend.Pass.Parse.IsPass
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass
import HsBindgen.Macro.Interface qualified as Macro
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

type FillUnnamedIds :: Pass
data FillUnnamedIds a

-- We preserve the annotations from the @Parse@ pass
type family AnnFillUnnamedIds ix where
  AnnFillUnnamedIds "Function"      = ReparseInfo Tokens
  AnnFillUnnamedIds "Global"        = ReparseInfo Tokens
  AnnFillUnnamedIds "IndirectField" = ReparseInfo Tokens
  AnnFillUnnamedIds "RegularField"  = ReparseInfo Tokens
  AnnFillUnnamedIds "Typedef"       = ReparseInfo Tokens
  AnnFillUnnamedIds _               = NoAnn

instance IsPass FillUnnamedIds

instance PassId FillUnnamedIds

instance PassScopedName FillUnnamedIds

instance PassTypes FillUnnamedIds

instance PassMacro FillUnnamedIds where
  type MacroBody FillUnnamedIds = PendingMacro Macro.Unresolved

instance PassExtBinding FillUnnamedIds

instance PassCommentDecl FillUnnamedIds

instance PassInstances FillUnnamedIds

instance PassAnn FillUnnamedIds where
  type Ann ix FillUnnamedIds = AnnFillUnnamedIds ix

instance PassMsg FillUnnamedIds where
  type Msg FillUnnamedIds = ImmediateFillUnnamedIdsMsg

{-------------------------------------------------------------------------------
  Trace messages
-------------------------------------------------------------------------------}

data ImmediateFillUnnamedIdsMsg =
    -- | An unnamed declaration that we cannot name, and drop
    --
    -- This is not a problem in itself. Either @clang@ warns about the
    -- declaration ("declaration does not declare anything"), or the
    -- declaration that should use it failed to parse and reports the error. We
    -- issue this message in case we drop something we should name.
    FillUnnamedIdsUnnameableDecl C.UnnamedId
  deriving stock (Show, Generic)

instance PrettyForTrace ImmediateFillUnnamedIdsMsg where
  prettyForTrace = \case
      FillUnnamedIdsUnnameableDecl unnamedId -> PP.hsep [
          "Cannot name unnamed declaration"
        , prettyForTrace unnamedId
        ]

instance IsTrace Level ImmediateFillUnnamedIdsMsg where
  getDefaultLogLevel = \case
      FillUnnamedIdsUnnameableDecl{} -> Debug

  getSource  = const HsBindgen
  getTraceId = const "fill-unnamed-ids"
