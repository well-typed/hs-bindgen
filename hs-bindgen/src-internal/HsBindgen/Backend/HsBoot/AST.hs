-- | The declarations of a boot file
--
-- Intended for unqualified import.
module HsBindgen.Backend.HsBoot.AST (
    HsBootDecl(..)
  ) where

import HsBindgen.Backend.Hs.Name qualified as Hs
import HsBindgen.Backend.SHs.AST (ClosedType, Parameter, Result)
import HsBindgen.Instances qualified as Inst
import HsBindgen.Language.Haskell qualified as Hs

-- | A declaration of a boot file
--
-- A module that imports another with @{-# SOURCE #-}@ sees only what the boot
-- file of the other declares. A boot file has no bodies, so these are separate
-- from 'HsBindgen.Backend.SHs.AST.SDecl'.
data HsBootDecl =
    -- | @data T@, without constructors
    HsBootData (Hs.Name Hs.NsTypeConstr)
    -- | A type synonym in full
  | HsBootTypSyn (Hs.Name Hs.NsTypeConstr) ClosedType
    -- | @instance C T@, without @where@
  | HsBootInstance Inst.TypeClass (Hs.Name Hs.NsTypeConstr)
    -- | The type signature of a value that the module exports
  | HsBootSig Hs.TermName [Parameter] Result
  deriving stock (Show)
