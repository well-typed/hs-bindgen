-- | Instances of the generated declarations
--
-- The backend does not resolve instances: the frontend pass
-- "HsBindgen.Frontend.Pass.ResolveInstances" records them in the @instances@
-- fields of the declarations, and the backend generates what they say. The
-- @ToFunPtr@ and @FromFunPtr@ instances are decided by
-- "HsBindgen.Frontend.Pass.FunPtrInstances".
module HsBindgen.Backend.Hs.Translation.Instances (
    getDeriveStrat
  ) where

import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Instances qualified as Inst

--------------------------------------------------------------------------------

getDeriveStrat :: Inst.SupportedStrategies -> Maybe (Hs.Strategy ty)
getDeriveStrat supStrats = case supStrats.defStrategy of
    Nothing             -> Nothing
    Just Inst.HsBindgen -> Nothing
    Just Inst.Newtype   -> Just Hs.DeriveNewtype
    Just Inst.Stock     -> Just Hs.DeriveStock
