-- | Instance resolution
--
-- Instance resolution as currently implemented in the backend is /not/ feature
-- complete.  It does not take into account prescriptive binding specifications.
-- One therefore cannot generate/derive an instance that is not
-- generated/derived by default or use a non-default strategy, and it cannot
-- generate instances with constraints.  Instance resolution will be implemented
-- in a completely different way in the frontend to support these features,
-- where problems may emit warnings or even drop declarations.
--
-- The walk over the Haskell types lives in
-- "HsBindgen.Frontend.Pass.ResolveInstances.Resolve".
module HsBindgen.Backend.Hs.Translation.Instances (
    getCandidateInsts
  , getDeriveStrat
  , InstanceMap
  , getInstances
  ) where

import Data.Map.Strict qualified as Map

import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Errors
import HsBindgen.Frontend.Pass.ResolveInstances.Resolve (getCandidateInsts)
import HsBindgen.Frontend.Pass.ResolveInstances.Resolve qualified as Resolve
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.Language.Haskell
import HsBindgen.Language.Haskell qualified as Hs

--------------------------------------------------------------------------------

getDeriveStrat :: Inst.SupportedStrategies -> Maybe (Hs.Strategy ty)
getDeriveStrat supStrats = case supStrats.defStrategy of
    Nothing             -> Nothing
    Just Inst.HsBindgen -> Nothing
    Just Inst.Newtype   -> Just Hs.DeriveNewtype
    Just Inst.Stock     -> Just Hs.DeriveStock

--------------------------------------------------------------------------------

type InstanceMap = Map (Hs.Name NsTypeConstr) (Set Inst.TypeClass)

getInstances ::
     HasCallStack
  => InstanceMap        -- ^ Current state
  -> Set Inst.TypeClass -- ^ Candidate instances
  -> [Hs.Type]          -- ^ Dependencies
  -> Set Inst.TypeClass
getInstances instanceMap candidateInsts hsTypes =
    runIdentity $ Resolve.getInstances lookupRef candidateInsts hsTypes
  where
    lookupRef :: Hs.Name NsTypeConstr -> Identity (Set Inst.TypeClass)
    lookupRef name = case Map.lookup name instanceMap of
      Just instances -> Identity instances
      Nothing        -> panicPure $ "Type not found: " ++ show name
