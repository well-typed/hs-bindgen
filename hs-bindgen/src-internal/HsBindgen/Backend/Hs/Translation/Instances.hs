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
-- The frontend pass "HsBindgen.Frontend.Pass.ResolveInstances" already
-- computes the same instances, with the same walk
-- ("HsBindgen.Frontend.Pass.ResolveInstances.Resolve"). Until the backend reads
-- them, it checks its own instances against them ('checkInstances').
module HsBindgen.Backend.Hs.Translation.Instances (
    getCandidateInsts
  , getDeriveStrat
  , InstanceMap
  , getInstances
  , checkInstances
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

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

-- | Check the instances the backend resolves against the annotation of
-- "HsBindgen.Frontend.Pass.ResolveInstances"
--
-- Ignores @ToFunPtr@ and @FromFunPtr@, which the backend adds. The check is
-- temporary: the backend will read the annotations instead of resolving
-- instances itself.
checkInstances ::
     HasCallStack
  => String             -- ^ What the instances belong to
  -> Set Inst.TypeClass -- ^ Annotation
  -> Set Inst.TypeClass -- ^ Resolved by the backend
  -> a
  -> a
checkInstances what annotation resolved x
    | annotation == resolved' = x
    | otherwise = panicPure $ concat [
          "Instances of "
        , what
        , " differ: annotation "
        , show (Set.toList annotation)
        , ", backend "
        , show (Set.toList resolved')
        ]
  where
    resolved' :: Set Inst.TypeClass
    resolved' = resolved Set.\\ Set.fromList [Inst.ToFunPtr, Inst.FromFunPtr]
