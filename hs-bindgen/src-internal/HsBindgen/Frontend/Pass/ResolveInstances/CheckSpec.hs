-- | The initial implementation of @ResolveInstances@ does not take prescriptive
-- binding specifications into account at all.  This /temporary/ function
-- traverses the declaration /after/ instances are resolved to check for cases
-- where generated instances do not match those speified in a prescriptive
-- binding specification.  This whole pass should be rewritten when we implement
-- specification, strategies, constraints, etc., in which case this module will
-- be removed.
module HsBindgen.Frontend.Pass.ResolveInstances.CheckSpec (
    checkSpec
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Frontend.DeclDB (DeclDB)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg
import HsBindgen.Frontend.Pass.TranslateTypes.TranslatedMacro qualified as TMacro
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.DeclIdPair qualified

{-------------------------------------------------------------------------------
  checkSpec
-------------------------------------------------------------------------------}

checkSpec :: forall l.
     DeclDB l ResolveInstances
  -> [(C.DeclId, DelayedResolveInstancesMsg)]
checkSpec = concatMap checkDecl . DeclDB.active depOrder
  where
    depOrder :: DeclDB.Order l ResolveInstances
    depOrder = DeclDB.DependencyOrder DeclDB.AllEdges tieBreaker

    -- Trivial tie breaker
    tieBreaker = const (0 :: Int)

checkDecl ::
     C.Decl l ResolveInstances
  -> [(C.DeclId, DelayedResolveInstancesMsg)]
checkDecl decl = case (.instances) <$> decl.ann.hsSpec of
    Nothing          -> []
    Just instanceMap -> map (decl.id.declId,) $ case decl.kind of
      C.DeclStruct  struct         -> checkStruct  struct  instanceMap
      C.DeclUnion   union          -> checkUnion   union   instanceMap
      C.DeclTypedef typedef        -> checkTypedef typedef instanceMap
      C.DeclEnum    enum           -> checkEnum    enum    instanceMap
      C.DeclUntaggedEnumConstant{} -> []
      C.DeclOpaque{}               -> []
      C.DeclMacro   macro          -> checkMacro   macro   instanceMap
      C.DeclFunction{}             -> []
      C.DeclGlobal{}               -> []

checkStruct ::
     C.Struct ResolveInstances
  -> Map Inst.TypeClass (BindingSpec.Omittable BindingSpec.InstanceSpec)
  -> [DelayedResolveInstancesMsg]
checkStruct struct = check' Inst.supportedInstances.struct struct.instances

checkUnion ::
     C.Union ResolveInstances
  -> Map Inst.TypeClass (BindingSpec.Omittable BindingSpec.InstanceSpec)
  -> [DelayedResolveInstancesMsg]
checkUnion union = check' Inst.supportedInstances.union union.instances

checkTypedef ::
     C.Typedef ResolveInstances
  -> Map Inst.TypeClass (BindingSpec.Omittable BindingSpec.InstanceSpec)
  -> [DelayedResolveInstancesMsg]
checkTypedef typedef = check' Inst.supportedInstances.typedef typedef.instances

checkEnum ::
     C.Enum ResolveInstances
  -> Map Inst.TypeClass (BindingSpec.Omittable BindingSpec.InstanceSpec)
  -> [DelayedResolveInstancesMsg]
checkEnum enum = check' Inst.supportedInstances.enum enum.instances

checkMacro ::
     TMacro.TranslatedMacro ResolveInstances l
  -> Map Inst.TypeClass (BindingSpec.Omittable BindingSpec.InstanceSpec)
  -> [DelayedResolveInstancesMsg]
checkMacro macro instanceMap = case macro of
    TMacro.TMacroValue{}        -> []
    TMacro.TMacroRaw{}          -> []
    TMacro.TMacroType macroType ->
      check' Inst.supportedInstances.typedef macroType.instances instanceMap

check' ::
     Map Inst.TypeClass Inst.SupportedStrategies
  -> Set Inst.TypeClass
  -> Map Inst.TypeClass (BindingSpec.Omittable BindingSpec.InstanceSpec)
  -> [DelayedResolveInstancesMsg]
check' supStratsMap insts instanceMap =
    flip concatMap (Map.toAscList instanceMap) $ \(typeClass, oInstSpec) ->
      case Map.lookup typeClass supStratsMap of
        Nothing        ->
          [ResolveInstancesTypeClassNotSupported typeClass]
        Just supStrats -> case oInstSpec of
          BindingSpec.Omit
            | Set.member typeClass insts ->
                [ResolveInstancesOmitNotImplemented typeClass]
            | otherwise -> []
          BindingSpec.Require instSpec -> catMaybes [
              case instSpec.strategy of
                Just strat | Set.member strat supStrats.strategies -> Just $
                  ResolveInstancesStrategyNotSupported typeClass strat
                _otherwise                                         -> Nothing
            , case instSpec.strategy of
                Just strat | supStrats.defStrategy /= Just strat -> Just $
                  ResolveInstancesStrategyNotImplemented typeClass strat
                _otherwise                                       -> Nothing
            , if null instSpec.constraints
                then Nothing
                else Just $ ResolveInstancesConstraintsNotImplemented typeClass
            , if null instSpec.associated
                then Nothing
                else Just $ ResolveInstancesAssociatedNotImplemented typeClass
            , if Set.member typeClass insts
                then Nothing
                else Just $ ResolveInstancesRequireNotImplemented typeClass
            ]
