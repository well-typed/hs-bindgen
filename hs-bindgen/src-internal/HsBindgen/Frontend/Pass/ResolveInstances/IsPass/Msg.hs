-- | Delayed trace messages for the @ResolveInstances@ pass
--
-- This module is intended to be imported unqualified.
module HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg (
    DelayedResolveInstancesMsg (..)
  ) where

import GHC.Generics (Generic)
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Instances qualified as Inst
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  DelayedResolveInstancesMsg
-------------------------------------------------------------------------------}

data DelayedResolveInstancesMsg =
    ResolveInstancesAssociatedNotImplemented  Inst.TypeClass
  | ResolveInstancesConstraintsNotImplemented Inst.TypeClass
  | ResolveInstancesOmitNotImplemented        Inst.TypeClass
  | ResolveInstancesRequireNotImplemented     Inst.TypeClass
  | ResolveInstancesStrategyNotImplemented    Inst.TypeClass Inst.Strategy
  | ResolveInstancesStrategyNotSupported      Inst.TypeClass Inst.Strategy
  | ResolveInstancesTypeClassNotSupported     Inst.TypeClass
  deriving stock (Show, Generic)

instance PrettyForTrace DelayedResolveInstancesMsg where
  prettyForTrace = \case
    ResolveInstancesAssociatedNotImplemented typeClass -> PP.hsep [
        "Prescriptive binding specification associated not implemented:"
      , prettyForTrace typeClass
      ]
    ResolveInstancesConstraintsNotImplemented typeClass -> PP.hsep [
        "Prescriptive binding specification constraints not implemented:"
      , prettyForTrace typeClass
      ]
    ResolveInstancesOmitNotImplemented typeClass -> PP.hsep [
        "Prescriptive binding specification omit not implemented:"
      , prettyForTrace typeClass
      ]
    ResolveInstancesRequireNotImplemented typeClass -> PP.hsep [
        "Prescriptive binding specification require not implemented:"
      , prettyForTrace typeClass
      ]
    ResolveInstancesStrategyNotImplemented typeClass strat -> PP.hsep [
        "Prescriptive binding specification strategy"
      , prettyForTrace strat
      , "not implemented for type class:"
      , prettyForTrace typeClass
      ]
    ResolveInstancesStrategyNotSupported typeClass strat -> PP.hsep [
        "Prescriptive binding specification strategy"
      , prettyForTrace strat
      , "not supported for type class:"
      , prettyForTrace typeClass
      ]
    ResolveInstancesTypeClassNotSupported typeClass -> PP.hsep [
        "Prescriptive binding specification type class not supported for kind:"
      , prettyForTrace typeClass
      ]

instance IsTrace Level DelayedResolveInstancesMsg where
  getDefaultLogLevel = \case
    ResolveInstancesAssociatedNotImplemented{}  -> Warning
    ResolveInstancesConstraintsNotImplemented{} -> Warning
    ResolveInstancesOmitNotImplemented{}        -> Warning
    ResolveInstancesRequireNotImplemented{}     -> Warning
    ResolveInstancesStrategyNotImplemented{}    -> Warning
    ResolveInstancesStrategyNotSupported{}      -> Warning
    ResolveInstancesTypeClassNotSupported{}     -> Warning
  getSource          = const HsBindgen
  getTraceId         = const "resolve-instances"
