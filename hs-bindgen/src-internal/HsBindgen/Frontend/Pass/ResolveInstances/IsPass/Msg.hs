-- | Delayed trace messages for the @ResolveInstances@ pass
--
-- This module is intended to be imported unqualified.
module HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg (
    DelayedResolveInstancesMsg(..)
  , EnumUnderlyingMissing(..)
  , EnumConstants(..)
  ) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import GHC.Generics (Generic)
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Instances qualified as Inst
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  DelayedMsg
-------------------------------------------------------------------------------}

data DelayedResolveInstancesMsg =
    ResolveInstancesEnumUnderlying EnumUnderlyingMissing
  deriving stock (Show, Generic)

-- | The underlying type of an enum lacks instances that the @CEnum@ instance
-- needs
data EnumUnderlyingMissing = EnumUnderlyingMissing{
      -- | The instances the underlying type lacks
      missing   :: NonEmpty Inst.TypeClass
      -- | The instances we do not generate: @CEnum@, and @SequentialCEnum@ if
      -- the values of the constants are contiguous
    , instances :: NonEmpty Inst.TypeClass
    , constants :: EnumConstants
    }
  deriving stock (Show, Generic)

-- | Whether we generate the pattern synonyms of the constants of an enum
data EnumConstants =
    PatternSynonyms
    -- | The underlying type lacks instances the pattern synonyms need
  | NoPatternSynonyms
  deriving stock (Show, Eq, Generic)

instance PrettyForTrace DelayedResolveInstancesMsg where
  prettyForTrace = \case
      ResolveInstancesEnumUnderlying x ->
        PP.hsep [
            "The underlying type of the enum has no"
          , Inst.prettyInstances x.missing PP.>< ":"
          , "no"
          , Inst.prettyInstances x.instances
          ]
        PP.>< case x.constants of
          PatternSynonyms   -> PP.empty
          NoPatternSynonyms -> ", and no pattern synonyms for the constants"

instance IsTrace Level DelayedResolveInstancesMsg where
  getDefaultLogLevel = \case
      ResolveInstancesEnumUnderlying{} -> Warning
  getSource  = const HsBindgen
  getTraceId = const "resolve-instances"
