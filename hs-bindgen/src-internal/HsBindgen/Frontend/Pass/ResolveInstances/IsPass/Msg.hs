-- | Delayed trace messages for the @ResolveInstances@ pass
--
-- This module is intended to be imported unqualified.
module HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg (
    DelayedResolveInstancesMsg(..)
  ) where

import GHC.Generics (Generic)
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.IR.C qualified as C
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  DelayedMsg
-------------------------------------------------------------------------------}

data DelayedResolveInstancesMsg =
    -- | A Haskell type of the declaration refers to a type that is not among
    --   the dependencies of the declaration
    ResolveInstancesUnknownReference (Hs.Name Hs.NsTypeConstr)
    -- | Several dependencies of the declaration have the Haskell name that a
    --   Haskell type of the declaration refers to
  | ResolveInstancesAmbiguousReference (Hs.Name Hs.NsTypeConstr) [C.DeclId]
    -- | A Haskell type of the declaration refers to a dependency whose instances
    --   are not known yet
  | ResolveInstancesUnresolvedReference (Hs.Name Hs.NsTypeConstr) C.DeclId
  deriving stock (Show, Generic)

instance PrettyForTrace DelayedResolveInstancesMsg where
  prettyForTrace = \case
      ResolveInstancesUnknownReference name -> PP.hsep [
          "The reference to"
        , prettyForTrace name
        , "is not a dependency;"
        , "dropping the instances that depend on it"
        ]
      ResolveInstancesAmbiguousReference name declIds -> PP.hang
        (PP.hsep [
            "The reference to"
          , prettyForTrace name
          , "is ambiguous;"
          , "dropping the instances that depend on it; candidates:"
          ])
        2
        (PP.vcat $ map prettyForTrace declIds)
      ResolveInstancesUnresolvedReference name declId -> PP.hsep [
          "The reference to"
        , prettyForTrace name
        , "names"
        , prettyForTrace declId
        , "whose instances are not known yet;"
        , "dropping the instances that depend on it"
        ]

instance IsTrace Level DelayedResolveInstancesMsg where
  getDefaultLogLevel = \case
      ResolveInstancesUnknownReference{}    -> Bug
      ResolveInstancesAmbiguousReference{}  -> Bug
      ResolveInstancesUnresolvedReference{} -> Bug
  getSource  = const HsBindgen
  getTraceId = const "resolve-instances"
