-- | Delayed trace messages for the @ResolveInstances@ pass
--
-- This module is intended to be imported unqualified.
module HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg (
    DelayedResolveInstancesMsg(..)
  ) where

import GHC.Generics (Generic)
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  DelayedMsg
-------------------------------------------------------------------------------}

data DelayedResolveInstancesMsg =
    -- | A Haskell type of the declaration refers to a type that is not among
    --   the dependencies of the declaration
    ResolveInstancesUnknownReference Hs.Identifier
    -- | Several dependencies of the declaration have the Haskell name that a
    --   Haskell type of the declaration refers to; two of them
  | ResolveInstancesAmbiguousReference Hs.Identifier C.DeclId C.DeclId
    -- | A Haskell type of the declaration refers to a dependency without an
    --   entry, or whose squash target has none
  | ResolveInstancesMissingEntry Hs.Identifier C.DeclId
    -- | A Haskell type of the declaration refers to a declaration that is not
    --   a type
  | ResolveInstancesNotAType Hs.Identifier C.DeclId
    -- | A Haskell type of the declaration refers to a dependency whose instances
    --   are not known yet
  | ResolveInstancesUnresolvedReference Hs.Identifier C.DeclId
  deriving stock (Show, Generic)

instance PrettyForTrace DelayedResolveInstancesMsg where
  prettyForTrace = \case
      ResolveInstancesUnknownReference name -> PP.hsep [
          "The reference to"
        , prettyForTrace name
        , "is not a dependency;"
        , "dropping the instances that depend on it"
        ]
      ResolveInstancesAmbiguousReference name declId1 declId2 -> PP.hang
        (PP.hsep [
            "The reference to"
          , prettyForTrace name
          , "is ambiguous;"
          , "dropping the instances that depend on it; candidates include:"
          ])
        2
        (PP.vcat [prettyForTrace declId1, prettyForTrace declId2])
      ResolveInstancesMissingEntry name declId -> PP.hsep [
          "The reference to"
        , prettyForTrace name
        , "names"
        , prettyForTrace declId
        , "which has no entry;"
        , "dropping the instances that depend on it"
        ]
      ResolveInstancesNotAType name declId -> PP.hsep [
          "The reference to"
        , prettyForTrace name
        , "names"
        , prettyForTrace declId
        , "which is not a type;"
        , "dropping the instances that depend on it"
        ]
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
      ResolveInstancesMissingEntry{}        -> Bug
      ResolveInstancesNotAType{}            -> Bug
      ResolveInstancesUnresolvedReference{} -> Bug
  getSource  = const HsBindgen
  getTraceId = const "resolve-instances"
