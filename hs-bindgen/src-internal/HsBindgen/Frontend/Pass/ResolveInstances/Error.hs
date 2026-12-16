-- | Errors of the @ResolveInstances@ pass
--
-- This module is intended to be imported unqualified.
module HsBindgen.Frontend.Pass.ResolveInstances.Error (
    ResolveInstancesError(..)
  , RefError(..)
  ) where

import GHC.Generics (Generic)
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Errors
-------------------------------------------------------------------------------}

-- | Why we cannot resolve the instances of a declaration
data ResolveInstancesError = ResolveInstancesError{
      -- | The Haskell name a Haskell type of the declaration refers to
      ref    :: Hs.Identifier
    , reason :: RefError
    }
  deriving stock (Show, Generic)

-- | Why we cannot resolve a reference
data RefError =
    -- | The reference names a declaration that is not selected or unusable, or
    -- whose squash target is; the declaration that is
    RefUnavailable C.DeclId
    -- | The reference names a declaration without an entry, or whose squash
    -- target has none
  | RefNoEntry C.DeclId
    -- | The reference names a declaration that an external binding replaces,
    -- or whose squash target one replaces
  | RefExternal C.DeclId
    -- | The reference names a declaration that is not a type
  | RefNotAType C.DeclId
    -- | The reference names a declaration whose instances are not known yet
  | RefNotVisited C.DeclId
    -- | The reference names an auxiliary type
  | RefAux
  deriving stock (Show, Generic)

instance PrettyForTrace ResolveInstancesError where
  prettyForTrace err = case err.reason of
      RefUnavailable declId -> PP.hsep [
          intro
        , "names"
        , prettyForTrace declId
        , "which is not selected or unusable"
        ]
      RefNoEntry declId -> PP.hsep [
          intro
        , "names"
        , prettyForTrace declId
        , "which has no entry"
        ]
      RefExternal declId -> PP.hsep [
          intro
        , "names"
        , prettyForTrace declId
        , "which an external binding replaces"
        ]
      RefNotAType declId -> PP.hsep [
          intro
        , "names"
        , prettyForTrace declId
        , "which is not a type"
        ]
      RefNotVisited declId -> PP.hsep [
          intro
        , "names"
        , prettyForTrace declId
        , "whose instances are not known yet"
        ]
      RefAux -> PP.hsep [
          intro
        , "names an auxiliary type"
        ]
    where
      intro :: PP.CtxDoc
      intro = PP.hsep [
          "Cannot resolve instances: the reference to"
        , prettyForTrace err.ref
        ]

instance IsTrace Level ResolveInstancesError where
  getDefaultLogLevel err = case err.reason of
      -- The dependency is traced at its own level
      RefUnavailable{} -> Info
      RefNoEntry{}     -> Bug
      RefExternal{}    -> Bug
      RefNotAType{}    -> Bug
      RefNotVisited{}  -> Bug
      RefAux{}         -> Bug
  getSource  = const HsBindgen
  getTraceId = const "resolve-instances"
