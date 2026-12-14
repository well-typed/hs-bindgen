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
    -- | The reference names a dependency that is not selected or unusable, or
    -- whose squash target is; the declaration that is
    RefUnavailable C.DeclId
    -- | The reference names none of the dependencies
  | RefUnknown
    -- | The reference names several dependencies with distinct targets; two
    -- of them
  | RefAmbiguous C.DeclId C.DeclId
    -- | The reference names a dependency without an entry, or whose squash
    -- target has none
  | RefNoEntry C.DeclId
    -- | The reference names a dependency that is not a type
  | RefNotAType C.DeclId
    -- | The reference names a dependency whose instances are not known yet
  | RefNotVisited C.DeclId
  deriving stock (Show, Generic)

instance PrettyForTrace ResolveInstancesError where
  prettyForTrace err = case err.reason of
      RefUnavailable declId -> PP.hsep [
          intro
        , "names"
        , prettyForTrace declId
        , "which is not selected or unusable"
        ]
      RefUnknown -> PP.hsep [
          intro
        , "names no dependency"
        ]
      RefAmbiguous declId1 declId2 -> PP.hang
        (PP.hsep [intro, "is ambiguous; candidates include:"])
        2
        (PP.vcat [prettyForTrace declId1, prettyForTrace declId2])
      RefNoEntry declId -> PP.hsep [
          intro
        , "names"
        , prettyForTrace declId
        , "which has no entry"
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
      RefUnknown{}     -> Bug
      RefAmbiguous{}   -> Bug
      RefNoEntry{}     -> Bug
      RefNotAType{}    -> Bug
      RefNotVisited{}  -> Bug
  getSource  = const HsBindgen
  getTraceId = const "resolve-instances"
