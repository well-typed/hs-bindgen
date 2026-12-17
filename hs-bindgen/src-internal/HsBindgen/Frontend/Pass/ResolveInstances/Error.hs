-- | Errors of the @ResolveInstances@ pass
--
-- This module is intended to be imported unqualified.
module HsBindgen.Frontend.Pass.ResolveInstances.Error (
    ResolveInstancesError(..)
  , UnresolvedRef(..)
  , RefError(..)
  , NotSerializable(..)
  ) where

import Data.Foldable (toList)
import Data.List (intersperse)
import Data.List.NonEmpty (NonEmpty)
import Data.Text (Text)
import GHC.Generics (Generic)
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Frontend.Pass.TranslateTypes.Position (FunPosition)
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Errors
-------------------------------------------------------------------------------}

-- | Why we cannot resolve the instances of a declaration
data ResolveInstancesError =
    ResolveInstancesUnresolvedRef UnresolvedRef
    -- | The arguments and the result of a function whose values we cannot
    -- serialise, in signature order
  | ResolveInstancesNotSerializable (NonEmpty NotSerializable)
    -- | The instances that the pattern synonym of an untagged enum constant
    -- needs, and that its type lacks
  | ResolveInstancesEnumConstant (NonEmpty Inst.TypeClass)
  deriving stock (Show, Generic)

-- | A reference we cannot resolve
data UnresolvedRef = UnresolvedRef{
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

-- | A function argument or result passed by value, whose type lacks the
-- instances its serialisation needs
data NotSerializable = NotSerializable{
      position :: FunPosition
      -- | Rendered in C syntax
    , cType    :: Text
    , missing  :: NonEmpty Inst.TypeClass
    }
  deriving stock (Show, Generic)

instance PrettyForTrace ResolveInstancesError where
  prettyForTrace = \case
      ResolveInstancesUnresolvedRef err -> prettyForTrace err
      ResolveInstancesNotSerializable xs ->
        PP.hang "Cannot serialise function arguments or result:" 2 $
          PP.vcat $ map prettyForTrace (toList xs)
      ResolveInstancesEnumConstant missing -> PP.hsep [
          "The type of the enum constant has no"
        , Inst.prettyInstances missing PP.>< ","
        , "which its pattern synonym needs"
        ]

instance PrettyForTrace NotSerializable where
  prettyForTrace x = PP.hsep [
        prettyForTrace x.position
      , "of C type"
      , PP.singleQuotes (PP.text x.cType)
      , "has no instance of"
      , PP.hcat $ intersperse ", " $
          map prettyForTrace (toList x.missing)
      ]

instance PrettyForTrace UnresolvedRef where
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
  getDefaultLogLevel = \case
      ResolveInstancesUnresolvedRef err -> refLevel err.reason
      ResolveInstancesNotSerializable{} -> Warning
      ResolveInstancesEnumConstant{}    -> Warning
  getSource  = const HsBindgen
  getTraceId = const "resolve-instances"

refLevel :: RefError -> Level
refLevel = \case
    -- The dependency is traced at its own level
    RefUnavailable{} -> Info
    RefNoEntry{}     -> Bug
    RefExternal{}    -> Bug
    RefNotAType{}    -> Bug
    RefNotVisited{}  -> Bug
    RefAux{}         -> Bug
