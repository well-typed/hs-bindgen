-- | Delayed trace messages for the @ResolveInstances@ pass
--
-- This module is intended to be imported unqualified.
module HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg (
    DelayedResolveInstancesMsg(..)
  , EnumUnderlyingMissing(..)
  , EnumConstants(..)
  , BitfieldMissing(..)
  , BitfieldNotGenerated(..)
  ) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import GHC.Generics (Generic)
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  DelayedMsg
-------------------------------------------------------------------------------}

data DelayedResolveInstancesMsg =
    ResolveInstancesEnumUnderlying EnumUnderlyingMissing
  | ResolveInstancesBitfieldMissing BitfieldMissing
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

-- | The types of bit-fields of a struct or union lack @Bitfield@
data BitfieldMissing = BitfieldMissing{
      -- | The bit-fields whose type lacks @Bitfield@
      fields       :: NonEmpty C.ScopedName
    , notGenerated :: BitfieldNotGenerated
    }
  deriving stock (Show, Generic)

-- | What we do not generate for bit-fields whose type lacks @Bitfield@
data BitfieldNotGenerated =
    -- | The instances of the struct that marshal it
    StructInstances (NonEmpty Inst.TypeClass)
    -- | The value accessors of the bit-fields of the union
  | UnionValueAccessors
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
      ResolveInstancesBitfieldMissing x ->
        PP.hsep [
            if one then "The type of bit-field" else "The types of bit-fields"
          , PP.enumerate (map prettyForTrace (toList x.fields))
          , if one then "has no" else "have no"
          , "Bitfield instance:"
          , case x.notGenerated of
              StructInstances insts -> "no" PP.<+> Inst.prettyInstances insts
              UnionValueAccessors   -> PP.hsep [
                  "no HasField and HasFieldCompat instances for the"
                , if one then "bit-field" else "bit-fields"
                ]
          ]
        PP.>< PP.hsep [
            ";"
          , "a type lacks Bitfield if it is, or is defined in terms of, an"
          , "external type whose binding specification does not list Bitfield"
          ]
        where
          one :: Bool
          one = length x.fields == 1

instance IsTrace Level DelayedResolveInstancesMsg where
  getDefaultLogLevel = \case
      ResolveInstancesEnumUnderlying{}  -> Warning
      ResolveInstancesBitfieldMissing{} -> Warning
  getSource  = const HsBindgen
  getTraceId = const "resolve-instances"
