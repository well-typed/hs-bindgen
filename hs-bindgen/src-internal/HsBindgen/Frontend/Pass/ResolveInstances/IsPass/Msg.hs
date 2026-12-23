-- | Delayed trace messages for the @ResolveInstances@ pass
--
-- This module is intended to be imported unqualified.
module HsBindgen.Frontend.Pass.ResolveInstances.IsPass.Msg (
    DelayedResolveInstancesMsg(..)
  , EnumUnderlyingMissing(..)
  , EnumConstants(..)
  , FieldsLackInstances(..)
  , FieldLacks(..)
  , NotGenerated(..)
  ) where

import Data.Foldable (toList)
import Data.List.NonEmpty (NonEmpty)
import Data.List.NonEmpty qualified as NonEmpty
import GHC.Generics (Generic)
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  DelayedMsg
-------------------------------------------------------------------------------}

data DelayedResolveInstancesMsg =
    ResolveInstancesConstraintsNotImplemented Inst.TypeClass
  | ResolveInstancesEnumUnderlying            EnumUnderlyingMissing
  | ResolveInstancesFieldsLackInstances       FieldsLackInstances
  | ResolveInstancesOmitNotImplemented        Inst.TypeClass
  | ResolveInstancesRequireNotImplemented     Inst.TypeClass
  | ResolveInstancesStrategyNotImplemented    Inst.TypeClass Inst.Strategy
  | ResolveInstancesStrategyNotSupported      Inst.TypeClass Inst.Strategy
  | ResolveInstancesTypeClassNotSupported     Inst.TypeClass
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

-- | The types of fields of a struct or union lack instances that something we
-- generate for it needs
data FieldsLackInstances = FieldsLackInstances{
      fields       :: NonEmpty FieldLacks
    , notGenerated :: NotGenerated
    }
  deriving stock (Show, Generic)

-- | The type of a field lacks the instance we need of it
data FieldLacks = FieldLacks{
      field   :: C.ScopedName
    , missing :: Inst.TypeClass
      -- | The indirect fields through an implicit field, whose value accessors
      -- we do not generate either
    , through :: [C.ScopedName]
    }
  deriving stock (Show, Eq, Generic)

-- | What we do not generate because the types of fields lack instances
data NotGenerated =
    -- | The instances of the struct that marshal it, which need @Bitfield@ of
    -- the types of its bit-fields
    StructInstances (NonEmpty Inst.TypeClass)
    -- | The value accessors of the fields of the union, which need @Bitfield@
    -- of the type of a bit-field, and @Storable@ of that of another field
  | UnionValueAccessors
  deriving stock (Show, Eq, Generic)

instance PrettyForTrace DelayedResolveInstancesMsg where
  prettyForTrace = \case
    ResolveInstancesConstraintsNotImplemented typeClass -> PP.hsep [
        "Prescriptive binding specification constraints not implemented:"
      , prettyForTrace typeClass
      ]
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
    ResolveInstancesFieldsLackInstances x -> prettyFieldsLackInstances x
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
    ResolveInstancesConstraintsNotImplemented{} -> Warning
    ResolveInstancesEnumUnderlying{}            -> Warning
    ResolveInstancesFieldsLackInstances{}       -> Warning
    ResolveInstancesOmitNotImplemented{}        -> Warning
    ResolveInstancesRequireNotImplemented{}     -> Warning
    ResolveInstancesStrategyNotImplemented{}    -> Warning
    ResolveInstancesStrategyNotSupported{}      -> Warning
    ResolveInstancesTypeClassNotSupported{}     -> Warning
  getSource          = const HsBindgen
  getTraceId         = const "resolve-instances"

prettyFieldsLackInstances :: FieldsLackInstances -> PP.CtxDoc
prettyFieldsLackInstances x =
    PP.hsep [
        PP.enumerate (zipWith prettyGroup (True : repeat False) groups)
        PP.>< ":"
      , "no"
      , case x.notGenerated of
          StructInstances insts -> Inst.prettyInstances insts
          UnionValueAccessors   -> PP.hsep [
              "HasField and HasFieldCompat instances for"
            , if length x.fields == 1 then "the field" else "these fields"
            ]
      ]
    PP.>< PP.hcat [
        PP.hsep [
            ", nor for"
          , fieldsDoc lacks.through
          , "through"
          , prettyForTrace lacks.field
          ]
      | lacks <- toList x.fields
      , not (null lacks.through)
      ]
    PP.>< (if Inst.Bitfield `elem` fmap (.missing) x.fields
      then PP.hsep [
          ";"
        , "a type lacks Bitfield if it is, or is defined in terms of, an"
        , "external type whose binding specification does not list Bitfield"
        ]
      else PP.empty)
  where
    groups :: [NonEmpty FieldLacks]
    groups = NonEmpty.groupAllWith (.missing) (toList x.fields)

    prettyGroup :: Bool -> NonEmpty FieldLacks -> PP.CtxDoc
    prettyGroup isFirst group = PP.hsep [
          if isFirst then "The" else "the"
        , if one then "type of" else "types of"
        , fieldsDoc (map (.field) (toList group))
        , if one then "has no" else "have no"
        , prettyForTrace (NonEmpty.head group).missing
        , "instance"
        ]
      where
        one :: Bool
        one = length group == 1

    fieldsDoc :: [C.ScopedName] -> PP.CtxDoc
    fieldsDoc names = PP.hsep [
          if length names == 1 then "field" else "fields"
        , PP.enumerate (map prettyForTrace names)
        ]
