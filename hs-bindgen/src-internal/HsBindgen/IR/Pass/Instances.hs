-- | Instance annotations
--
-- This module should only be used within the @HsBindgen.IR@ hierarchy. From
-- outside the @HsBindgen.IR@ hierarchy, "HsBindgen.IR.Pass" should be used.
--
-- Intended for unqualified import.
--
-- > import HsBindgen.IR.Pass.Instances
module HsBindgen.IR.Pass.Instances (
    -- * Associated type families
    PassInstances(..)
  , ValueAccessors(..)
    -- * Defaults
  , InstancesNotResolved(..)
  ) where

import HsBindgen.Imports
import HsBindgen.IR.Pass.Definition

{-------------------------------------------------------------------------------
  Associated type families
-------------------------------------------------------------------------------}

-- | Instance annotations vary across passes
class (
      Eq   (Instances p)
    , Show (Instances p)  -- For debugging
    , Eq   (FieldAccessors p)
    , Show (FieldAccessors p)  -- For debugging
    ) => PassInstances (p :: Pass) where

  -- | Instance annotation
  --
  -- For a type, the instances of the generated Haskell type; for a global, the
  -- instances its getter needs.
  --
  -- 1. Before
  --   'HsBindgen.Frontend.Pass.ResolveInstances.IsPass.ResolveInstances',
  --   this is 'InstancesNotResolved'.
  -- 2. After
  --   'HsBindgen.Frontend.Pass.ResolveInstances.IsPass.ResolveInstances',
  --   this is @'Set' 'HsBindgen.Instances.TypeClass'@.
  type Instances p :: Star
  type Instances p = InstancesNotResolved

  -- | Field annotation: whether we generate the value accessors of a field
  --
  -- 1. Before
  --   'HsBindgen.Frontend.Pass.ResolveInstances.IsPass.ResolveInstances',
  --   this is 'InstancesNotResolved'.
  -- 2. After
  --   'HsBindgen.Frontend.Pass.ResolveInstances.IsPass.ResolveInstances',
  --   this is 'ValueAccessors'.
  type FieldAccessors p :: Star
  type FieldAccessors p = InstancesNotResolved

-- | Whether we generate the value accessors of a field: its @HasField@ and
-- @HasFieldCompat@ instances
--
-- The pointer accessors (@HasFieldPtr@, @HasCField@, @HasCBitfield@) need no
-- instances of the field type, and so, they are decided per type.
data ValueAccessors =
    HasValueAccessors
    -- | The field type lacks the instances that the value accessors need
  | NoValueAccessors
  deriving stock (Eq, Ord, Show)

{-------------------------------------------------------------------------------
  Defaults
-------------------------------------------------------------------------------}

-- | Instances are not resolved yet
data InstancesNotResolved = InstancesNotResolved
  deriving stock (Eq, Ord, Show)
