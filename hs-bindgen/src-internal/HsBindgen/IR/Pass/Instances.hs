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
    ) => PassInstances (p :: Pass) where

  -- | Instance annotation
  --
  -- For a type, the instances of the generated Haskell type; for a field or a
  -- global, the instances its accessors or its getter need.
  --
  -- 1. Before
  --   'HsBindgen.Frontend.Pass.ResolveInstances.IsPass.ResolveInstances',
  --   this is 'InstancesNotResolved'.
  -- 2. After
  --   'HsBindgen.Frontend.Pass.ResolveInstances.IsPass.ResolveInstances',
  --   this is @'Set' 'HsBindgen.Instances.TypeClass'@.
  type Instances p :: Star
  type Instances p = InstancesNotResolved

{-------------------------------------------------------------------------------
  Defaults
-------------------------------------------------------------------------------}

-- | Instances are not resolved yet
data InstancesNotResolved = InstancesNotResolved
  deriving stock (Eq, Ord, Show)
