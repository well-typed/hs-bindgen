-- | External binding annotations
--
-- This module should only be used within the @HsBindgen.IR@ hierarchy.  From
-- outside the @HsBindgen.IR@ hierarchy, "HsBindgen.IR.Pass" should be used.
--
-- Intended for unqualified import.
--
-- > import HsBindgen.IR.Pass.ExtBinding
module HsBindgen.IR.Pass.ExtBinding (
    -- * Associated type families
    PassExtBinding(..)
    -- * References to declarations
  , DeclRef(..)
  , RefId
  , refNameKind
  , refSourceName
  ) where

import HsBindgen.Imports
import HsBindgen.IR.C.Naming qualified as C
import HsBindgen.IR.Pass.Definition
import HsBindgen.IR.Pass.Id

{-------------------------------------------------------------------------------
  Associated type families
-------------------------------------------------------------------------------}

-- | External binding annotations vary across passes
class (
      Eq   (ExtBinding p)  -- For @Eq DeclKind@ in @DeclDB@ construction
    , Ord  (ExtBinding p)  -- For de-duplicating types
    , Show (ExtBinding p)  -- For debugging
    ) => PassExtBinding (p :: Pass) where

  -- | External binding specification
  --
  -- 1. Before
  --   'HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass.ResolveBindingSpecs',
  --   this is 'Void'.
  -- 2. After
  --   'HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass.ResolveBindingSpecs',
  --   this is 'ResolvedExtBinding'.
  type ExtBinding p :: Star
  type ExtBinding p = Void

  -- | The C declaration that the binding replaces
  --
  -- Name mangling gives that declaration no Haskell name. The binding refers
  -- to a Haskell type instead, in the module of its binding specification.
  extBindingDeclId :: Proxy p -> ExtBinding p -> C.DeclId
  default extBindingDeclId ::
       ExtBinding p ~ Void
    => Proxy p -> ExtBinding p -> C.DeclId
  extBindingDeclId _ = absurd

{-------------------------------------------------------------------------------
  References to declarations
-------------------------------------------------------------------------------}

-- | A reference from a C type to a declaration
--
-- A 'RefLocal' refers to a declaration without an external binding, and holds
-- its 'Id' in the current pass. Its Haskell name, if any, comes from the name
-- mangling of this @hs-bindgen@ run.
--
-- A 'RefExt' refers to a declaration that an external binding replaces, and
-- holds that binding. The binding gives the Haskell type that stands for the
-- declaration, and the module that exports that type.
--
-- 'ExtBinding' is 'Void' before
-- 'HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass.ResolveBindingSpecs', so
-- every reference is 'RefLocal' until then. That pass turns each reference to
-- a declaration with an external binding into 'RefExt'.
--
-- The binding is the first type parameter, so that 'fmap' and 'traverse' act
-- on the identifier of a 'RefLocal': a pass that renames declarations leaves
-- external bindings alone.
data DeclRef ext id =
    -- | A declaration without an external binding
    RefLocal id
    -- | A declaration that an external binding replaces
    --
    -- NOTE: the strictness annotation lets GHC see that this constructor is
    -- uninhabited while 'ExtBinding' is 'Void'.
  | RefExt !ext
  deriving stock (Eq, Ord, Show, Functor, Foldable, Traversable)

-- | A reference from a C type in pass @p@
type RefId p = DeclRef (ExtBinding p) (Id p)

-- | Name kind of the C name of the referenced declaration
refNameKind ::
     (PassId p, PassExtBinding p)
  => Proxy p -> RefId p -> C.NameKind
refNameKind p = \case
    RefLocal declId -> idNameKind p declId
    RefExt   ext    -> (extBindingDeclId p ext).name.kind

-- | Name of the referenced declaration as it appears in the C source, if any
refSourceName ::
     (PassId p, PassExtBinding p)
  => Proxy p -> RefId p -> Maybe C.DeclName
refSourceName p = \case
    RefLocal declId -> idSourceName p declId
    RefExt   ext    -> C.declIdSourceName (extBindingDeclId p ext)
