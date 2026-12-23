-- | Forget 'Ann'otations and coerce the remainder
module HsBindgen.Frontend.Pass.ReparseMacroExpansions.ForgetAnn (
    ForgetAnn (forgetAnn)
  , coerceNonMacroType
  ) where

import Data.Bifunctor (bimap)

import HsBindgen.Frontend.Pass.PrepareReparse.IsPass
import HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass (ReparseMacroExpansions)
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass

{-------------------------------------------------------------------------------
  Class
-------------------------------------------------------------------------------}

type In  = PrepareReparse

-- | Forget 'Ann'otations and coerce the remainder
--
-- When a declaration is not reparsed (because it does not contain any macro
-- expansions), we simply want to coerce the declaration to the next pass
-- parameter. Before we can coerce, we also have to forget 'Ann'otations.
class ForgetAnn a where
  forgetAnn :: a In -> a ReparseMacroExpansions

{-------------------------------------------------------------------------------
  Instances
-------------------------------------------------------------------------------}

instance ForgetAnn C.RegularField where
  forgetAnn field = C.RegularField{
          typ       = coercePass field.typ
        , accessors = InstancesNotResolved
        , ann       = NoAnn
        , offset    = field.offset
        , width     = field.width
        , size      = field.size
        , availability = field.availability
        , info      = coercePass field.info
        }

instance ForgetAnn C.IndirectField where
  forgetAnn field = C.IndirectField{
          typ       = coercePass field.typ
        , accessors = InstancesNotResolved
        , ann       = NoAnn
        , offset    = field.offset
        , width     = field.width
        , size      = field.size
        , availability = field.availability
        , path      = fmap coercePass field.path
        , info      = coercePass field.info
        }

instance ForgetAnn C.Typedef where
  forgetAnn typedef = C.Typedef{
          typ = coercePass typedef.typ
        , alignment = typedef.alignment
        , instances = InstancesNotResolved
        , ann = NoAnn
        }

instance ForgetAnn C.Function where
  forgetAnn fun = C.Function{
          sig   = bimap coercePass coercePass fun.sig
        , attrs = fun.attrs
        , ann   = NoAnn
        }

instance ForgetAnn C.Global where
  forgetAnn global = C.Global {
        typ = coercePass global.typ
      , instances = InstancesNotResolved
      , ann = NoAnn
      }

{-------------------------------------------------------------------------------
  Coerce
-------------------------------------------------------------------------------}

-- | Coerce a 'C.Type' from 'PrepareReparse' to 'ReparseMacroExpansions' (no
-- 'TypeMacro' present).
coerceNonMacroType ::
     C.Type PrepareReparse
  -> C.Type ReparseMacroExpansions
coerceNonMacroType = coercePass
