module HsBindgen.Frontend.Pass.TranslateTypes.TranslatedMacro (
    TranslatedMacro (..)
  , TranslatedMacroType (..)
  ) where

import HsBindgen.Frontend.Analysis.DeclUseGraph (Dependency)
import HsBindgen.Frontend.MacroFallback
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass
import HsBindgen.IR.Translation

{-------------------------------------------------------------------------------
  Translated macros
-------------------------------------------------------------------------------}

data TranslatedMacro p l =
    TMacroType  (TranslatedMacroType p)
  | TMacroValue (TypecheckedMacroValue l p)
  | TMacroRaw   FallbackMacro

data TranslatedMacroType p = TranslatedMacroType {
      typ       :: Hs.Type
      -- | The declarations the body of the macro refers to, with the Haskell
      -- names 'typ' refers to them by, and the labels of the edges to them
    , refs      :: [(DeclIdPair, Dependency)]
    , ffiType   :: Maybe Hs.FFIType
    , instances :: Instances p
    , ann       :: Ann "TranslatedMacroType" p
    }

deriving stock instance IsPass p => Show (TranslatedMacro p l)
deriving stock instance IsPass p => Show (TranslatedMacroType p)

deriving stock instance IsPass p => Eq (TranslatedMacro p l)
deriving stock instance IsPass p => Eq (TranslatedMacroType p)

{-------------------------------------------------------------------------------
  CoercePass for TranslatedMacro (parametric; applies to any passes p, p')
-------------------------------------------------------------------------------}

instance (
      CoercePassId p p'
    , Instances p ~ Instances p'
    , Ann "TranslatedMacroType" p ~ Ann "TranslatedMacroType" p'
    ) => CoercePassParam TranslatedMacro p p' where
  coercePassParam = \case
    TMacroType  typ -> TMacroType  (coercePass typ)
    TMacroValue val -> TMacroValue (coercePass val)
    TMacroRaw   raw -> TMacroRaw   raw

instance (
      Instances p ~ Instances p'
    , Ann "TranslatedMacroType" p ~ Ann "TranslatedMacroType" p'
    ) => CoercePass TranslatedMacroType p p' where
  coercePass mac =
    TranslatedMacroType{
        typ       = mac.typ
      , refs      = mac.refs
      , ffiType   = mac.ffiType
      , instances = mac.instances
      , ann       = mac.ann
      }
