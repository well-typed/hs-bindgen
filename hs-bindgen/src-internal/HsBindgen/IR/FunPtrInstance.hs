-- | The @ToFunPtr@ and @FromFunPtr@ instances to generate
--
-- Intended for unqualified import.
module HsBindgen.IR.FunPtrInstance (
    FunPtrInstance(..)
  , FunPtrHead(..)
  , FunPtrNewtype(..)
  , funPtrNewtypeIdent
  , funPtrNewtypeType
  , FunPtrArg(..)
  , FunPtrRes(..)
  ) where

import HsBindgen.Frontend.Pass.MangleNames.IsPass (NewtypeNames)
import HsBindgen.IR.FunSig
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Translation (DeclIdPair (..))

-- | A pair of @ToFunPtr@ and @FromFunPtr@ instances to generate, with their
-- @"wrapper"@ and @"dynamic"@ imports
--
-- All arguments and the result are passed directly: the imports pass FFI
-- types only.
data FunPtrInstance = FunPtrInstance {
      head :: FunPtrHead
    , sig  :: FunSig FunPtrArg FunPtrRes
    }
  deriving stock (Show, Eq)

-- | What the instances are for
data FunPtrHead =
    -- | The function type itself: @instance ToFunPtr (T -> IO ())@
    HeadFunType
    -- | A newtype around the function type: @instance ToFunPtr F@
  | HeadNewtype FunPtrNewtype NewtypeNames
  deriving stock (Show, Eq, Ord)

-- | The newtype of a typedef, or its auxiliary newtype
--
-- A 'FunPtrHead' names one around a function type; the backend also names
-- with it the newtype of a typedef of any other type.
data FunPtrNewtype =
    -- | The newtype of the typedef itself (@typedef void F(T)@)
    NewtypeTypedef DeclIdPair
    -- | The @_Aux@ newtype of a typedef of a pointer to a function type
    -- (@typedef void (*F)(T)@)
  | NewtypeAux Hs.Identifier
  deriving stock (Show, Eq, Ord)

funPtrNewtypeIdent :: FunPtrNewtype -> Hs.Identifier
funPtrNewtypeIdent = \case
    NewtypeTypedef pair  -> pair.hsIdent
    NewtypeAux     ident -> ident

funPtrNewtypeType :: FunPtrNewtype -> Hs.Type
funPtrNewtypeType = \case
    NewtypeTypedef pair  -> Hs.TypRef pair
    NewtypeAux     ident -> Hs.TypAux ident

-- | An argument of the function type
data FunPtrArg = FunPtrArg {
      -- | Translated in context @FunArg@
      hs  :: Hs.Type
    , ffi :: Hs.FFIType
    }
  deriving stock (Show, Eq)

-- | The result of the function type
data FunPtrRes = FunPtrRes {
      -- | Translated in context @FunRes@
      hs  :: Hs.Type
      -- | Always in 'IO': 'Hs.FFIResIOUnit' or 'Hs.FFIResIO'
    , ffi :: Hs.FFIResType
    }
  deriving stock (Show, Eq)
