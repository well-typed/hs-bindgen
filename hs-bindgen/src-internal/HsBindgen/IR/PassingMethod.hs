module HsBindgen.IR.PassingMethod (
    PassingMethod (..)
  , ResPassingMethod (..)
  , isSerialized
  , isResSerialized
  , serializedFFIType
  , passingMethodFFIType
  , serializedArgInstances
  , serializedResInstances
  ) where

import Data.Proxy (Proxy (Proxy))
import Data.Set (Set)
import Data.Set qualified as Set

import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass (CoercePass (coercePass), IsPass)
import HsBindgen.IR.Pass.Types (CoercePassTypes (coercePassTypes),
                                PassTypes (Types))

-- | How a function argument or a non-@void@ result crosses the Haskell FFI
--
-- The Haskell FFI passes values of its built-in types directly. It cannot pass
-- union, struct, and complex values; we serialise them to or from a buffer and
-- pass them by address. An argument is passed as a pointer to it; a result
-- becomes an additional, last argument pointing to where the C wrapper stores
-- it.
--
-- See also 'HsBindgen.Backend.Hs.Translation.Function.functionDecs'.
data PassingMethod p =
    PassDirect Hs.FFIType
  | PassSerialized
      -- | Type of the pointer to the value, as it appears in the C wrapper and in
      -- the foreign import of the C wrapper
      (Types p)
      -- | Whether the pointed-to value is @const@-qualified
      Bool

deriving stock instance IsPass p => Show (PassingMethod p)
deriving stock instance IsPass p => Eq (PassingMethod p)

instance (
      CoercePassTypes p p'
    ) => CoercePass PassingMethod p p' where
  coercePass = \case
      PassDirect     t    -> PassDirect t
      PassSerialized ty x ->
        PassSerialized (coercePassTypes (Proxy @'(p, p')) ty) x

-- | How a function result is passed from C to Haskell
data ResPassingMethod p =
    -- | The function result is a @void@-like type
    --
    -- @'PassResVoid' _@ is /not/ the same as @'PassResNonVoid' ('PassDirect'
    -- _)@ when it comes to generating a C wrapper function for user-land CAPI.
    -- For the former, we do not generate a @return@ statement, while for the
    -- latter we do.
    PassResVoid Hs.FFIType
  | PassResNonVoid (PassingMethod p)

deriving stock instance IsPass p => Show (ResPassingMethod p)
deriving stock instance IsPass p => Eq (ResPassingMethod p)

instance (
      CoercePassTypes p p'
    ) => CoercePass ResPassingMethod p p' where
  coercePass = \case
      PassResVoid x    -> PassResVoid x
      PassResNonVoid x -> PassResNonVoid (coercePass x)

-- | Is the value serialised?
isSerialized :: PassingMethod p -> Maybe Bool
isSerialized = \case
    PassDirect{}       -> Nothing
    PassSerialized _ b -> Just b

-- | Is the result serialised?
isResSerialized :: ResPassingMethod p -> Maybe Bool
isResSerialized = \case
    PassResVoid{}    -> Nothing
    PassResNonVoid x -> isSerialized x

-- | FFI type of a serialised value
serializedFFIType :: Hs.FFIType
serializedFFIType = Hs.FFIPtrVoid

-- | Instances of the type of a serialised argument: the constraints of
-- 'HsBindgen.Runtime.Marshal.with', which writes it to a buffer
serializedArgInstances :: Set Inst.TypeClass
serializedArgInstances = Set.fromList [Inst.StaticSize, Inst.WriteRaw]

-- | Instances of the type of a serialised result: the constraints of
-- 'HsBindgen.Runtime.Support.allocaAndReadRaw', which reads it from a buffer
serializedResInstances :: Set Inst.TypeClass
serializedResInstances = Set.fromList [Inst.StaticSize, Inst.ReadRaw]

-- | FFI type of a value in the foreign import of the C wrapper
passingMethodFFIType :: PassingMethod p -> Hs.FFIType
passingMethodFFIType = \case
    PassDirect     t -> t
    PassSerialized{} -> serializedFFIType
