{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}

module Example
    ( Example.Sym(..)
    )
  where

import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import Prelude (Bounded, Enum, Eq, Integral, Num, Ord, Read, Real, Show, type (~))

{-| __C declaration:__ @sym@

    __defined at:__ @binding-specs\/rep\/typedef_constructor\/typedef_constructor.h 1:14@

    __exported by:__ @binding-specs\/rep\/typedef_constructor\/typedef_constructor.h@
-}
newtype Sym = MkSym
  { unwrapSym :: BG.CChar
  }
  deriving stock (Eq, BG.Generic, Ord, Read, Show)
  deriving newtype
    ( BG.Bitfield
    , BG.Bits
    , Bounded
    , Enum
    , BG.FiniteBits
    , BG.HasFFIType
    , Integral
    , BG.Ix
    , Num
    , BG.Prim
    , Marshal.ReadRaw
    , Real
    , Marshal.StaticSize
    , BG.Storable
    , Marshal.WriteRaw
    )

instance (ty ~ BG.CChar) => BG.CompatHasField.HasField "unwrapSym" Sym ty where

  hasField =
    \x0 ->
      (\y1 ->
         MkSym {unwrapSym = y1}, BG.getField @"unwrapSym" x0)

instance ( ty ~ BG.CChar
         ) => BG.HasField "unwrapSym" (BG.Ptr Sym) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"unwrapSym")

instance HasCField.HasCField Sym "unwrapSym" where

  type CFieldType Sym "unwrapSym" = BG.CChar

  offset# = \_ -> \_ -> 0
