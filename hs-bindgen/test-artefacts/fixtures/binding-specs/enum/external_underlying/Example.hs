{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}

module Example
    ( Example.E(..)
    , pattern Example.A
    , pattern Example.B
    )
  where

import qualified HsBindgen.Runtime.CEnum as CEnum
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import qualified M
import Prelude ((<*>), Int, Read, Show, pure, type (~))

{-| __C declaration:__ @enum E@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 5:6@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
newtype E = E
  { unwrapE :: M.T
  }
  deriving stock (BG.Generic)

instance Marshal.StaticSize E where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw E where

  readRaw =
    \ptr0 ->
          pure E
      <*> Marshal.readRawByteOff ptr0 (0 :: Int)

instance Marshal.WriteRaw E where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          E unwrapE2 ->
            Marshal.writeRawByteOff ptr0 (0 :: Int) unwrapE2

deriving via Marshal.EquivStorable E instance BG.Storable E

deriving via M.T instance BG.Prim E

instance CEnum.CEnum E where

  type CEnumZ E = M.T

  toCEnum = E

  fromCEnum = BG.getField @"unwrapE"

  declaredValues =
    \_ ->
      CEnum.declaredValuesFromList [(0, BG.singleton "A"), (1, BG.singleton "B")]

  showsUndeclared = CEnum.showsWrappedUndeclared "E"

  readPrecUndeclared =
    CEnum.readPrecWrappedUndeclared "E"

  isDeclared = CEnum.seqIsDeclared

  mkDeclared = CEnum.seqMkDeclared

instance CEnum.SequentialCEnum E where

  minDeclaredValue = A

  maxDeclaredValue = B

instance Show E where

  showsPrec = CEnum.shows

instance Read E where

  readPrec = CEnum.readPrec

  readList = BG.readListDefault

  readListPrec = BG.readListPrecDefault

instance (ty ~ M.T) => BG.CompatHasField.HasField "unwrapE" E ty where

  hasField =
    \x0 ->
      (\y1 -> E {unwrapE = y1}, BG.getField @"unwrapE" x0)

instance (ty ~ M.T) => BG.HasField "unwrapE" (BG.Ptr E) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"unwrapE")

instance HasCField.HasCField E "unwrapE" where

  type CFieldType E "unwrapE" = M.T

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @A@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 5:14@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
pattern A :: E
pattern A = E 0

{-| __C declaration:__ @B@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 5:17@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
pattern B :: E
pattern B = E 1
