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
    , Example.F(..)
    , pattern Example.C
    , pattern Example.D
    , Example.G(..)
    , pattern Example.X
    , pattern Example.Y
    , pattern Example.R
    , pattern Example.S
    )
  where

import qualified HsBindgen.Runtime.CEnum as CEnum
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import qualified M
import Prelude ((<*>), Eq, Int, Read, Show, pure, type (~))

{-| __C declaration:__ @enum E@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 9:6@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
newtype E = E
  { unwrapE :: M.T
  }
  deriving stock (BG.Generic)

instance Marshal.StaticSize E where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance (ty ~ M.T) => BG.CompatHasField.HasField "unwrapE" E ty where

  hasField =
    \x0 ->
      (\y1 -> E {unwrapE = y1}, BG.getField @"unwrapE" x0)

instance (ty ~ M.T) => BG.HasField "unwrapE" (BG.Ptr E) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"unwrapE")

instance HasCField.HasCField E "unwrapE" where

  type CFieldType E "unwrapE" = M.T

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @enum F@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 13:6@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
newtype F = F
  { unwrapF :: M.U
  }
  deriving stock (Eq, BG.Generic)

instance Marshal.StaticSize F where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance (ty ~ M.U) => BG.CompatHasField.HasField "unwrapF" F ty where

  hasField =
    \x0 ->
      (\y1 -> F {unwrapF = y1}, BG.getField @"unwrapF" x0)

instance (ty ~ M.U) => BG.HasField "unwrapF" (BG.Ptr F) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"unwrapF")

instance HasCField.HasCField F "unwrapF" where

  type CFieldType F "unwrapF" = M.U

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @C@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 13:14@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
pattern C :: F
pattern C = F 0

{-| __C declaration:__ @D@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 13:17@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
pattern D :: F
pattern D = F 1

{-| __C declaration:__ @enum G@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 17:6@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
newtype G = G
  { unwrapG :: M.V
  }
  deriving stock (Eq, BG.Generic)

instance Marshal.StaticSize G where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw G where

  readRaw =
    \ptr0 ->
          pure G
      <*> Marshal.readRawByteOff ptr0 (0 :: Int)

instance Marshal.WriteRaw G where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          G unwrapG2 ->
            Marshal.writeRawByteOff ptr0 (0 :: Int) unwrapG2

deriving via Marshal.EquivStorable G instance BG.Storable G

deriving via M.V instance BG.Prim G

instance CEnum.CEnum G where

  type CEnumZ G = M.V

  toCEnum = G

  fromCEnum = BG.getField @"unwrapG"

  declaredValues =
    \_ ->
      CEnum.declaredValuesFromList [(1, BG.singleton "X"), (4, BG.singleton "Y")]

  showsUndeclared = CEnum.showsWrappedUndeclared "G"

  readPrecUndeclared =
    CEnum.readPrecWrappedUndeclared "G"

instance Show G where

  showsPrec = CEnum.shows

instance Read G where

  readPrec = CEnum.readPrec

  readList = BG.readListDefault

  readListPrec = BG.readListPrecDefault

instance (ty ~ M.V) => BG.CompatHasField.HasField "unwrapG" G ty where

  hasField =
    \x0 ->
      (\y1 -> G {unwrapG = y1}, BG.getField @"unwrapG" x0)

instance (ty ~ M.V) => BG.HasField "unwrapG" (BG.Ptr G) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"unwrapG")

instance HasCField.HasCField G "unwrapG" where

  type CFieldType G "unwrapG" = M.V

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @X@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 17:14@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
pattern X :: G
pattern X = G 1

{-| __C declaration:__ @Y@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 17:21@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
pattern Y :: G
pattern Y = G 4

{-| __C declaration:__ @R@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 22:1@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
pattern R :: M.U
pattern R = 0

{-| __C declaration:__ @S@

    __defined at:__ @binding-specs\/enum\/external_underlying.h 22:1@

    __exported by:__ @binding-specs\/enum\/external_underlying.h@
-}
pattern S :: M.U
pattern S = 1
