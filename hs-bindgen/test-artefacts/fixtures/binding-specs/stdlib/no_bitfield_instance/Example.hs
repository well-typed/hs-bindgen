{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Example
    ( Example.Baz(..)
    , Example.S(..)
    , Example.U(..)
    , Example.SA_anon'a(..)
    , Example.SA(..)
    , Example.UA_anon'a(..)
    , Example.UA(..)
    , Example.SUS_anon'y_anon'a(..)
    , Example.SUS_anon'y(..)
    , Example.SUS(..)
    , Example.T(..)
    , Example.W(..)
    )
  where

import qualified HsBindgen.Runtime.BitfieldPtr as BitfieldPtr
import qualified HsBindgen.Runtime.HasCBitfield as HasCBitfield
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.LibC
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import qualified HsBindgen.Runtime.Union as Union
import Prelude ((<*>), (>>), Enum, Eq, Int, Num, Ord, Read, Real, Show, pure, type (~))

{-| __C declaration:__ @Baz@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 7:16@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
newtype Baz = Baz
  { unwrapBaz :: HsBindgen.Runtime.LibC.CTime
  }
  deriving stock (Eq, BG.Generic, Ord, Read, Show)
  deriving newtype
    ( Enum
    , BG.HasFFIType
    , Num
    , Marshal.ReadRaw
    , Real
    , Marshal.StaticSize
    , BG.Storable
    , Marshal.WriteRaw
    )

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.CompatHasField.HasField "unwrapBaz" Baz ty where

  hasField =
    \x0 ->
      (\y1 ->
         Baz {unwrapBaz = y1}, BG.getField @"unwrapBaz" x0)

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "unwrapBaz" (BG.Ptr Baz) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"unwrapBaz")

instance HasCField.HasCField Baz "unwrapBaz" where

  type CFieldType Baz "unwrapBaz" =
    HsBindgen.Runtime.LibC.CTime

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct S@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 9:8@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
data S = S
  { s_a :: HsBindgen.Runtime.LibC.CTime
    {- ^ __C declaration:__ @a@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 9:19@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  , s_b :: Baz
    {- ^ __C declaration:__ @b@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 9:30@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  , s_c :: BG.CUInt
    {- ^ __C declaration:__ @c@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 9:50@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize S where

  staticSizeOf = \_ -> (8 :: Int)

  staticAlignment = \_ -> (8 :: Int)

{-| __C declaration:__ @a@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 9:19@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.CompatHasField.HasField "s_a" S ty where

  hasField =
    \x0 ->
      ( \y1 ->
          S {s_a = y1, s_b = BG.getField @"s_b" x0, s_c = BG.getField @"s_c" x0}
      , BG.getField @"s_a" x0
      )

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "s_a" (BG.Ptr S) (BitfieldPtr.BitfieldPtr ty) where

  getField = HasCBitfield.toPtr (BG.Proxy @"s_a")

instance HasCBitfield.HasCBitfield S "s_a" where

  type CBitfieldType S "s_a" =
    HsBindgen.Runtime.LibC.CTime

  bitfieldOffset# = \_ -> \_ -> 0

  bitfieldWidth# = \_ -> \_ -> 3

{-| __C declaration:__ @b@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 9:30@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ Baz) => BG.CompatHasField.HasField "s_b" S ty where

  hasField =
    \x0 ->
      ( \y1 ->
          S {s_b = y1, s_a = BG.getField @"s_a" x0, s_c = BG.getField @"s_c" x0}
      , BG.getField @"s_b" x0
      )

instance ( ty ~ Baz
         ) => BG.HasField "s_b" (BG.Ptr S) (BitfieldPtr.BitfieldPtr ty) where

  getField = HasCBitfield.toPtr (BG.Proxy @"s_b")

instance HasCBitfield.HasCBitfield S "s_b" where

  type CBitfieldType S "s_b" = Baz

  bitfieldOffset# = \_ -> \_ -> 3

  bitfieldWidth# = \_ -> \_ -> 4

{-| __C declaration:__ @c@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 9:50@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CUInt) => BG.CompatHasField.HasField "s_c" S ty where

  hasField =
    \x0 ->
      ( \y1 ->
          S {s_c = y1, s_a = BG.getField @"s_a" x0, s_b = BG.getField @"s_b" x0}
      , BG.getField @"s_c" x0
      )

instance ( ty ~ BG.CUInt
         ) => BG.HasField "s_c" (BG.Ptr S) (BitfieldPtr.BitfieldPtr ty) where

  getField = HasCBitfield.toPtr (BG.Proxy @"s_c")

instance HasCBitfield.HasCBitfield S "s_c" where

  type CBitfieldType S "s_c" = BG.CUInt

  bitfieldOffset# = \_ -> \_ -> 7

  bitfieldWidth# = \_ -> \_ -> 5

{-| __C declaration:__ @union U@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 10:8@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
newtype U = U
  { unwrapU :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 8 8 instance Marshal.StaticSize U

deriving via BG.SizedByteArray 8 8 instance Marshal.ReadRaw U

deriving via BG.SizedByteArray 8 8 instance Marshal.WriteRaw U

deriving via Marshal.EquivStorable U instance BG.Storable U

deriving via BG.SizedByteArray 8 8 instance Union.IsUnion U

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "u_a" (BG.Ptr U) (BitfieldPtr.BitfieldPtr ty) where

  getField = HasCBitfield.toPtr (BG.Proxy @"u_a")

instance HasCBitfield.HasCBitfield U "u_a" where

  type CBitfieldType U "u_a" =
    HsBindgen.Runtime.LibC.CTime

  bitfieldOffset# = \_ -> \_ -> 0

  bitfieldWidth# = \_ -> \_ -> 3

{-| __C declaration:__ @d@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 10:33@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ HsBindgen.Runtime.LibC.CTime) => BG.HasField "u_d" U ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @d@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 10:33@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.CompatHasField.HasField "u_d" U ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"u_d" x0)

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "u_d" (BG.Ptr U) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"u_d")

instance HasCField.HasCField U "u_d" where

  type CFieldType U "u_d" =
    HsBindgen.Runtime.LibC.CTime

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @c@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 10:49@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CUInt) => BG.HasField "u_c" U ty where

  getField = BG.getUnionPayloadBits 0 5

{-| __C declaration:__ @c@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 10:49@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CUInt) => BG.CompatHasField.HasField "u_c" U ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayloadBits 0 5 y1 x0, BG.getField @"u_c" x0)

instance ( ty ~ BG.CUInt
         ) => BG.HasField "u_c" (BG.Ptr U) (BitfieldPtr.BitfieldPtr ty) where

  getField = HasCBitfield.toPtr (BG.Proxy @"u_c")

instance HasCBitfield.HasCBitfield U "u_c" where

  type CBitfieldType U "u_c" = BG.CUInt

  bitfieldOffset# = \_ -> \_ -> 0

  bitfieldWidth# = \_ -> \_ -> 5

{-| __C declaration:__ @union \@SA_anon\'a@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:21@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
newtype SA_anon'a = SA_anon'a
  { unwrapSA_anon'a :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 8 8 instance Marshal.StaticSize SA_anon'a

deriving via BG.SizedByteArray 8 8 instance Marshal.ReadRaw SA_anon'a

deriving via BG.SizedByteArray 8 8 instance Marshal.WriteRaw SA_anon'a

deriving via Marshal.EquivStorable SA_anon'a instance BG.Storable SA_anon'a

deriving via BG.SizedByteArray 8 8 instance Union.IsUnion SA_anon'a

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "sA_anon'a_a" (BG.Ptr SA_anon'a) (BitfieldPtr.BitfieldPtr ty) where

  getField =
    HasCBitfield.toPtr (BG.Proxy @"sA_anon'a_a")

instance HasCBitfield.HasCBitfield SA_anon'a "sA_anon'a_a" where

  type CBitfieldType SA_anon'a "sA_anon'a_a" =
    HsBindgen.Runtime.LibC.CTime

  bitfieldOffset# = \_ -> \_ -> 0

  bitfieldWidth# = \_ -> \_ -> 3

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:48@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "sA_anon'a_y" SA_anon'a ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:48@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "sA_anon'a_y" SA_anon'a ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"sA_anon'a_y" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "sA_anon'a_y" (BG.Ptr SA_anon'a) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"sA_anon'a_y")

instance HasCField.HasCField SA_anon'a "sA_anon'a_y" where

  type CFieldType SA_anon'a "sA_anon'a_y" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct SA@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:8@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
data SA = SA
  { sA_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:18@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  , sA_anon'a :: SA_anon'a
    {- ^ __C declaration:__ @anon\'a@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:21@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  }
  deriving stock (BG.Generic)

instance Marshal.StaticSize SA where

  staticSizeOf = \_ -> (16 :: Int)

  staticAlignment = \_ -> (8 :: Int)

instance Marshal.ReadRaw SA where

  readRaw =
    \ptr0 ->
          pure SA
      <*> HasCField.readRaw (BG.Proxy @"sA_x") ptr0
      <*> HasCField.readRaw (BG.Proxy @"sA_anon'a") ptr0

instance Marshal.WriteRaw SA where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          SA sA_x2 sA_anon'a3 ->
               HasCField.writeRaw (BG.Proxy @"sA_x") ptr0 sA_x2
            >> HasCField.writeRaw (BG.Proxy @"sA_anon'a") ptr0 sA_anon'a3

deriving via Marshal.EquivStorable SA instance BG.Storable SA

deriving via Struct.IsStructViaReadRaw SA instance Struct.IsStruct SA

{-| __C declaration:__ @x@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:18@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.CompatHasField.HasField "sA_x" SA ty where

  hasField =
    \x0 ->
      ( \y1 ->
          SA {sA_x = y1, sA_anon'a = BG.getField @"sA_anon'a" x0}
      , BG.getField @"sA_x" x0
      )

instance (ty ~ BG.CInt) => BG.HasField "sA_x" (BG.Ptr SA) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"sA_x")

instance HasCField.HasCField SA "sA_x" where

  type CFieldType SA "sA_x" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @anon\'a@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:21@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ SA_anon'a) => BG.CompatHasField.HasField "sA_anon'a" SA ty where

  hasField =
    \x0 ->
      ( \y1 ->
          SA {sA_anon'a = y1, sA_x = BG.getField @"sA_x" x0}
      , BG.getField @"sA_anon'a" x0
      )

instance ( ty ~ SA_anon'a
         ) => BG.HasField "sA_anon'a" (BG.Ptr SA) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"sA_anon'a")

instance HasCField.HasCField SA "sA_anon'a" where

  type CFieldType SA "sA_anon'a" = SA_anon'a

  offset# = \_ -> \_ -> 8

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "sA_a" (BG.Ptr SA) (BitfieldPtr.BitfieldPtr ty) where

  getField = HasCBitfield.toPtr (BG.Proxy @"sA_a")

instance HasCBitfield.HasCBitfield SA "sA_a" where

  type CBitfieldType SA "sA_a" =
    HsBindgen.Runtime.LibC.CTime

  bitfieldOffset# = \_ -> \_ -> 64

  bitfieldWidth# = \_ -> \_ -> 3

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:48@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "sA_y" SA ty where

  getField =
    \x0 ->
      BG.getField @"sA_anon'a_y" (BG.getField @"sA_anon'a" x0)

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 13:48@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.CompatHasField.HasField "sA_y" SA ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"sA_anon'a" x0 (\z2 ->
                                                           BG.CompatHasField.setField @"sA_anon'a_y" z2 y1)
      , BG.getField @"sA_y" x0
      )

instance (ty ~ BG.CInt) => BG.HasField "sA_y" (BG.Ptr SA) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"sA_y")

instance HasCField.HasCField SA "sA_y" where

  type CFieldType SA "sA_y" = BG.CInt

  offset# = \_ -> \_ -> 8

{-| __C declaration:__ @struct \@UA_anon\'a@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 14:21@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
data UA_anon'a = UA_anon'a
  { uA_anon'a_a :: HsBindgen.Runtime.LibC.CTime
    {- ^ __C declaration:__ @a@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 14:37@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  , uA_anon'a_y :: BG.CInt
    {- ^ __C declaration:__ @y@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 14:48@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize UA_anon'a where

  staticSizeOf = \_ -> (8 :: Int)

  staticAlignment = \_ -> (8 :: Int)

{-| __C declaration:__ @a@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 14:37@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.CompatHasField.HasField "uA_anon'a_a" UA_anon'a ty where

  hasField =
    \x0 ->
      ( \y1 ->
          UA_anon'a {uA_anon'a_a = y1, uA_anon'a_y = BG.getField @"uA_anon'a_y" x0}
      , BG.getField @"uA_anon'a_a" x0
      )

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "uA_anon'a_a" (BG.Ptr UA_anon'a) (BitfieldPtr.BitfieldPtr ty) where

  getField =
    HasCBitfield.toPtr (BG.Proxy @"uA_anon'a_a")

instance HasCBitfield.HasCBitfield UA_anon'a "uA_anon'a_a" where

  type CBitfieldType UA_anon'a "uA_anon'a_a" =
    HsBindgen.Runtime.LibC.CTime

  bitfieldOffset# = \_ -> \_ -> 0

  bitfieldWidth# = \_ -> \_ -> 3

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 14:48@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "uA_anon'a_y" UA_anon'a ty where

  hasField =
    \x0 ->
      ( \y1 ->
          UA_anon'a {uA_anon'a_y = y1, uA_anon'a_a = BG.getField @"uA_anon'a_a" x0}
      , BG.getField @"uA_anon'a_y" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "uA_anon'a_y" (BG.Ptr UA_anon'a) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"uA_anon'a_y")

instance HasCField.HasCField UA_anon'a "uA_anon'a_y" where

  type CFieldType UA_anon'a "uA_anon'a_y" = BG.CInt

  offset# = \_ -> \_ -> 4

{-| __C declaration:__ @union UA@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 14:8@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
newtype UA = UA
  { unwrapUA :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 8 8 instance Marshal.StaticSize UA

deriving via BG.SizedByteArray 8 8 instance Marshal.ReadRaw UA

deriving via BG.SizedByteArray 8 8 instance Marshal.WriteRaw UA

deriving via Marshal.EquivStorable UA instance BG.Storable UA

deriving via BG.SizedByteArray 8 8 instance Union.IsUnion UA

{-| __C declaration:__ @x@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 14:18@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "uA_x" UA ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @x@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 14:18@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.CompatHasField.HasField "uA_x" UA ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"uA_x" x0)

instance (ty ~ BG.CInt) => BG.HasField "uA_x" (BG.Ptr UA) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"uA_x")

instance HasCField.HasCField UA "uA_x" where

  type CFieldType UA "uA_x" = BG.CInt

  offset# = \_ -> \_ -> 0

instance ( ty ~ UA_anon'a
         ) => BG.HasField "uA_anon'a" (BG.Ptr UA) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"uA_anon'a")

instance HasCField.HasCField UA "uA_anon'a" where

  type CFieldType UA "uA_anon'a" = UA_anon'a

  offset# = \_ -> \_ -> 0

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "uA_a" (BG.Ptr UA) (BitfieldPtr.BitfieldPtr ty) where

  getField = HasCBitfield.toPtr (BG.Proxy @"uA_a")

instance HasCBitfield.HasCBitfield UA "uA_a" where

  type CBitfieldType UA "uA_a" =
    HsBindgen.Runtime.LibC.CTime

  bitfieldOffset# = \_ -> \_ -> 0

  bitfieldWidth# = \_ -> \_ -> 3

instance (ty ~ BG.CInt) => BG.HasField "uA_y" (BG.Ptr UA) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"uA_y")

instance HasCField.HasCField UA "uA_y" where

  type CFieldType UA "uA_y" = BG.CInt

  offset# = \_ -> \_ -> 4

{-| __C declaration:__ @struct \@SUS_anon\'y_anon\'a@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:37@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
data SUS_anon'y_anon'a = SUS_anon'y_anon'a
  { sUS_anon'y_anon'a_a :: HsBindgen.Runtime.LibC.CTime
    {- ^ __C declaration:__ @a@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:53@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize SUS_anon'y_anon'a where

  staticSizeOf = \_ -> (8 :: Int)

  staticAlignment = \_ -> (8 :: Int)

{-| __C declaration:__ @a@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:53@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.CompatHasField.HasField "sUS_anon'y_anon'a_a" SUS_anon'y_anon'a ty where

  hasField =
    \x0 ->
      ( \y1 -> SUS_anon'y_anon'a {sUS_anon'y_anon'a_a = y1}
      , BG.getField @"sUS_anon'y_anon'a_a" x0
      )

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "sUS_anon'y_anon'a_a" (BG.Ptr SUS_anon'y_anon'a) (BitfieldPtr.BitfieldPtr ty) where

  getField =
    HasCBitfield.toPtr (BG.Proxy @"sUS_anon'y_anon'a_a")

instance HasCBitfield.HasCBitfield SUS_anon'y_anon'a "sUS_anon'y_anon'a_a" where

  type CBitfieldType SUS_anon'y_anon'a "sUS_anon'y_anon'a_a" =
    HsBindgen.Runtime.LibC.CTime

  bitfieldOffset# = \_ -> \_ -> 0

  bitfieldWidth# = \_ -> \_ -> 3

{-| __C declaration:__ @union \@SUS_anon\'y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:21@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
newtype SUS_anon'y = SUS_anon'y
  { unwrapSUS_anon'y :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 8 8 instance Marshal.StaticSize SUS_anon'y

deriving via BG.SizedByteArray 8 8 instance Marshal.ReadRaw SUS_anon'y

deriving via BG.SizedByteArray 8 8 instance Marshal.WriteRaw SUS_anon'y

deriving via Marshal.EquivStorable SUS_anon'y instance BG.Storable SUS_anon'y

deriving via BG.SizedByteArray 8 8 instance Union.IsUnion SUS_anon'y

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:34@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "sUS_anon'y_y" SUS_anon'y ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:34@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "sUS_anon'y_y" SUS_anon'y ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"sUS_anon'y_y" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "sUS_anon'y_y" (BG.Ptr SUS_anon'y) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"sUS_anon'y_y")

instance HasCField.HasCField SUS_anon'y "sUS_anon'y_y" where

  type CFieldType SUS_anon'y "sUS_anon'y_y" = BG.CInt

  offset# = \_ -> \_ -> 0

instance ( ty ~ SUS_anon'y_anon'a
         ) => BG.HasField "sUS_anon'y_anon'a" (BG.Ptr SUS_anon'y) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"sUS_anon'y_anon'a")

instance HasCField.HasCField SUS_anon'y "sUS_anon'y_anon'a" where

  type CFieldType SUS_anon'y "sUS_anon'y_anon'a" =
    SUS_anon'y_anon'a

  offset# = \_ -> \_ -> 0

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "sUS_anon'y_a" (BG.Ptr SUS_anon'y) (BitfieldPtr.BitfieldPtr ty) where

  getField =
    HasCBitfield.toPtr (BG.Proxy @"sUS_anon'y_a")

instance HasCBitfield.HasCBitfield SUS_anon'y "sUS_anon'y_a" where

  type CBitfieldType SUS_anon'y "sUS_anon'y_a" =
    HsBindgen.Runtime.LibC.CTime

  bitfieldOffset# = \_ -> \_ -> 0

  bitfieldWidth# = \_ -> \_ -> 3

{-| __C declaration:__ @struct SUS@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:8@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
data SUS = SUS
  { sUS_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:18@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  , sUS_anon'y :: SUS_anon'y
    {- ^ __C declaration:__ @anon\'y@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:21@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  }
  deriving stock (BG.Generic)

instance Marshal.StaticSize SUS where

  staticSizeOf = \_ -> (16 :: Int)

  staticAlignment = \_ -> (8 :: Int)

instance Marshal.ReadRaw SUS where

  readRaw =
    \ptr0 ->
          pure SUS
      <*> HasCField.readRaw (BG.Proxy @"sUS_x") ptr0
      <*> HasCField.readRaw (BG.Proxy @"sUS_anon'y") ptr0

instance Marshal.WriteRaw SUS where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          SUS sUS_x2 sUS_anon'y3 ->
               HasCField.writeRaw (BG.Proxy @"sUS_x") ptr0 sUS_x2
            >> HasCField.writeRaw (BG.Proxy @"sUS_anon'y") ptr0 sUS_anon'y3

deriving via Marshal.EquivStorable SUS instance BG.Storable SUS

deriving via Struct.IsStructViaReadRaw SUS instance Struct.IsStruct SUS

{-| __C declaration:__ @x@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:18@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.CompatHasField.HasField "sUS_x" SUS ty where

  hasField =
    \x0 ->
      ( \y1 ->
          SUS {sUS_x = y1, sUS_anon'y = BG.getField @"sUS_anon'y" x0}
      , BG.getField @"sUS_x" x0
      )

instance (ty ~ BG.CInt) => BG.HasField "sUS_x" (BG.Ptr SUS) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"sUS_x")

instance HasCField.HasCField SUS "sUS_x" where

  type CFieldType SUS "sUS_x" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @anon\'y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:21@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance ( ty ~ SUS_anon'y
         ) => BG.CompatHasField.HasField "sUS_anon'y" SUS ty where

  hasField =
    \x0 ->
      ( \y1 ->
          SUS {sUS_anon'y = y1, sUS_x = BG.getField @"sUS_x" x0}
      , BG.getField @"sUS_anon'y" x0
      )

instance ( ty ~ SUS_anon'y
         ) => BG.HasField "sUS_anon'y" (BG.Ptr SUS) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"sUS_anon'y")

instance HasCField.HasCField SUS "sUS_anon'y" where

  type CFieldType SUS "sUS_anon'y" = SUS_anon'y

  offset# = \_ -> \_ -> 8

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:34@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "sUS_y" SUS ty where

  getField =
    \x0 ->
      BG.getField @"sUS_anon'y_y" (BG.getField @"sUS_anon'y" x0)

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 15:34@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.CompatHasField.HasField "sUS_y" SUS ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"sUS_anon'y" x0 (\z2 ->
                                                            BG.CompatHasField.setField @"sUS_anon'y_y" z2 y1)
      , BG.getField @"sUS_y" x0
      )

instance (ty ~ BG.CInt) => BG.HasField "sUS_y" (BG.Ptr SUS) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"sUS_y")

instance HasCField.HasCField SUS "sUS_y" where

  type CFieldType SUS "sUS_y" = BG.CInt

  offset# = \_ -> \_ -> 8

instance ( ty ~ HsBindgen.Runtime.LibC.CTime
         ) => BG.HasField "sUS_a" (BG.Ptr SUS) (BitfieldPtr.BitfieldPtr ty) where

  getField = HasCBitfield.toPtr (BG.Proxy @"sUS_a")

instance HasCBitfield.HasCBitfield SUS "sUS_a" where

  type CBitfieldType SUS "sUS_a" =
    HsBindgen.Runtime.LibC.CTime

  bitfieldOffset# = \_ -> \_ -> 64

  bitfieldWidth# = \_ -> \_ -> 3

{-| __C declaration:__ @struct T@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 18:8@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
data T = T
  { t_s :: S
    {- ^ __C declaration:__ @s@

         __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 18:21@

         __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize T where

  staticSizeOf = \_ -> (8 :: Int)

  staticAlignment = \_ -> (8 :: Int)

{-| __C declaration:__ @s@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 18:21@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ S) => BG.CompatHasField.HasField "t_s" T ty where

  hasField =
    \x0 -> (\y1 -> T {t_s = y1}, BG.getField @"t_s" x0)

instance (ty ~ S) => BG.HasField "t_s" (BG.Ptr T) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"t_s")

instance HasCField.HasCField T "t_s" where

  type CFieldType T "t_s" = S

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @union W@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 22:7@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
newtype W = W
  { unwrapW :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 8 8 instance Marshal.StaticSize W

deriving via BG.SizedByteArray 8 8 instance Marshal.ReadRaw W

deriving via BG.SizedByteArray 8 8 instance Marshal.WriteRaw W

deriving via Marshal.EquivStorable W instance BG.Storable W

deriving via BG.SizedByteArray 8 8 instance Union.IsUnion W

instance (ty ~ S) => BG.HasField "w_s" (BG.Ptr W) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"w_s")

instance HasCField.HasCField W "w_s" where

  type CFieldType W "w_s" = S

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @i@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 22:27@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "w_i" W ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @i@

    __defined at:__ @binding-specs\/stdlib\/no_bitfield_instance.h 22:27@

    __exported by:__ @binding-specs\/stdlib\/no_bitfield_instance.h@
-}
instance (ty ~ BG.CInt) => BG.CompatHasField.HasField "w_i" W ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"w_i" x0)

instance (ty ~ BG.CInt) => BG.HasField "w_i" (BG.Ptr W) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"w_i")

instance HasCField.HasCField W "w_i" where

  type CFieldType W "w_i" = BG.CInt

  offset# = \_ -> \_ -> 0
