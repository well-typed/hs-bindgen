{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Example
    ( Example.Packet_Aux(..)
    , Example.Packet
    )
  where

import qualified HsBindgen.Runtime.FLAM as FLAM
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import Prelude ((<*>), Eq, Int, Show, pure, type (~))

{-| __C declaration:__ @struct packet@

    __defined at:__ @binding-specs\/rep\/struct_fields_mismatch_flam\/struct_fields_mismatch_flam.h 1:8@

    __exported by:__ @binding-specs\/rep\/struct_fields_mismatch_flam\/struct_fields_mismatch_flam.h@
-}
data Packet_Aux = Packet
  { packet_length :: BG.CInt
    {- ^ __C declaration:__ @length@

         __defined at:__ @binding-specs\/rep\/struct_fields_mismatch_flam\/struct_fields_mismatch_flam.h 2:7@

         __exported by:__ @binding-specs\/rep\/struct_fields_mismatch_flam\/struct_fields_mismatch_flam.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Packet_Aux where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Packet_Aux where

  readRaw =
    \ptr0 ->
          pure Packet
      <*> HasCField.readRaw (BG.Proxy @"packet_length") ptr0

instance Marshal.WriteRaw Packet_Aux where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Packet packet_length2 ->
            HasCField.writeRaw (BG.Proxy @"packet_length") ptr0 packet_length2

deriving via Marshal.EquivStorable Packet_Aux instance BG.Storable Packet_Aux

deriving via Struct.IsStructViaReadRaw Packet_Aux instance Struct.IsStruct Packet_Aux

{-| __C declaration:__ @length@

    __defined at:__ @binding-specs\/rep\/struct_fields_mismatch_flam\/struct_fields_mismatch_flam.h 2:7@

    __exported by:__ @binding-specs\/rep\/struct_fields_mismatch_flam\/struct_fields_mismatch_flam.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "packet_length" Packet_Aux ty where

  hasField =
    \x0 ->
      (\y1 ->
         Packet {packet_length = y1}, BG.getField @"packet_length" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "packet_length" (BG.Ptr Packet_Aux) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"packet_length")

instance HasCField.HasCField Packet_Aux "packet_length" where

  type CFieldType Packet_Aux "packet_length" = BG.CInt

  offset# = \_ -> \_ -> 0

instance FLAM.Offset BG.CChar Packet_Aux where

  offset = \_proxy0 -> 4

{-| __C declaration:__ @struct packet@

    __defined at:__ @binding-specs\/rep\/struct_fields_mismatch_flam\/struct_fields_mismatch_flam.h 1:8@

    __exported by:__ @binding-specs\/rep\/struct_fields_mismatch_flam\/struct_fields_mismatch_flam.h@
-}
type Packet = FLAM.WithFlam BG.CChar Packet_Aux
