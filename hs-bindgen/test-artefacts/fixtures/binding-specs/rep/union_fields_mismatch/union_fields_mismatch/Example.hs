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
    ( Example.Addr(..)
    )
  where

import qualified HsBindgen.Runtime.ConstantArray as CA
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.LibC
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import qualified HsBindgen.Runtime.Union as Union
import Prelude (type (~))

{-| __C declaration:__ @union addr@

    __defined at:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h 3:7@

    __exported by:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h@
-}
newtype Addr = Addr
  { unwrapAddr :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 8 8 instance Marshal.StaticSize Addr

deriving via BG.SizedByteArray 8 8 instance Marshal.ReadRaw Addr

deriving via BG.SizedByteArray 8 8 instance Marshal.WriteRaw Addr

deriving via Marshal.EquivStorable Addr instance BG.Storable Addr

deriving via BG.SizedByteArray 8 8 instance Union.IsUnion Addr

{-| __C declaration:__ @as_int@

    __defined at:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h 4:12@

    __exported by:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h@
-}
instance ( ty ~ HsBindgen.Runtime.LibC.Word64
         ) => BG.HasField "addr_as_int" Addr ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @as_int@

    __defined at:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h 4:12@

    __exported by:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h@
-}
instance ( ty ~ HsBindgen.Runtime.LibC.Word64
         ) => BG.CompatHasField.HasField "addr_as_int" Addr ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"addr_as_int" x0)

instance ( ty ~ HsBindgen.Runtime.LibC.Word64
         ) => BG.HasField "addr_as_int" (BG.Ptr Addr) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"addr_as_int")

instance HasCField.HasCField Addr "addr_as_int" where

  type CFieldType Addr "addr_as_int" =
    HsBindgen.Runtime.LibC.Word64

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @as_bytes@

    __defined at:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h 5:12@

    __exported by:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h@
-}
instance ( ty ~ CA.ConstantArray 8 HsBindgen.Runtime.LibC.Word8
         ) => BG.HasField "addr_as_bytes" Addr ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @as_bytes@

    __defined at:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h 5:12@

    __exported by:__ @binding-specs\/rep\/union_fields_mismatch\/union_fields_mismatch.h@
-}
instance ( ty ~ CA.ConstantArray 8 HsBindgen.Runtime.LibC.Word8
         ) => BG.CompatHasField.HasField "addr_as_bytes" Addr ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"addr_as_bytes" x0)

instance ( ty ~ CA.ConstantArray 8 HsBindgen.Runtime.LibC.Word8
         ) => BG.HasField "addr_as_bytes" (BG.Ptr Addr) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"addr_as_bytes")

instance HasCField.HasCField Addr "addr_as_bytes" where

  type CFieldType Addr "addr_as_bytes" =
    CA.ConstantArray 8 HsBindgen.Runtime.LibC.Word8

  offset# = \_ -> \_ -> 0
