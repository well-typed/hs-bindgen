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

    __defined at:__ @binding-specs\/rep\/union_fields\/union_fields.h 3:7@

    __exported by:__ @binding-specs\/rep\/union_fields\/union_fields.h@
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

    __defined at:__ @binding-specs\/rep\/union_fields\/union_fields.h 4:12@

    __exported by:__ @binding-specs\/rep\/union_fields\/union_fields.h@
-}
instance ( ty ~ HsBindgen.Runtime.LibC.Word64
         ) => BG.HasField "asInt" Addr ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @as_int@

    __defined at:__ @binding-specs\/rep\/union_fields\/union_fields.h 4:12@

    __exported by:__ @binding-specs\/rep\/union_fields\/union_fields.h@
-}
instance ( ty ~ HsBindgen.Runtime.LibC.Word64
         ) => BG.CompatHasField.HasField "asInt" Addr ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"asInt" x0)

instance ( ty ~ HsBindgen.Runtime.LibC.Word64
         ) => BG.HasField "asInt" (BG.Ptr Addr) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"asInt")

instance HasCField.HasCField Addr "asInt" where

  type CFieldType Addr "asInt" =
    HsBindgen.Runtime.LibC.Word64

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @as_bytes@

    __defined at:__ @binding-specs\/rep\/union_fields\/union_fields.h 5:12@

    __exported by:__ @binding-specs\/rep\/union_fields\/union_fields.h@
-}
instance ( ty ~ CA.ConstantArray 8 HsBindgen.Runtime.LibC.Word8
         ) => BG.HasField "asBytes" Addr ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @as_bytes@

    __defined at:__ @binding-specs\/rep\/union_fields\/union_fields.h 5:12@

    __exported by:__ @binding-specs\/rep\/union_fields\/union_fields.h@
-}
instance ( ty ~ CA.ConstantArray 8 HsBindgen.Runtime.LibC.Word8
         ) => BG.CompatHasField.HasField "asBytes" Addr ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"asBytes" x0)

instance ( ty ~ CA.ConstantArray 8 HsBindgen.Runtime.LibC.Word8
         ) => BG.HasField "asBytes" (BG.Ptr Addr) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"asBytes")

instance HasCField.HasCField Addr "asBytes" where

  type CFieldType Addr "asBytes" =
    CA.ConstantArray 8 HsBindgen.Runtime.LibC.Word8

  offset# = \_ -> \_ -> 0
