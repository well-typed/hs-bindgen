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
    ( Example.Pt(..)
    )
  where

import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import Prelude ((<*>), (>>), Eq, Int, Show, pure, type (~))

{-| __C declaration:__ @struct pt@

    __defined at:__ @binding-specs\/rep\/struct_fields\/struct_fields.h 1:8@

    __exported by:__ @binding-specs\/rep\/struct_fields\/struct_fields.h@
-}
data Pt = Pt
  { xVal :: BG.CDouble
    {- ^ __C declaration:__ @x@

         __defined at:__ @binding-specs\/rep\/struct_fields\/struct_fields.h 1:20@

         __exported by:__ @binding-specs\/rep\/struct_fields\/struct_fields.h@
    -}
  , yVal :: BG.CDouble
    {- ^ __C declaration:__ @y@

         __defined at:__ @binding-specs\/rep\/struct_fields\/struct_fields.h 1:23@

         __exported by:__ @binding-specs\/rep\/struct_fields\/struct_fields.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Pt where

  staticSizeOf = \_ -> (16 :: Int)

  staticAlignment = \_ -> (8 :: Int)

instance Marshal.ReadRaw Pt where

  readRaw =
    \ptr0 ->
          pure Pt
      <*> HasCField.readRaw (BG.Proxy @"xVal") ptr0
      <*> HasCField.readRaw (BG.Proxy @"yVal") ptr0

instance Marshal.WriteRaw Pt where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Pt xVal2 yVal3 ->
               HasCField.writeRaw (BG.Proxy @"xVal") ptr0 xVal2
            >> HasCField.writeRaw (BG.Proxy @"yVal") ptr0 yVal3

deriving via Marshal.EquivStorable Pt instance BG.Storable Pt

deriving via Struct.IsStructViaReadRaw Pt instance Struct.IsStruct Pt

{-| __C declaration:__ @x@

    __defined at:__ @binding-specs\/rep\/struct_fields\/struct_fields.h 1:20@

    __exported by:__ @binding-specs\/rep\/struct_fields\/struct_fields.h@
-}
instance (ty ~ BG.CDouble) => BG.CompatHasField.HasField "xVal" Pt ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Pt {xVal = y1, yVal = BG.getField @"yVal" x0}
      , BG.getField @"xVal" x0
      )

instance (ty ~ BG.CDouble) => BG.HasField "xVal" (BG.Ptr Pt) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"xVal")

instance HasCField.HasCField Pt "xVal" where

  type CFieldType Pt "xVal" = BG.CDouble

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @y@

    __defined at:__ @binding-specs\/rep\/struct_fields\/struct_fields.h 1:23@

    __exported by:__ @binding-specs\/rep\/struct_fields\/struct_fields.h@
-}
instance (ty ~ BG.CDouble) => BG.CompatHasField.HasField "yVal" Pt ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Pt {yVal = y1, xVal = BG.getField @"xVal" x0}
      , BG.getField @"yVal" x0
      )

instance (ty ~ BG.CDouble) => BG.HasField "yVal" (BG.Ptr Pt) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"yVal")

instance HasCField.HasCField Pt "yVal" where

  type CFieldType Pt "yVal" = BG.CDouble

  offset# = \_ -> \_ -> 8
