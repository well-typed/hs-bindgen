{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE EmptyDataDecls #-}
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
    ( Example.Opaque
    , Example.Flam_Aux(..)
    , Example.Flam
    , Example.Complete(..)
    )
  where

import qualified HsBindgen.Runtime.FLAM as FLAM
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import Prelude ((<*>), Eq, Int, Show, pure, type (~))

{-| __C declaration:__ @struct opaque@

    __defined at:__ @functions\/serialized_missing_instances.h 8:8@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
data Opaque

{-| __C declaration:__ @struct flam@

    __defined at:__ @functions\/serialized_missing_instances.h 16:8@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
data Flam_Aux = Flam
  { flam_len :: BG.CInt
    {- ^ __C declaration:__ @len@

         __defined at:__ @functions\/serialized_missing_instances.h 17:7@

         __exported by:__ @functions\/serialized_missing_instances.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Flam_Aux where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Flam_Aux where

  readRaw =
    \ptr0 ->
          pure Flam
      <*> HasCField.readRaw (BG.Proxy @"flam_len") ptr0

instance Marshal.WriteRaw Flam_Aux where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Flam flam_len2 ->
            HasCField.writeRaw (BG.Proxy @"flam_len") ptr0 flam_len2

deriving via Marshal.EquivStorable Flam_Aux instance BG.Storable Flam_Aux

deriving via Struct.IsStructViaReadRaw Flam_Aux instance Struct.IsStruct Flam_Aux

{-| __C declaration:__ @len@

    __defined at:__ @functions\/serialized_missing_instances.h 17:7@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "flam_len" Flam_Aux ty where

  hasField =
    \x0 ->
      (\y1 ->
         Flam {flam_len = y1}, BG.getField @"flam_len" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "flam_len" (BG.Ptr Flam_Aux) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"flam_len")

instance HasCField.HasCField Flam_Aux "flam_len" where

  type CFieldType Flam_Aux "flam_len" = BG.CInt

  offset# = \_ -> \_ -> 0

instance FLAM.Offset BG.CInt Flam_Aux where

  offset = \_proxy0 -> 4

{-| __C declaration:__ @struct flam@

    __defined at:__ @functions\/serialized_missing_instances.h 16:8@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
type Flam = FLAM.WithFlam BG.CInt Flam_Aux

{-| __C declaration:__ @struct complete@

    __defined at:__ @functions\/serialized_missing_instances.h 31:8@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
data Complete = Complete
  { complete_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @functions\/serialized_missing_instances.h 32:7@

         __exported by:__ @functions\/serialized_missing_instances.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Complete where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Complete where

  readRaw =
    \ptr0 ->
          pure Complete
      <*> HasCField.readRaw (BG.Proxy @"complete_x") ptr0

instance Marshal.WriteRaw Complete where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Complete complete_x2 ->
            HasCField.writeRaw (BG.Proxy @"complete_x") ptr0 complete_x2

deriving via Marshal.EquivStorable Complete instance BG.Storable Complete

deriving via Struct.IsStructViaReadRaw Complete instance Struct.IsStruct Complete

{-| __C declaration:__ @x@

    __defined at:__ @functions\/serialized_missing_instances.h 32:7@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "complete_x" Complete ty where

  hasField =
    \x0 ->
      (\y1 ->
         Complete {complete_x = y1}, BG.getField @"complete_x" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "complete_x" (BG.Ptr Complete) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"complete_x")

instance HasCField.HasCField Complete "complete_x" where

  type CFieldType Complete "complete_x" = BG.CInt

  offset# = \_ -> \_ -> 0
