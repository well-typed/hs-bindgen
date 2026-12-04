{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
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
    ( Example.B_Aux(..)
    , Example.B(..)
    , Example.S(..)
    , Example.T(..)
    )
  where

import qualified HsBindgen.Runtime.Block as Block
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import Prelude ((<*>), (>>), Eq, IO, Int, Ord, Show, fmap, pure, type (~))

{-| Auxiliary type used by 'B'

    __C declaration:__ @B@

    __defined at:__ @types\/structs\/block_field.h 8:16@

    __exported by:__ @types\/structs\/block_field.h@
-}
newtype B_Aux = B_Aux
  { unwrapB_Aux :: BG.CInt -> IO ()
  }
  deriving stock (BG.Generic)

instance ( ty ~ (BG.CInt -> IO ())
         ) => BG.CompatHasField.HasField "unwrapB_Aux" B_Aux ty where

  hasField =
    \x0 ->
      (\y1 ->
         B_Aux {unwrapB_Aux = y1}, BG.getField @"unwrapB_Aux" x0)

instance ( ty ~ (BG.CInt -> IO ())
         ) => BG.HasField "unwrapB_Aux" (BG.Ptr B_Aux) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"unwrapB_Aux")

instance HasCField.HasCField B_Aux "unwrapB_Aux" where

  type CFieldType B_Aux "unwrapB_Aux" =
    BG.CInt -> IO ()

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @B@

    __defined at:__ @types\/structs\/block_field.h 8:16@

    __exported by:__ @types\/structs\/block_field.h@
-}
newtype B = B
  { unwrapB :: Block.Block B_Aux
  }
  deriving stock (Eq, BG.Generic, Ord, Show)
  deriving newtype
    ( BG.HasFFIType
    , Marshal.ReadRaw
    , Marshal.StaticSize
    , BG.Storable
    , Marshal.WriteRaw
    )

instance ( ty ~ Block.Block B_Aux
         ) => BG.CompatHasField.HasField "unwrapB" B ty where

  hasField =
    \x0 ->
      (\y1 -> B {unwrapB = y1}, BG.getField @"unwrapB" x0)

instance ( ty ~ Block.Block B_Aux
         ) => BG.HasField "unwrapB" (BG.Ptr B) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"unwrapB")

instance HasCField.HasCField B "unwrapB" where

  type CFieldType B "unwrapB" = Block.Block B_Aux

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct S@

    __defined at:__ @types\/structs\/block_field.h 11:8@

    __exported by:__ @types\/structs\/block_field.h@
-}
data S = S
  { s_b :: B
    {- ^ __C declaration:__ @b@

         __defined at:__ @types\/structs\/block_field.h 11:14@

         __exported by:__ @types\/structs\/block_field.h@
    -}
  , s_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/structs\/block_field.h 11:21@

         __exported by:__ @types\/structs\/block_field.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize S where

  staticSizeOf = \_ -> (16 :: Int)

  staticAlignment = \_ -> (8 :: Int)

instance Marshal.ReadRaw S where

  readRaw =
    \ptr0 ->
          pure S
      <*> HasCField.readRaw (BG.Proxy @"s_b") ptr0
      <*> HasCField.readRaw (BG.Proxy @"s_x") ptr0

instance Marshal.WriteRaw S where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          S s_b2 s_x3 ->
               HasCField.writeRaw (BG.Proxy @"s_b") ptr0 s_b2
            >> HasCField.writeRaw (BG.Proxy @"s_x") ptr0 s_x3

deriving via Marshal.EquivStorable S instance BG.Storable S

deriving via Struct.IsStructViaReadRaw S instance Struct.IsStruct S

{-| __C declaration:__ @b@

    __defined at:__ @types\/structs\/block_field.h 11:14@

    __exported by:__ @types\/structs\/block_field.h@
-}
instance (ty ~ B) => BG.CompatHasField.HasField "s_b" S ty where

  hasField =
    \x0 ->
      (\y1 ->
         S {s_b = y1, s_x = BG.getField @"s_x" x0}, BG.getField @"s_b" x0)

instance (ty ~ B) => BG.HasField "s_b" (BG.Ptr S) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"s_b")

instance HasCField.HasCField S "s_b" where

  type CFieldType S "s_b" = B

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @x@

    __defined at:__ @types\/structs\/block_field.h 11:21@

    __exported by:__ @types\/structs\/block_field.h@
-}
instance (ty ~ BG.CInt) => BG.CompatHasField.HasField "s_x" S ty where

  hasField =
    \x0 ->
      (\y1 ->
         S {s_x = y1, s_b = BG.getField @"s_b" x0}, BG.getField @"s_x" x0)

instance (ty ~ BG.CInt) => BG.HasField "s_x" (BG.Ptr S) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"s_x")

instance HasCField.HasCField S "s_x" where

  type CFieldType S "s_x" = BG.CInt

  offset# = \_ -> \_ -> 8

{-| __C declaration:__ @struct T@

    __defined at:__ @types\/structs\/block_field.h 14:8@

    __exported by:__ @types\/structs\/block_field.h@
-}
data T = T
  { t_b :: Block.Block (BG.CInt -> IO ())
    {- ^ __C declaration:__ @b@

         __defined at:__ @types\/structs\/block_field.h 14:19@

         __exported by:__ @types\/structs\/block_field.h@
    -}
  , t_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/structs\/block_field.h 14:32@

         __exported by:__ @types\/structs\/block_field.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize T where

  staticSizeOf = \_ -> (16 :: Int)

  staticAlignment = \_ -> (8 :: Int)

instance Marshal.ReadRaw T where

  readRaw =
    \ptr0 ->
          pure T
      <*> HasCField.readRaw (BG.Proxy @"t_b") ptr0
      <*> HasCField.readRaw (BG.Proxy @"t_x") ptr0

instance Marshal.WriteRaw T where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          T t_b2 t_x3 ->
               HasCField.writeRaw (BG.Proxy @"t_b") ptr0 t_b2
            >> HasCField.writeRaw (BG.Proxy @"t_x") ptr0 t_x3

deriving via Marshal.EquivStorable T instance BG.Storable T

deriving via Struct.IsStructViaReadRaw T instance Struct.IsStruct T

{-| __C declaration:__ @b@

    __defined at:__ @types\/structs\/block_field.h 14:19@

    __exported by:__ @types\/structs\/block_field.h@
-}
instance ( ty ~ Block.Block (BG.CInt -> IO ())
         ) => BG.CompatHasField.HasField "t_b" T ty where

  hasField =
    \x0 ->
      (\y1 ->
         T {t_b = y1, t_x = BG.getField @"t_x" x0}, BG.getField @"t_b" x0)

instance ( ty ~ Block.Block (BG.CInt -> IO ())
         ) => BG.HasField "t_b" (BG.Ptr T) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"t_b")

instance HasCField.HasCField T "t_b" where

  type CFieldType T "t_b" =
    Block.Block (BG.CInt -> IO ())

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @x@

    __defined at:__ @types\/structs\/block_field.h 14:32@

    __exported by:__ @types\/structs\/block_field.h@
-}
instance (ty ~ BG.CInt) => BG.CompatHasField.HasField "t_x" T ty where

  hasField =
    \x0 ->
      (\y1 ->
         T {t_x = y1, t_b = BG.getField @"t_b" x0}, BG.getField @"t_x" x0)

instance (ty ~ BG.CInt) => BG.HasField "t_x" (BG.Ptr T) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"t_x")

instance HasCField.HasCField T "t_x" where

  type CFieldType T "t_x" = BG.CInt

  offset# = \_ -> \_ -> 8

-- __unique:__ @toB_Aux@
foreign import ccall safe "wrapper" hs_bindgen_41bcbb73cdb9f2b7_base ::
     (BG.CInt -> IO ())
  -> IO (BG.FunPtr (BG.CInt -> IO ()))

-- __unique:__ @toB_Aux@
hs_bindgen_41bcbb73cdb9f2b7 ::
     B_Aux
  -> IO (BG.FunPtr B_Aux)
hs_bindgen_41bcbb73cdb9f2b7 =
  \fun0 ->
    fmap BG.castFunPtr (hs_bindgen_41bcbb73cdb9f2b7_base (\x1 ->
                                                            fmap BG.toFFIType (BG.getField @"unwrapB_Aux" fun0 (BG.fromFFIType x1))))

-- __unique:__ @fromB_Aux@
foreign import ccall safe "dynamic" hs_bindgen_d974ccffb3d4d0d5_base ::
     BG.FunPtr (BG.CInt -> IO ())
  -> BG.CInt -> IO ()

-- __unique:__ @fromB_Aux@
hs_bindgen_d974ccffb3d4d0d5 ::
     BG.FunPtr B_Aux
  -> B_Aux
hs_bindgen_d974ccffb3d4d0d5 =
  \funPtr0 ->
    B_Aux (\x1 ->
             fmap BG.fromFFIType (hs_bindgen_d974ccffb3d4d0d5_base (BG.castFunPtr funPtr0) (BG.toFFIType x1)))

instance BG.ToFunPtr B_Aux where

  toFunPtr = hs_bindgen_41bcbb73cdb9f2b7

instance BG.FromFunPtr B_Aux where

  fromFunPtr = hs_bindgen_d974ccffb3d4d0d5
