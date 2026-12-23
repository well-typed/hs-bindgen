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
    ( Example.Var_field_in(..)
    , Example.Var_field(..)
    , Example.Var_anon_anon'b(..)
    , Example.Var_anon(..)
    , Example.Fun_field_in(..)
    , Example.Fun_field(..)
    , Example.Fun_anon_anon'e(..)
    , Example.Fun_anon(..)
    )
  where

import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import qualified HsBindgen.Runtime.Union as Union
import Prelude ((<*>), (>>), Eq, Int, Show, pure, type (~))

{-| __C declaration:__ @struct \@var_field_in@

    __defined at:__ @declarations\/unnamed_in_tagged.h 5:27@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
data Var_field_in = Var_field_in
  { var_field_in_a :: BG.CInt
    {- ^ __C declaration:__ @a@

         __defined at:__ @declarations\/unnamed_in_tagged.h 5:40@

         __exported by:__ @declarations\/unnamed_in_tagged.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Var_field_in where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Var_field_in where

  readRaw =
    \ptr0 ->
          pure Var_field_in
      <*> HasCField.readRaw (BG.Proxy @"var_field_in_a") ptr0

instance Marshal.WriteRaw Var_field_in where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Var_field_in var_field_in_a2 ->
            HasCField.writeRaw (BG.Proxy @"var_field_in_a") ptr0 var_field_in_a2

deriving via Marshal.EquivStorable Var_field_in instance BG.Storable Var_field_in

deriving via Struct.IsStructViaReadRaw Var_field_in instance Struct.IsStruct Var_field_in

{-| __C declaration:__ @a@

    __defined at:__ @declarations\/unnamed_in_tagged.h 5:40@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "var_field_in_a" Var_field_in ty where

  hasField =
    \x0 ->
      (\y1 ->
         Var_field_in {var_field_in_a = y1}, BG.getField @"var_field_in_a" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "var_field_in_a" (BG.Ptr Var_field_in) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"var_field_in_a")

instance HasCField.HasCField Var_field_in "var_field_in_a" where

  type CFieldType Var_field_in "var_field_in_a" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct var_field@

    __defined at:__ @declarations\/unnamed_in_tagged.h 5:15@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
data Var_field = Var_field
  { var_field_in :: Var_field_in
    {- ^ __C declaration:__ @in@

         __defined at:__ @declarations\/unnamed_in_tagged.h 5:45@

         __exported by:__ @declarations\/unnamed_in_tagged.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Var_field where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Var_field where

  readRaw =
    \ptr0 ->
          pure Var_field
      <*> HasCField.readRaw (BG.Proxy @"var_field_in") ptr0

instance Marshal.WriteRaw Var_field where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Var_field var_field_in2 ->
            HasCField.writeRaw (BG.Proxy @"var_field_in") ptr0 var_field_in2

deriving via Marshal.EquivStorable Var_field instance BG.Storable Var_field

deriving via Struct.IsStructViaReadRaw Var_field instance Struct.IsStruct Var_field

{-| __C declaration:__ @in@

    __defined at:__ @declarations\/unnamed_in_tagged.h 5:45@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ Var_field_in
         ) => BG.CompatHasField.HasField "var_field_in" Var_field ty where

  hasField =
    \x0 ->
      (\y1 ->
         Var_field {var_field_in = y1}, BG.getField @"var_field_in" x0)

instance ( ty ~ Var_field_in
         ) => BG.HasField "var_field_in" (BG.Ptr Var_field) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"var_field_in")

instance HasCField.HasCField Var_field "var_field_in" where

  type CFieldType Var_field "var_field_in" =
    Var_field_in

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @union \@var_anon_anon\'b@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:26@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
newtype Var_anon_anon'b = Var_anon_anon'b
  { unwrapVar_anon_anon'b :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 4 4 instance Marshal.StaticSize Var_anon_anon'b

deriving via BG.SizedByteArray 4 4 instance Marshal.ReadRaw Var_anon_anon'b

deriving via BG.SizedByteArray 4 4 instance Marshal.WriteRaw Var_anon_anon'b

deriving via Marshal.EquivStorable Var_anon_anon'b instance BG.Storable Var_anon_anon'b

deriving via BG.SizedByteArray 4 4 instance Union.IsUnion Var_anon_anon'b

{-| __C declaration:__ @b@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:38@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.HasField "var_anon_anon'b_b" Var_anon_anon'b ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @b@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:38@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "var_anon_anon'b_b" Var_anon_anon'b ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"var_anon_anon'b_b" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "var_anon_anon'b_b" (BG.Ptr Var_anon_anon'b) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"var_anon_anon'b_b")

instance HasCField.HasCField Var_anon_anon'b "var_anon_anon'b_b" where

  type CFieldType Var_anon_anon'b "var_anon_anon'b_b" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @c@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:47@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CFloat
         ) => BG.HasField "var_anon_anon'b_c" Var_anon_anon'b ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @c@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:47@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CFloat
         ) => BG.CompatHasField.HasField "var_anon_anon'b_c" Var_anon_anon'b ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"var_anon_anon'b_c" x0)

instance ( ty ~ BG.CFloat
         ) => BG.HasField "var_anon_anon'b_c" (BG.Ptr Var_anon_anon'b) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"var_anon_anon'b_c")

instance HasCField.HasCField Var_anon_anon'b "var_anon_anon'b_c" where

  type CFieldType Var_anon_anon'b "var_anon_anon'b_c" =
    BG.CFloat

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct var_anon@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:15@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
data Var_anon = Var_anon
  { var_anon_anon'b :: Var_anon_anon'b
    {- ^ __C declaration:__ @anon\'b@

         __defined at:__ @declarations\/unnamed_in_tagged.h 6:26@

         __exported by:__ @declarations\/unnamed_in_tagged.h@
    -}
  }
  deriving stock (BG.Generic)

instance Marshal.StaticSize Var_anon where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Var_anon where

  readRaw =
    \ptr0 ->
          pure Var_anon
      <*> HasCField.readRaw (BG.Proxy @"var_anon_anon'b") ptr0

instance Marshal.WriteRaw Var_anon where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Var_anon var_anon_anon'b2 ->
            HasCField.writeRaw (BG.Proxy @"var_anon_anon'b") ptr0 var_anon_anon'b2

deriving via Marshal.EquivStorable Var_anon instance BG.Storable Var_anon

deriving via Struct.IsStructViaReadRaw Var_anon instance Struct.IsStruct Var_anon

{-| __C declaration:__ @anon\'b@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:26@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ Var_anon_anon'b
         ) => BG.CompatHasField.HasField "var_anon_anon'b" Var_anon ty where

  hasField =
    \x0 ->
      (\y1 ->
         Var_anon {var_anon_anon'b = y1}, BG.getField @"var_anon_anon'b" x0)

instance ( ty ~ Var_anon_anon'b
         ) => BG.HasField "var_anon_anon'b" (BG.Ptr Var_anon) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"var_anon_anon'b")

instance HasCField.HasCField Var_anon "var_anon_anon'b" where

  type CFieldType Var_anon "var_anon_anon'b" =
    Var_anon_anon'b

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @b@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:38@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "var_anon_b" Var_anon ty where

  getField =
    \x0 ->
      BG.getField @"var_anon_anon'b_b" (BG.getField @"var_anon_anon'b" x0)

{-| __C declaration:__ @b@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:38@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "var_anon_b" Var_anon ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"var_anon_anon'b" x0 (\z2 ->
                                                                 BG.CompatHasField.setField @"var_anon_anon'b_b" z2 y1)
      , BG.getField @"var_anon_b" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "var_anon_b" (BG.Ptr Var_anon) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"var_anon_b")

instance HasCField.HasCField Var_anon "var_anon_b" where

  type CFieldType Var_anon "var_anon_b" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @c@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:47@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance (ty ~ BG.CFloat) => BG.HasField "var_anon_c" Var_anon ty where

  getField =
    \x0 ->
      BG.getField @"var_anon_anon'b_c" (BG.getField @"var_anon_anon'b" x0)

{-| __C declaration:__ @c@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:47@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CFloat
         ) => BG.CompatHasField.HasField "var_anon_c" Var_anon ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"var_anon_anon'b" x0 (\z2 ->
                                                                 BG.CompatHasField.setField @"var_anon_anon'b_c" z2 y1)
      , BG.getField @"var_anon_c" x0
      )

instance ( ty ~ BG.CFloat
         ) => BG.HasField "var_anon_c" (BG.Ptr Var_anon) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"var_anon_c")

instance HasCField.HasCField Var_anon "var_anon_c" where

  type CFieldType Var_anon "var_anon_c" = BG.CFloat

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct \@fun_field_in@

    __defined at:__ @declarations\/unnamed_in_tagged.h 7:20@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
data Fun_field_in = Fun_field_in
  { fun_field_in_d :: BG.CInt
    {- ^ __C declaration:__ @d@

         __defined at:__ @declarations\/unnamed_in_tagged.h 7:33@

         __exported by:__ @declarations\/unnamed_in_tagged.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Fun_field_in where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Fun_field_in where

  readRaw =
    \ptr0 ->
          pure Fun_field_in
      <*> HasCField.readRaw (BG.Proxy @"fun_field_in_d") ptr0

instance Marshal.WriteRaw Fun_field_in where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Fun_field_in fun_field_in_d2 ->
            HasCField.writeRaw (BG.Proxy @"fun_field_in_d") ptr0 fun_field_in_d2

deriving via Marshal.EquivStorable Fun_field_in instance BG.Storable Fun_field_in

deriving via Struct.IsStructViaReadRaw Fun_field_in instance Struct.IsStruct Fun_field_in

{-| __C declaration:__ @d@

    __defined at:__ @declarations\/unnamed_in_tagged.h 7:33@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "fun_field_in_d" Fun_field_in ty where

  hasField =
    \x0 ->
      (\y1 ->
         Fun_field_in {fun_field_in_d = y1}, BG.getField @"fun_field_in_d" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "fun_field_in_d" (BG.Ptr Fun_field_in) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"fun_field_in_d")

instance HasCField.HasCField Fun_field_in "fun_field_in_d" where

  type CFieldType Fun_field_in "fun_field_in_d" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct fun_field@

    __defined at:__ @declarations\/unnamed_in_tagged.h 7:8@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
data Fun_field = Fun_field
  { fun_field_in :: Fun_field_in
    {- ^ __C declaration:__ @in@

         __defined at:__ @declarations\/unnamed_in_tagged.h 7:38@

         __exported by:__ @declarations\/unnamed_in_tagged.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Fun_field where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Fun_field where

  readRaw =
    \ptr0 ->
          pure Fun_field
      <*> HasCField.readRaw (BG.Proxy @"fun_field_in") ptr0

instance Marshal.WriteRaw Fun_field where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Fun_field fun_field_in2 ->
            HasCField.writeRaw (BG.Proxy @"fun_field_in") ptr0 fun_field_in2

deriving via Marshal.EquivStorable Fun_field instance BG.Storable Fun_field

deriving via Struct.IsStructViaReadRaw Fun_field instance Struct.IsStruct Fun_field

{-| __C declaration:__ @in@

    __defined at:__ @declarations\/unnamed_in_tagged.h 7:38@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ Fun_field_in
         ) => BG.CompatHasField.HasField "fun_field_in" Fun_field ty where

  hasField =
    \x0 ->
      (\y1 ->
         Fun_field {fun_field_in = y1}, BG.getField @"fun_field_in" x0)

instance ( ty ~ Fun_field_in
         ) => BG.HasField "fun_field_in" (BG.Ptr Fun_field) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"fun_field_in")

instance HasCField.HasCField Fun_field "fun_field_in" where

  type CFieldType Fun_field "fun_field_in" =
    Fun_field_in

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct \@fun_anon_anon\'e@

    __defined at:__ @declarations\/unnamed_in_tagged.h 8:19@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
data Fun_anon_anon'e = Fun_anon_anon'e
  { fun_anon_anon'e_e :: BG.CInt
    {- ^ __C declaration:__ @e@

         __defined at:__ @declarations\/unnamed_in_tagged.h 8:32@

         __exported by:__ @declarations\/unnamed_in_tagged.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Fun_anon_anon'e where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Fun_anon_anon'e where

  readRaw =
    \ptr0 ->
          pure Fun_anon_anon'e
      <*> HasCField.readRaw (BG.Proxy @"fun_anon_anon'e_e") ptr0

instance Marshal.WriteRaw Fun_anon_anon'e where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Fun_anon_anon'e fun_anon_anon'e_e2 ->
            HasCField.writeRaw (BG.Proxy @"fun_anon_anon'e_e") ptr0 fun_anon_anon'e_e2

deriving via Marshal.EquivStorable Fun_anon_anon'e instance BG.Storable Fun_anon_anon'e

deriving via Struct.IsStructViaReadRaw Fun_anon_anon'e instance Struct.IsStruct Fun_anon_anon'e

{-| __C declaration:__ @e@

    __defined at:__ @declarations\/unnamed_in_tagged.h 8:32@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "fun_anon_anon'e_e" Fun_anon_anon'e ty where

  hasField =
    \x0 ->
      ( \y1 -> Fun_anon_anon'e {fun_anon_anon'e_e = y1}
      , BG.getField @"fun_anon_anon'e_e" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "fun_anon_anon'e_e" (BG.Ptr Fun_anon_anon'e) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"fun_anon_anon'e_e")

instance HasCField.HasCField Fun_anon_anon'e "fun_anon_anon'e_e" where

  type CFieldType Fun_anon_anon'e "fun_anon_anon'e_e" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct fun_anon@

    __defined at:__ @declarations\/unnamed_in_tagged.h 8:8@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
data Fun_anon = Fun_anon
  { fun_anon_anon'e :: Fun_anon_anon'e
    {- ^ __C declaration:__ @anon\'e@

         __defined at:__ @declarations\/unnamed_in_tagged.h 8:19@

         __exported by:__ @declarations\/unnamed_in_tagged.h@
    -}
  , fun_anon_k :: BG.CInt
    {- ^ __C declaration:__ @k@

         __defined at:__ @declarations\/unnamed_in_tagged.h 8:42@

         __exported by:__ @declarations\/unnamed_in_tagged.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Fun_anon where

  staticSizeOf = \_ -> (8 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Fun_anon where

  readRaw =
    \ptr0 ->
          pure Fun_anon
      <*> HasCField.readRaw (BG.Proxy @"fun_anon_anon'e") ptr0
      <*> HasCField.readRaw (BG.Proxy @"fun_anon_k") ptr0

instance Marshal.WriteRaw Fun_anon where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Fun_anon fun_anon_anon'e2 fun_anon_k3 ->
               HasCField.writeRaw (BG.Proxy @"fun_anon_anon'e") ptr0 fun_anon_anon'e2
            >> HasCField.writeRaw (BG.Proxy @"fun_anon_k") ptr0 fun_anon_k3

deriving via Marshal.EquivStorable Fun_anon instance BG.Storable Fun_anon

deriving via Struct.IsStructViaReadRaw Fun_anon instance Struct.IsStruct Fun_anon

{-| __C declaration:__ @anon\'e@

    __defined at:__ @declarations\/unnamed_in_tagged.h 8:19@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ Fun_anon_anon'e
         ) => BG.CompatHasField.HasField "fun_anon_anon'e" Fun_anon ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Fun_anon {fun_anon_anon'e = y1, fun_anon_k = BG.getField @"fun_anon_k" x0}
      , BG.getField @"fun_anon_anon'e" x0
      )

instance ( ty ~ Fun_anon_anon'e
         ) => BG.HasField "fun_anon_anon'e" (BG.Ptr Fun_anon) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"fun_anon_anon'e")

instance HasCField.HasCField Fun_anon "fun_anon_anon'e" where

  type CFieldType Fun_anon "fun_anon_anon'e" =
    Fun_anon_anon'e

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @e@

    __defined at:__ @declarations\/unnamed_in_tagged.h 8:32@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "fun_anon_e" Fun_anon ty where

  getField =
    \x0 ->
      BG.getField @"fun_anon_anon'e_e" (BG.getField @"fun_anon_anon'e" x0)

{-| __C declaration:__ @e@

    __defined at:__ @declarations\/unnamed_in_tagged.h 8:32@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "fun_anon_e" Fun_anon ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"fun_anon_anon'e" x0 (\z2 ->
                                                                 BG.CompatHasField.setField @"fun_anon_anon'e_e" z2 y1)
      , BG.getField @"fun_anon_e" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "fun_anon_e" (BG.Ptr Fun_anon) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"fun_anon_e")

instance HasCField.HasCField Fun_anon "fun_anon_e" where

  type CFieldType Fun_anon "fun_anon_e" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @k@

    __defined at:__ @declarations\/unnamed_in_tagged.h 8:42@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "fun_anon_k" Fun_anon ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Fun_anon {fun_anon_k = y1, fun_anon_anon'e = BG.getField @"fun_anon_anon'e" x0}
      , BG.getField @"fun_anon_k" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "fun_anon_k" (BG.Ptr Fun_anon) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"fun_anon_k")

instance HasCField.HasCField Fun_anon "fun_anon_k" where

  type CFieldType Fun_anon "fun_anon_k" = BG.CInt

  offset# = \_ -> \_ -> 4
