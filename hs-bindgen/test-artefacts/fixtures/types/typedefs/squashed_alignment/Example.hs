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
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}

module Example
    ( Example.Raised_struct(..)
    , Example.Raised_union(..)
    , Example.Raised_enum(..)
    , pattern Example.RAISED
    , Example.Same_name(..)
    , Example.Other_name_t(..)
    , Example.Raised_flam_Aux(..)
    , Example.Raised_flam
    , Example.Lowered_struct(..)
    , Example.Lowered_same_name(..)
    )
  where

import qualified HsBindgen.Runtime.CEnum as CEnum
import qualified HsBindgen.Runtime.FLAM as FLAM
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import qualified HsBindgen.Runtime.Union as Union
import Prelude ((<*>), Eq, Int, Ord, Read, Show, pure, type (~))

{-| __C declaration:__ @struct raised_struct@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 7:9@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
data Raised_struct = Raised_struct
  { raised_struct_a :: BG.CInt
    {- ^ __C declaration:__ @a@

         __defined at:__ @types\/typedefs\/squashed_alignment.h 7:22@

         __exported by:__ @types\/typedefs\/squashed_alignment.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Raised_struct where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (16 :: Int)

instance Marshal.ReadRaw Raised_struct where

  readRaw =
    \ptr0 ->
          pure Raised_struct
      <*> HasCField.readRaw (BG.Proxy @"raised_struct_a") ptr0

instance Marshal.WriteRaw Raised_struct where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Raised_struct raised_struct_a2 ->
            HasCField.writeRaw (BG.Proxy @"raised_struct_a") ptr0 raised_struct_a2

deriving via Marshal.EquivStorable Raised_struct instance BG.Storable Raised_struct

deriving via Struct.IsStructViaReadRaw Raised_struct instance Struct.IsStruct Raised_struct

{-| __C declaration:__ @a@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 7:22@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "raised_struct_a" Raised_struct ty where

  hasField =
    \x0 ->
      ( \y1 -> Raised_struct {raised_struct_a = y1}
      , BG.getField @"raised_struct_a" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "raised_struct_a" (BG.Ptr Raised_struct) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"raised_struct_a")

instance HasCField.HasCField Raised_struct "raised_struct_a" where

  type CFieldType Raised_struct "raised_struct_a" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @union raised_union@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 8:9@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
newtype Raised_union = Raised_union
  { unwrapRaised_union :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 4 16 instance Marshal.StaticSize Raised_union

deriving via BG.SizedByteArray 4 16 instance Marshal.ReadRaw Raised_union

deriving via BG.SizedByteArray 4 16 instance Marshal.WriteRaw Raised_union

deriving via Marshal.EquivStorable Raised_union instance BG.Storable Raised_union

deriving via BG.SizedByteArray 4 16 instance Union.IsUnion Raised_union

{-| __C declaration:__ @a@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 8:22@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "raised_union_a" Raised_union ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @a@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 8:22@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "raised_union_a" Raised_union ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"raised_union_a" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "raised_union_a" (BG.Ptr Raised_union) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"raised_union_a")

instance HasCField.HasCField Raised_union "raised_union_a" where

  type CFieldType Raised_union "raised_union_a" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @enum raised_enum@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 9:9@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
newtype Raised_enum = Raised_enum
  { unwrapRaised_enum :: BG.CUInt
  }
  deriving stock (Eq, BG.Generic, Ord)
  deriving newtype (BG.Bitfield, BG.HasFFIType)

instance Marshal.StaticSize Raised_enum where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (16 :: Int)

instance Marshal.ReadRaw Raised_enum where

  readRaw =
    \ptr0 ->
          pure Raised_enum
      <*> Marshal.readRawByteOff ptr0 (0 :: Int)

instance Marshal.WriteRaw Raised_enum where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Raised_enum unwrapRaised_enum2 ->
            Marshal.writeRawByteOff ptr0 (0 :: Int) unwrapRaised_enum2

deriving via Marshal.EquivStorable Raised_enum instance BG.Storable Raised_enum

deriving via BG.CUInt instance BG.Prim Raised_enum

instance CEnum.CEnum Raised_enum where

  type CEnumZ Raised_enum = BG.CUInt

  toCEnum = Raised_enum

  fromCEnum = BG.getField @"unwrapRaised_enum"

  declaredValues =
    \_ ->
      CEnum.declaredValuesFromList [(0, BG.singleton "RAISED")]

  showsUndeclared =
    CEnum.showsWrappedUndeclared "Raised_enum"

  readPrecUndeclared =
    CEnum.readPrecWrappedUndeclared "Raised_enum"

  isDeclared = CEnum.seqIsDeclared

  mkDeclared = CEnum.seqMkDeclared

instance CEnum.SequentialCEnum Raised_enum where

  minDeclaredValue = RAISED

  maxDeclaredValue = RAISED

instance Show Raised_enum where

  showsPrec = CEnum.shows

instance Read Raised_enum where

  readPrec = CEnum.readPrec

  readList = BG.readListDefault

  readListPrec = BG.readListPrecDefault

instance ( ty ~ BG.CUInt
         ) => BG.CompatHasField.HasField "unwrapRaised_enum" Raised_enum ty where

  hasField =
    \x0 ->
      ( \y1 -> Raised_enum {unwrapRaised_enum = y1}
      , BG.getField @"unwrapRaised_enum" x0
      )

instance ( ty ~ BG.CUInt
         ) => BG.HasField "unwrapRaised_enum" (BG.Ptr Raised_enum) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"unwrapRaised_enum")

instance HasCField.HasCField Raised_enum "unwrapRaised_enum" where

  type CFieldType Raised_enum "unwrapRaised_enum" =
    BG.CUInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @RAISED@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 9:18@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
pattern RAISED :: Raised_enum
pattern RAISED = Raised_enum 0

{-| __C declaration:__ @struct same_name@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 12:16@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
data Same_name = Same_name
  { same_name_a :: BG.CInt
    {- ^ __C declaration:__ @a@

         __defined at:__ @types\/typedefs\/squashed_alignment.h 12:32@

         __exported by:__ @types\/typedefs\/squashed_alignment.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Same_name where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (16 :: Int)

instance Marshal.ReadRaw Same_name where

  readRaw =
    \ptr0 ->
          pure Same_name
      <*> HasCField.readRaw (BG.Proxy @"same_name_a") ptr0

instance Marshal.WriteRaw Same_name where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Same_name same_name_a2 ->
            HasCField.writeRaw (BG.Proxy @"same_name_a") ptr0 same_name_a2

deriving via Marshal.EquivStorable Same_name instance BG.Storable Same_name

deriving via Struct.IsStructViaReadRaw Same_name instance Struct.IsStruct Same_name

{-| __C declaration:__ @a@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 12:32@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "same_name_a" Same_name ty where

  hasField =
    \x0 ->
      (\y1 ->
         Same_name {same_name_a = y1}, BG.getField @"same_name_a" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "same_name_a" (BG.Ptr Same_name) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"same_name_a")

instance HasCField.HasCField Same_name "same_name_a" where

  type CFieldType Same_name "same_name_a" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct other_name@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 16:16@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
data Other_name_t = Other_name_t
  { other_name_t_a :: BG.CInt
    {- ^ __C declaration:__ @a@

         __defined at:__ @types\/typedefs\/squashed_alignment.h 16:33@

         __exported by:__ @types\/typedefs\/squashed_alignment.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Other_name_t where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (16 :: Int)

instance Marshal.ReadRaw Other_name_t where

  readRaw =
    \ptr0 ->
          pure Other_name_t
      <*> HasCField.readRaw (BG.Proxy @"other_name_t_a") ptr0

instance Marshal.WriteRaw Other_name_t where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Other_name_t other_name_t_a2 ->
            HasCField.writeRaw (BG.Proxy @"other_name_t_a") ptr0 other_name_t_a2

deriving via Marshal.EquivStorable Other_name_t instance BG.Storable Other_name_t

deriving via Struct.IsStructViaReadRaw Other_name_t instance Struct.IsStruct Other_name_t

{-| __C declaration:__ @a@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 16:33@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "other_name_t_a" Other_name_t ty where

  hasField =
    \x0 ->
      (\y1 ->
         Other_name_t {other_name_t_a = y1}, BG.getField @"other_name_t_a" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "other_name_t_a" (BG.Ptr Other_name_t) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"other_name_t_a")

instance HasCField.HasCField Other_name_t "other_name_t_a" where

  type CFieldType Other_name_t "other_name_t_a" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct raised_flam@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 19:9@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
data Raised_flam_Aux = Raised_flam
  { raised_flam_len :: BG.CInt
    {- ^ __C declaration:__ @len@

         __defined at:__ @types\/typedefs\/squashed_alignment.h 19:22@

         __exported by:__ @types\/typedefs\/squashed_alignment.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Raised_flam_Aux where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (16 :: Int)

instance Marshal.ReadRaw Raised_flam_Aux where

  readRaw =
    \ptr0 ->
          pure Raised_flam
      <*> HasCField.readRaw (BG.Proxy @"raised_flam_len") ptr0

instance Marshal.WriteRaw Raised_flam_Aux where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Raised_flam raised_flam_len2 ->
            HasCField.writeRaw (BG.Proxy @"raised_flam_len") ptr0 raised_flam_len2

deriving via Marshal.EquivStorable Raised_flam_Aux instance BG.Storable Raised_flam_Aux

deriving via Struct.IsStructViaReadRaw Raised_flam_Aux instance Struct.IsStruct Raised_flam_Aux

{-| __C declaration:__ @len@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 19:22@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "raised_flam_len" Raised_flam_Aux ty where

  hasField =
    \x0 ->
      ( \y1 -> Raised_flam {raised_flam_len = y1}
      , BG.getField @"raised_flam_len" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "raised_flam_len" (BG.Ptr Raised_flam_Aux) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"raised_flam_len")

instance HasCField.HasCField Raised_flam_Aux "raised_flam_len" where

  type CFieldType Raised_flam_Aux "raised_flam_len" =
    BG.CInt

  offset# = \_ -> \_ -> 0

instance FLAM.Offset BG.CChar Raised_flam_Aux where

  offset = \_proxy0 -> 4

{-| __C declaration:__ @struct raised_flam@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 19:9@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
type Raised_flam =
  FLAM.WithFlam BG.CChar Raised_flam_Aux

{-| __C declaration:__ @struct lowered_struct@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 24:9@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
data Lowered_struct = Lowered_struct
  { lowered_struct_a :: BG.CInt
    {- ^ __C declaration:__ @a@

         __defined at:__ @types\/typedefs\/squashed_alignment.h 24:22@

         __exported by:__ @types\/typedefs\/squashed_alignment.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Lowered_struct where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Lowered_struct where

  readRaw =
    \ptr0 ->
          pure Lowered_struct
      <*> HasCField.readRaw (BG.Proxy @"lowered_struct_a") ptr0

instance Marshal.WriteRaw Lowered_struct where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Lowered_struct lowered_struct_a2 ->
            HasCField.writeRaw (BG.Proxy @"lowered_struct_a") ptr0 lowered_struct_a2

deriving via Marshal.EquivStorable Lowered_struct instance BG.Storable Lowered_struct

deriving via Struct.IsStructViaReadRaw Lowered_struct instance Struct.IsStruct Lowered_struct

{-| __C declaration:__ @a@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 24:22@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "lowered_struct_a" Lowered_struct ty where

  hasField =
    \x0 ->
      ( \y1 -> Lowered_struct {lowered_struct_a = y1}
      , BG.getField @"lowered_struct_a" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "lowered_struct_a" (BG.Ptr Lowered_struct) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"lowered_struct_a")

instance HasCField.HasCField Lowered_struct "lowered_struct_a" where

  type CFieldType Lowered_struct "lowered_struct_a" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct lowered_same_name@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 28:16@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
data Lowered_same_name = Lowered_same_name
  { lowered_same_name_a :: BG.CInt
    {- ^ __C declaration:__ @a@

         __defined at:__ @types\/typedefs\/squashed_alignment.h 28:40@

         __exported by:__ @types\/typedefs\/squashed_alignment.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Lowered_same_name where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Lowered_same_name where

  readRaw =
    \ptr0 ->
          pure Lowered_same_name
      <*> HasCField.readRaw (BG.Proxy @"lowered_same_name_a") ptr0

instance Marshal.WriteRaw Lowered_same_name where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Lowered_same_name lowered_same_name_a2 ->
            HasCField.writeRaw (BG.Proxy @"lowered_same_name_a") ptr0 lowered_same_name_a2

deriving via Marshal.EquivStorable Lowered_same_name instance BG.Storable Lowered_same_name

deriving via Struct.IsStructViaReadRaw Lowered_same_name instance Struct.IsStruct Lowered_same_name

{-| __C declaration:__ @a@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 28:40@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "lowered_same_name_a" Lowered_same_name ty where

  hasField =
    \x0 ->
      ( \y1 -> Lowered_same_name {lowered_same_name_a = y1}
      , BG.getField @"lowered_same_name_a" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "lowered_same_name_a" (BG.Ptr Lowered_same_name) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"lowered_same_name_a")

instance HasCField.HasCField Lowered_same_name "lowered_same_name_a" where

  type CFieldType Lowered_same_name "lowered_same_name_a" =
    BG.CInt

  offset# = \_ -> \_ -> 0
