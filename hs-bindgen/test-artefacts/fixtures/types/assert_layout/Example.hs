{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE ExplicitForAll #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE UndecidableInstances #-}
{-# OPTIONS_HADDOCK prune #-}

module Example
    ( Example.Regular(..)
    , Example.Number(..)
    , Example.Color(..)
    , pattern Example.RED
    , pattern Example.GREEN
    , pattern Example.BLUE
    , Example.Packed(..)
    , Example.With_regular(..)
    , Example.Bitfields(..)
    , Example.Flexible_Aux(..)
    , Example.Flexible
    , Example.Indirect_anon'y_anon'i(..)
    , Example.Indirect_anon'y(..)
    , Example.Indirect_named(..)
    , Example.Indirect(..)
    , Example.Only_typedef(..)
    , Example.Same_name(..)
    , Example.Other_name(..)
    , Example.Aligned_typedef(..)
    , Example.Aligned_other_name(..)
    , Example.Lowered_typedef(..)
    , Example.Const_typedef(..)
    , Example.Deprecated_struct(..)
    , Example.Deprecated_field(..)
    , Example.Macro_type(..)
    , Example.macro_type
    , Example.Macro_field(..)
    , Example.skipped
    )
  where

import qualified HsBindgen.Runtime.BitfieldPtr as BitfieldPtr
import qualified HsBindgen.Runtime.CEnum as CEnum
import qualified HsBindgen.Runtime.ConstantArray as CA
import qualified HsBindgen.Runtime.FLAM as FLAM
import qualified HsBindgen.Runtime.HasCBitfield as HasCBitfield
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import qualified HsBindgen.Runtime.Union as Union
import Prelude ((<*>), (>>), Eq, Int, Ord, Read, Show, pure, type (~))

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/assert_layout.h>"
  , "#pragma GCC diagnostic push"
  , "#pragma GCC diagnostic ignored \"-Wdeprecated-declarations\""
  , "_Static_assert(sizeof(struct regular) == 40, \"hs-bindgen: the size of 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(struct regular) == 8, \"hs-bindgen: the alignment of 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct regular, c) == 0, \"hs-bindgen: the offset of 'c' in 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct regular *)0)->c) == 1, \"hs-bindgen: the size of 'c' in 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct regular, d) == 8, \"hs-bindgen: the offset of 'd' in 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct regular *)0)->d) == 8, \"hs-bindgen: the size of 'd' in 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct regular, p) == 16, \"hs-bindgen: the offset of 'p' in 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct regular *)0)->p) == 8, \"hs-bindgen: the size of 'p' in 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct regular, a) == 24, \"hs-bindgen: the offset of 'a' in 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct regular *)0)->a) == 12, \"hs-bindgen: the size of 'a' in 'struct regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(union number) == 8, \"hs-bindgen: the size of 'union number' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(union number) == 8, \"hs-bindgen: the alignment of 'union number' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(union number, c) == 0, \"hs-bindgen: the offset of 'c' in 'union number' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((union number *)0)->c) == 1, \"hs-bindgen: the size of 'c' in 'union number' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(union number, d) == 0, \"hs-bindgen: the offset of 'd' in 'union number' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((union number *)0)->d) == 8, \"hs-bindgen: the size of 'd' in 'union number' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(enum color) == 4, \"hs-bindgen: the size of 'enum color' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(enum color) == 4, \"hs-bindgen: the alignment of 'enum color' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct packed) == 9, \"hs-bindgen: the size of 'struct packed' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(struct packed) == 1, \"hs-bindgen: the alignment of 'struct packed' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct packed, c) == 0, \"hs-bindgen: the offset of 'c' in 'struct packed' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct packed *)0)->c) == 1, \"hs-bindgen: the size of 'c' in 'struct packed' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct packed, d) == 1, \"hs-bindgen: the offset of 'd' in 'struct packed' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct packed *)0)->d) == 8, \"hs-bindgen: the size of 'd' in 'struct packed' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct with_regular) == 48, \"hs-bindgen: the size of 'struct with_regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(struct with_regular) == 8, \"hs-bindgen: the alignment of 'struct with_regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct with_regular, c) == 0, \"hs-bindgen: the offset of 'c' in 'struct with_regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct with_regular *)0)->c) == 1, \"hs-bindgen: the size of 'c' in 'struct with_regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct with_regular, r) == 8, \"hs-bindgen: the offset of 'r' in 'struct with_regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct with_regular *)0)->r) == 40, \"hs-bindgen: the size of 'r' in 'struct with_regular' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct bitfields) == 8, \"hs-bindgen: the size of 'struct bitfields' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(struct bitfields) == 4, \"hs-bindgen: the alignment of 'struct bitfields' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct bitfields, c) == 4, \"hs-bindgen: the offset of 'c' in 'struct bitfields' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct bitfields *)0)->c) == 4, \"hs-bindgen: the size of 'c' in 'struct bitfields' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct flexible) == 4, \"hs-bindgen: the size of 'struct flexible' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(struct flexible) == 4, \"hs-bindgen: the alignment of 'struct flexible' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct flexible, len) == 0, \"hs-bindgen: the offset of 'len' in 'struct flexible' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct flexible *)0)->len) == 4, \"hs-bindgen: the size of 'len' in 'struct flexible' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct flexible, data) == 4, \"hs-bindgen: the offset of 'data' in 'struct flexible' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct indirect) == 16, \"hs-bindgen: the size of 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(struct indirect) == 4, \"hs-bindgen: the alignment of 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct indirect, x) == 0, \"hs-bindgen: the offset of 'x' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct indirect *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct indirect, y) == 4, \"hs-bindgen: the offset of 'y' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct indirect *)0)->y) == 4, \"hs-bindgen: the size of 'y' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct indirect, i) == 8, \"hs-bindgen: the offset of 'i' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct indirect *)0)->i) == 4, \"hs-bindgen: the size of 'i' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct indirect, f) == 8, \"hs-bindgen: the offset of 'f' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct indirect *)0)->f) == 4, \"hs-bindgen: the size of 'f' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct indirect, named) == 12, \"hs-bindgen: the offset of 'named' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct indirect *)0)->named) == 4, \"hs-bindgen: the size of 'named' in 'struct indirect' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(only_typedef) == 4, \"hs-bindgen: the size of 'only_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(only_typedef) == 4, \"hs-bindgen: the alignment of 'only_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(only_typedef, x) == 0, \"hs-bindgen: the offset of 'x' in 'only_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((only_typedef *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'only_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(same_name) == 4, \"hs-bindgen: the size of 'same_name' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(same_name) == 4, \"hs-bindgen: the alignment of 'same_name' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(same_name, x) == 0, \"hs-bindgen: the offset of 'x' in 'same_name' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((same_name *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'same_name' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct tag) == 4, \"hs-bindgen: the size of 'struct tag' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(other_name) == 4, \"hs-bindgen: the alignment of 'other_name' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct tag, x) == 0, \"hs-bindgen: the offset of 'x' in 'struct tag' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct tag *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'struct tag' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(aligned_typedef) == 4, \"hs-bindgen: the size of 'aligned_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(aligned_typedef) == 16, \"hs-bindgen: the alignment of 'aligned_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(aligned_typedef, x) == 0, \"hs-bindgen: the offset of 'x' in 'aligned_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((aligned_typedef *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'aligned_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct aligned_tag) == 4, \"hs-bindgen: the size of 'struct aligned_tag' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(aligned_other_name) == 16, \"hs-bindgen: the alignment of 'aligned_other_name' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct aligned_tag, x) == 0, \"hs-bindgen: the offset of 'x' in 'struct aligned_tag' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct aligned_tag *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'struct aligned_tag' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(lowered_typedef) == 4, \"hs-bindgen: the size of 'lowered_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(lowered_typedef, x) == 0, \"hs-bindgen: the offset of 'x' in 'lowered_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((lowered_typedef *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'lowered_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(const_typedef) == 4, \"hs-bindgen: the size of 'const_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(const_typedef) == 4, \"hs-bindgen: the alignment of 'const_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(const_typedef, x) == 0, \"hs-bindgen: the offset of 'x' in 'const_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((const_typedef *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'const_typedef' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct deprecated_struct) == 4, \"hs-bindgen: the size of 'struct deprecated_struct' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(struct deprecated_struct) == 4, \"hs-bindgen: the alignment of 'struct deprecated_struct' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct deprecated_struct, x) == 0, \"hs-bindgen: the offset of 'x' in 'struct deprecated_struct' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct deprecated_struct *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'struct deprecated_struct' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct deprecated_field) == 4, \"hs-bindgen: the size of 'struct deprecated_field' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(struct deprecated_field) == 4, \"hs-bindgen: the alignment of 'struct deprecated_field' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct deprecated_field, x) == 0, \"hs-bindgen: the offset of 'x' in 'struct deprecated_field' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct deprecated_field *)0)->x) == 4, \"hs-bindgen: the size of 'x' in 'struct deprecated_field' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(struct macro_field) == 8, \"hs-bindgen: the size of 'struct macro_field' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(_Alignof(struct macro_field) == 4, \"hs-bindgen: the alignment of 'struct macro_field' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(__builtin_offsetof(struct macro_field, kept) == 0, \"hs-bindgen: the offset of 'kept' in 'struct macro_field' differs from the bindings; regenerate them for this platform and header\");"
  , "_Static_assert(sizeof(((struct macro_field *)0)->kept) == 4, \"hs-bindgen: the size of 'kept' in 'struct macro_field' differs from the bindings; regenerate them for this platform and header\");"
  , "#pragma GCC diagnostic pop"
  ]))

{-| __C declaration:__ @struct regular@

    __defined at:__ @types\/assert_layout.h 6:8@

    __exported by:__ @types\/assert_layout.h@
-}
data Regular = Regular
  { regular_c :: BG.CChar
    {- ^ __C declaration:__ @c@

         __defined at:__ @types\/assert_layout.h 6:23@

         __exported by:__ @types\/assert_layout.h@
    -}
  , regular_d :: BG.CDouble
    {- ^ __C declaration:__ @d@

         __defined at:__ @types\/assert_layout.h 6:33@

         __exported by:__ @types\/assert_layout.h@
    -}
  , regular_p :: BG.Ptr BG.CInt
    {- ^ __C declaration:__ @p@

         __defined at:__ @types\/assert_layout.h 6:41@

         __exported by:__ @types\/assert_layout.h@
    -}
  , regular_a :: CA.ConstantArray 3 BG.CInt
    {- ^ __C declaration:__ @a@

         __defined at:__ @types\/assert_layout.h 6:48@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Regular where

  staticSizeOf = \_ -> (40 :: Int)

  staticAlignment = \_ -> (8 :: Int)

instance Marshal.ReadRaw Regular where

  readRaw =
    \ptr0 ->
          pure Regular
      <*> HasCField.readRaw (BG.Proxy @"regular_c") ptr0
      <*> HasCField.readRaw (BG.Proxy @"regular_d") ptr0
      <*> HasCField.readRaw (BG.Proxy @"regular_p") ptr0
      <*> HasCField.readRaw (BG.Proxy @"regular_a") ptr0

instance Marshal.WriteRaw Regular where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Regular regular_c2 regular_d3 regular_p4 regular_a5 ->
               HasCField.writeRaw (BG.Proxy @"regular_c") ptr0 regular_c2
            >> HasCField.writeRaw (BG.Proxy @"regular_d") ptr0 regular_d3
            >> HasCField.writeRaw (BG.Proxy @"regular_p") ptr0 regular_p4
            >> HasCField.writeRaw (BG.Proxy @"regular_a") ptr0 regular_a5

deriving via Marshal.EquivStorable Regular instance BG.Storable Regular

deriving via Struct.IsStructViaReadRaw Regular instance Struct.IsStruct Regular

{-| __C declaration:__ @c@

    __defined at:__ @types\/assert_layout.h 6:23@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CChar
         ) => BG.CompatHasField.HasField "regular_c" Regular ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Regular { regular_c = y1
                  , regular_d = BG.getField @"regular_d" x0
                  , regular_p = BG.getField @"regular_p" x0
                  , regular_a = BG.getField @"regular_a" x0
                  }
      , BG.getField @"regular_c" x0
      )

instance ( ty ~ BG.CChar
         ) => BG.HasField "regular_c" (BG.Ptr Regular) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"regular_c")

instance HasCField.HasCField Regular "regular_c" where

  type CFieldType Regular "regular_c" = BG.CChar

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @d@

    __defined at:__ @types\/assert_layout.h 6:33@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CDouble
         ) => BG.CompatHasField.HasField "regular_d" Regular ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Regular { regular_d = y1
                  , regular_c = BG.getField @"regular_c" x0
                  , regular_p = BG.getField @"regular_p" x0
                  , regular_a = BG.getField @"regular_a" x0
                  }
      , BG.getField @"regular_d" x0
      )

instance ( ty ~ BG.CDouble
         ) => BG.HasField "regular_d" (BG.Ptr Regular) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"regular_d")

instance HasCField.HasCField Regular "regular_d" where

  type CFieldType Regular "regular_d" = BG.CDouble

  offset# = \_ -> \_ -> 8

{-| __C declaration:__ @p@

    __defined at:__ @types\/assert_layout.h 6:41@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.Ptr BG.CInt
         ) => BG.CompatHasField.HasField "regular_p" Regular ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Regular { regular_p = y1
                  , regular_c = BG.getField @"regular_c" x0
                  , regular_d = BG.getField @"regular_d" x0
                  , regular_a = BG.getField @"regular_a" x0
                  }
      , BG.getField @"regular_p" x0
      )

instance ( ty ~ BG.Ptr BG.CInt
         ) => BG.HasField "regular_p" (BG.Ptr Regular) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"regular_p")

instance HasCField.HasCField Regular "regular_p" where

  type CFieldType Regular "regular_p" = BG.Ptr BG.CInt

  offset# = \_ -> \_ -> 16

{-| __C declaration:__ @a@

    __defined at:__ @types\/assert_layout.h 6:48@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ CA.ConstantArray 3 BG.CInt
         ) => BG.CompatHasField.HasField "regular_a" Regular ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Regular { regular_a = y1
                  , regular_c = BG.getField @"regular_c" x0
                  , regular_d = BG.getField @"regular_d" x0
                  , regular_p = BG.getField @"regular_p" x0
                  }
      , BG.getField @"regular_a" x0
      )

instance ( ty ~ CA.ConstantArray 3 BG.CInt
         ) => BG.HasField "regular_a" (BG.Ptr Regular) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"regular_a")

instance HasCField.HasCField Regular "regular_a" where

  type CFieldType Regular "regular_a" =
    CA.ConstantArray 3 BG.CInt

  offset# = \_ -> \_ -> 24

{-| __C declaration:__ @union number@

    __defined at:__ @types\/assert_layout.h 8:7@

    __exported by:__ @types\/assert_layout.h@
-}
newtype Number = Number
  { unwrapNumber :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 8 8 instance Marshal.StaticSize Number

deriving via BG.SizedByteArray 8 8 instance Marshal.ReadRaw Number

deriving via BG.SizedByteArray 8 8 instance Marshal.WriteRaw Number

deriving via Marshal.EquivStorable Number instance BG.Storable Number

deriving via BG.SizedByteArray 8 8 instance Union.IsUnion Number

{-| __C declaration:__ @c@

    __defined at:__ @types\/assert_layout.h 8:21@

    __exported by:__ @types\/assert_layout.h@
-}
instance (ty ~ BG.CChar) => BG.HasField "number_c" Number ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @c@

    __defined at:__ @types\/assert_layout.h 8:21@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CChar
         ) => BG.CompatHasField.HasField "number_c" Number ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"number_c" x0)

instance ( ty ~ BG.CChar
         ) => BG.HasField "number_c" (BG.Ptr Number) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"number_c")

instance HasCField.HasCField Number "number_c" where

  type CFieldType Number "number_c" = BG.CChar

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @d@

    __defined at:__ @types\/assert_layout.h 8:31@

    __exported by:__ @types\/assert_layout.h@
-}
instance (ty ~ BG.CDouble) => BG.HasField "number_d" Number ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @d@

    __defined at:__ @types\/assert_layout.h 8:31@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CDouble
         ) => BG.CompatHasField.HasField "number_d" Number ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"number_d" x0)

instance ( ty ~ BG.CDouble
         ) => BG.HasField "number_d" (BG.Ptr Number) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"number_d")

instance HasCField.HasCField Number "number_d" where

  type CFieldType Number "number_d" = BG.CDouble

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @enum color@

    __defined at:__ @types\/assert_layout.h 10:6@

    __exported by:__ @types\/assert_layout.h@
-}
newtype Color = Color
  { unwrapColor :: BG.CUInt
  }
  deriving stock (Eq, BG.Generic, Ord)
  deriving newtype (BG.Bitfield, BG.HasFFIType)

instance Marshal.StaticSize Color where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Color where

  readRaw =
    \ptr0 ->
          pure Color
      <*> Marshal.readRawByteOff ptr0 (0 :: Int)

instance Marshal.WriteRaw Color where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Color unwrapColor2 ->
            Marshal.writeRawByteOff ptr0 (0 :: Int) unwrapColor2

deriving via Marshal.EquivStorable Color instance BG.Storable Color

deriving via BG.CUInt instance BG.Prim Color

instance CEnum.CEnum Color where

  type CEnumZ Color = BG.CUInt

  toCEnum = Color

  fromCEnum = BG.getField @"unwrapColor"

  declaredValues =
    \_ ->
      CEnum.declaredValuesFromList [(0, BG.singleton "RED"), (1, BG.singleton "GREEN"), (2, BG.singleton "BLUE")]

  showsUndeclared =
    CEnum.showsWrappedUndeclared "Color"

  readPrecUndeclared =
    CEnum.readPrecWrappedUndeclared "Color"

  isDeclared = CEnum.seqIsDeclared

  mkDeclared = CEnum.seqMkDeclared

instance CEnum.SequentialCEnum Color where

  minDeclaredValue = RED

  maxDeclaredValue = BLUE

instance Show Color where

  showsPrec = CEnum.shows

instance Read Color where

  readPrec = CEnum.readPrec

  readList = BG.readListDefault

  readListPrec = BG.readListPrecDefault

instance ( ty ~ BG.CUInt
         ) => BG.CompatHasField.HasField "unwrapColor" Color ty where

  hasField =
    \x0 ->
      (\y1 ->
         Color {unwrapColor = y1}, BG.getField @"unwrapColor" x0)

instance ( ty ~ BG.CUInt
         ) => BG.HasField "unwrapColor" (BG.Ptr Color) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"unwrapColor")

instance HasCField.HasCField Color "unwrapColor" where

  type CFieldType Color "unwrapColor" = BG.CUInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @RED@

    __defined at:__ @types\/assert_layout.h 10:14@

    __exported by:__ @types\/assert_layout.h@
-}
pattern RED :: Color
pattern RED = Color 0

{-| __C declaration:__ @GREEN@

    __defined at:__ @types\/assert_layout.h 10:19@

    __exported by:__ @types\/assert_layout.h@
-}
pattern GREEN :: Color
pattern GREEN = Color 1

{-| __C declaration:__ @BLUE@

    __defined at:__ @types\/assert_layout.h 10:26@

    __exported by:__ @types\/assert_layout.h@
-}
pattern BLUE :: Color
pattern BLUE = Color 2

{-| __C declaration:__ @struct packed@

    __defined at:__ @types\/assert_layout.h 12:32@

    __exported by:__ @types\/assert_layout.h@
-}
data Packed = Packed
  { packed_c :: BG.CChar
    {- ^ __C declaration:__ @c@

         __defined at:__ @types\/assert_layout.h 12:46@

         __exported by:__ @types\/assert_layout.h@
    -}
  , packed_d :: BG.CDouble
    {- ^ __C declaration:__ @d@

         __defined at:__ @types\/assert_layout.h 12:56@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Packed where

  staticSizeOf = \_ -> (9 :: Int)

  staticAlignment = \_ -> (1 :: Int)

instance Marshal.ReadRaw Packed where

  readRaw =
    \ptr0 ->
          pure Packed
      <*> HasCField.readRaw (BG.Proxy @"packed_c") ptr0
      <*> HasCField.readRaw (BG.Proxy @"packed_d") ptr0

instance Marshal.WriteRaw Packed where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Packed packed_c2 packed_d3 ->
               HasCField.writeRaw (BG.Proxy @"packed_c") ptr0 packed_c2
            >> HasCField.writeRaw (BG.Proxy @"packed_d") ptr0 packed_d3

deriving via Marshal.EquivStorable Packed instance BG.Storable Packed

deriving via Struct.IsStructViaReadRaw Packed instance Struct.IsStruct Packed

{-| __C declaration:__ @c@

    __defined at:__ @types\/assert_layout.h 12:46@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CChar
         ) => BG.CompatHasField.HasField "packed_c" Packed ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Packed {packed_c = y1, packed_d = BG.getField @"packed_d" x0}
      , BG.getField @"packed_c" x0
      )

instance ( ty ~ BG.CChar
         ) => BG.HasField "packed_c" (BG.Ptr Packed) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"packed_c")

instance HasCField.HasCField Packed "packed_c" where

  type CFieldType Packed "packed_c" = BG.CChar

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @d@

    __defined at:__ @types\/assert_layout.h 12:56@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CDouble
         ) => BG.CompatHasField.HasField "packed_d" Packed ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Packed {packed_d = y1, packed_c = BG.getField @"packed_c" x0}
      , BG.getField @"packed_d" x0
      )

instance ( ty ~ BG.CDouble
         ) => BG.HasField "packed_d" (BG.Ptr Packed) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"packed_d")

instance HasCField.HasCField Packed "packed_d" where

  type CFieldType Packed "packed_d" = BG.CDouble

  offset# = \_ -> \_ -> 1

{-| __C declaration:__ @struct with_regular@

    __defined at:__ @types\/assert_layout.h 14:8@

    __exported by:__ @types\/assert_layout.h@
-}
data With_regular = With_regular
  { with_regular_c :: BG.CChar
    {- ^ __C declaration:__ @c@

         __defined at:__ @types\/assert_layout.h 14:28@

         __exported by:__ @types\/assert_layout.h@
    -}
  , with_regular_r :: Regular
    {- ^ __C declaration:__ @r@

         __defined at:__ @types\/assert_layout.h 14:46@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize With_regular where

  staticSizeOf = \_ -> (48 :: Int)

  staticAlignment = \_ -> (8 :: Int)

instance Marshal.ReadRaw With_regular where

  readRaw =
    \ptr0 ->
          pure With_regular
      <*> HasCField.readRaw (BG.Proxy @"with_regular_c") ptr0
      <*> HasCField.readRaw (BG.Proxy @"with_regular_r") ptr0

instance Marshal.WriteRaw With_regular where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          With_regular with_regular_c2 with_regular_r3 ->
               HasCField.writeRaw (BG.Proxy @"with_regular_c") ptr0 with_regular_c2
            >> HasCField.writeRaw (BG.Proxy @"with_regular_r") ptr0 with_regular_r3

deriving via Marshal.EquivStorable With_regular instance BG.Storable With_regular

deriving via Struct.IsStructViaReadRaw With_regular instance Struct.IsStruct With_regular

{-| __C declaration:__ @c@

    __defined at:__ @types\/assert_layout.h 14:28@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CChar
         ) => BG.CompatHasField.HasField "with_regular_c" With_regular ty where

  hasField =
    \x0 ->
      ( \y1 ->
          With_regular {with_regular_c = y1, with_regular_r = BG.getField @"with_regular_r" x0}
      , BG.getField @"with_regular_c" x0
      )

instance ( ty ~ BG.CChar
         ) => BG.HasField "with_regular_c" (BG.Ptr With_regular) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"with_regular_c")

instance HasCField.HasCField With_regular "with_regular_c" where

  type CFieldType With_regular "with_regular_c" =
    BG.CChar

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @r@

    __defined at:__ @types\/assert_layout.h 14:46@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ Regular
         ) => BG.CompatHasField.HasField "with_regular_r" With_regular ty where

  hasField =
    \x0 ->
      ( \y1 ->
          With_regular {with_regular_r = y1, with_regular_c = BG.getField @"with_regular_c" x0}
      , BG.getField @"with_regular_r" x0
      )

instance ( ty ~ Regular
         ) => BG.HasField "with_regular_r" (BG.Ptr With_regular) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"with_regular_r")

instance HasCField.HasCField With_regular "with_regular_r" where

  type CFieldType With_regular "with_regular_r" =
    Regular

  offset# = \_ -> \_ -> 8

{-| __C declaration:__ @struct bitfields@

    __defined at:__ @types\/assert_layout.h 18:8@

    __exported by:__ @types\/assert_layout.h@
-}
data Bitfields = Bitfields
  { bitfields_a :: BG.CUInt
    {- ^ __C declaration:__ @a@

         __defined at:__ @types\/assert_layout.h 18:29@

         __exported by:__ @types\/assert_layout.h@
    -}
  , bitfields_b :: BG.CUInt
    {- ^ __C declaration:__ @b@

         __defined at:__ @types\/assert_layout.h 18:45@

         __exported by:__ @types\/assert_layout.h@
    -}
  , bitfields_c :: BG.CInt
    {- ^ __C declaration:__ @c@

         __defined at:__ @types\/assert_layout.h 18:56@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Bitfields where

  staticSizeOf = \_ -> (8 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Bitfields where

  readRaw =
    \ptr0 ->
          pure Bitfields
      <*> HasCBitfield.peek (BG.Proxy @"bitfields_a") ptr0
      <*> HasCBitfield.peek (BG.Proxy @"bitfields_b") ptr0
      <*> HasCField.readRaw (BG.Proxy @"bitfields_c") ptr0

instance Marshal.WriteRaw Bitfields where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Bitfields bitfields_a2 bitfields_b3 bitfields_c4 ->
               HasCBitfield.poke (BG.Proxy @"bitfields_a") ptr0 bitfields_a2
            >> HasCBitfield.poke (BG.Proxy @"bitfields_b") ptr0 bitfields_b3
            >> HasCField.writeRaw (BG.Proxy @"bitfields_c") ptr0 bitfields_c4

deriving via Marshal.EquivStorable Bitfields instance BG.Storable Bitfields

deriving via Struct.IsStructViaReadRaw Bitfields instance Struct.IsStruct Bitfields

{-| __C declaration:__ @a@

    __defined at:__ @types\/assert_layout.h 18:29@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CUInt
         ) => BG.CompatHasField.HasField "bitfields_a" Bitfields ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Bitfields { bitfields_a = y1
                    , bitfields_b = BG.getField @"bitfields_b" x0
                    , bitfields_c = BG.getField @"bitfields_c" x0
                    }
      , BG.getField @"bitfields_a" x0
      )

instance ( ty ~ BG.CUInt
         ) => BG.HasField "bitfields_a" (BG.Ptr Bitfields) (BitfieldPtr.BitfieldPtr ty) where

  getField =
    HasCBitfield.toPtr (BG.Proxy @"bitfields_a")

instance HasCBitfield.HasCBitfield Bitfields "bitfields_a" where

  type CBitfieldType Bitfields "bitfields_a" = BG.CUInt

  bitfieldOffset# = \_ -> \_ -> 0

  bitfieldWidth# = \_ -> \_ -> 3

{-| __C declaration:__ @b@

    __defined at:__ @types\/assert_layout.h 18:45@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CUInt
         ) => BG.CompatHasField.HasField "bitfields_b" Bitfields ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Bitfields { bitfields_b = y1
                    , bitfields_a = BG.getField @"bitfields_a" x0
                    , bitfields_c = BG.getField @"bitfields_c" x0
                    }
      , BG.getField @"bitfields_b" x0
      )

instance ( ty ~ BG.CUInt
         ) => BG.HasField "bitfields_b" (BG.Ptr Bitfields) (BitfieldPtr.BitfieldPtr ty) where

  getField =
    HasCBitfield.toPtr (BG.Proxy @"bitfields_b")

instance HasCBitfield.HasCBitfield Bitfields "bitfields_b" where

  type CBitfieldType Bitfields "bitfields_b" = BG.CUInt

  bitfieldOffset# = \_ -> \_ -> 3

  bitfieldWidth# = \_ -> \_ -> 5

{-| __C declaration:__ @c@

    __defined at:__ @types\/assert_layout.h 18:56@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "bitfields_c" Bitfields ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Bitfields { bitfields_c = y1
                    , bitfields_a = BG.getField @"bitfields_a" x0
                    , bitfields_b = BG.getField @"bitfields_b" x0
                    }
      , BG.getField @"bitfields_c" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "bitfields_c" (BG.Ptr Bitfields) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"bitfields_c")

instance HasCField.HasCField Bitfields "bitfields_c" where

  type CFieldType Bitfields "bitfields_c" = BG.CInt

  offset# = \_ -> \_ -> 4

{-| __C declaration:__ @struct flexible@

    __defined at:__ @types\/assert_layout.h 20:8@

    __exported by:__ @types\/assert_layout.h@
-}
data Flexible_Aux = Flexible
  { flexible_len :: BG.CInt
    {- ^ __C declaration:__ @len@

         __defined at:__ @types\/assert_layout.h 20:23@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Flexible_Aux where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Flexible_Aux where

  readRaw =
    \ptr0 ->
          pure Flexible
      <*> HasCField.readRaw (BG.Proxy @"flexible_len") ptr0

instance Marshal.WriteRaw Flexible_Aux where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Flexible flexible_len2 ->
            HasCField.writeRaw (BG.Proxy @"flexible_len") ptr0 flexible_len2

deriving via Marshal.EquivStorable Flexible_Aux instance BG.Storable Flexible_Aux

deriving via Struct.IsStructViaReadRaw Flexible_Aux instance Struct.IsStruct Flexible_Aux

{-| __C declaration:__ @len@

    __defined at:__ @types\/assert_layout.h 20:23@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "flexible_len" Flexible_Aux ty where

  hasField =
    \x0 ->
      (\y1 ->
         Flexible {flexible_len = y1}, BG.getField @"flexible_len" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "flexible_len" (BG.Ptr Flexible_Aux) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"flexible_len")

instance HasCField.HasCField Flexible_Aux "flexible_len" where

  type CFieldType Flexible_Aux "flexible_len" = BG.CInt

  offset# = \_ -> \_ -> 0

instance FLAM.Offset BG.CChar Flexible_Aux where

  offset = \_proxy0 -> 4

{-| __C declaration:__ @struct flexible@

    __defined at:__ @types\/assert_layout.h 20:8@

    __exported by:__ @types\/assert_layout.h@
-}
type Flexible = FLAM.WithFlam BG.CChar Flexible_Aux

{-| __C declaration:__ @union \@indirect_anon\'y_anon\'i@

    __defined at:__ @types\/assert_layout.h 26:5@

    __exported by:__ @types\/assert_layout.h@
-}
newtype Indirect_anon'y_anon'i = Indirect_anon'y_anon'i
  { unwrapIndirect_anon'y_anon'i :: BG.ByteArray
  }
  deriving stock (BG.Generic)

deriving via BG.SizedByteArray 4 4 instance Marshal.StaticSize Indirect_anon'y_anon'i

deriving via BG.SizedByteArray 4 4 instance Marshal.ReadRaw Indirect_anon'y_anon'i

deriving via BG.SizedByteArray 4 4 instance Marshal.WriteRaw Indirect_anon'y_anon'i

deriving via Marshal.EquivStorable Indirect_anon'y_anon'i instance BG.Storable Indirect_anon'y_anon'i

deriving via BG.SizedByteArray 4 4 instance Union.IsUnion Indirect_anon'y_anon'i

{-| __C declaration:__ @i@

    __defined at:__ @types\/assert_layout.h 26:17@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.HasField "indirect_anon'y_anon'i_i" Indirect_anon'y_anon'i ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @i@

    __defined at:__ @types\/assert_layout.h 26:17@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "indirect_anon'y_anon'i_i" Indirect_anon'y_anon'i ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"indirect_anon'y_anon'i_i" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "indirect_anon'y_anon'i_i" (BG.Ptr Indirect_anon'y_anon'i) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"indirect_anon'y_anon'i_i")

instance HasCField.HasCField Indirect_anon'y_anon'i "indirect_anon'y_anon'i_i" where

  type CFieldType Indirect_anon'y_anon'i "indirect_anon'y_anon'i_i" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @f@

    __defined at:__ @types\/assert_layout.h 26:26@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CFloat
         ) => BG.HasField "indirect_anon'y_anon'i_f" Indirect_anon'y_anon'i ty where

  getField = BG.getUnionPayload

{-| __C declaration:__ @f@

    __defined at:__ @types\/assert_layout.h 26:26@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CFloat
         ) => BG.CompatHasField.HasField "indirect_anon'y_anon'i_f" Indirect_anon'y_anon'i ty where

  hasField =
    \x0 ->
      (\y1 ->
         BG.setUnionPayload y1 x0, BG.getField @"indirect_anon'y_anon'i_f" x0)

instance ( ty ~ BG.CFloat
         ) => BG.HasField "indirect_anon'y_anon'i_f" (BG.Ptr Indirect_anon'y_anon'i) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"indirect_anon'y_anon'i_f")

instance HasCField.HasCField Indirect_anon'y_anon'i "indirect_anon'y_anon'i_f" where

  type CFieldType Indirect_anon'y_anon'i "indirect_anon'y_anon'i_f" =
    BG.CFloat

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct \@indirect_anon\'y@

    __defined at:__ @types\/assert_layout.h 24:3@

    __exported by:__ @types\/assert_layout.h@
-}
data Indirect_anon'y = Indirect_anon'y
  { indirect_anon'y_y :: BG.CInt
    {- ^ __C declaration:__ @y@

         __defined at:__ @types\/assert_layout.h 25:9@

         __exported by:__ @types\/assert_layout.h@
    -}
  , indirect_anon'y_anon'i :: Indirect_anon'y_anon'i
    {- ^ __C declaration:__ @anon\'i@

         __defined at:__ @types\/assert_layout.h 26:5@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (BG.Generic)

instance Marshal.StaticSize Indirect_anon'y where

  staticSizeOf = \_ -> (8 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Indirect_anon'y where

  readRaw =
    \ptr0 ->
          pure Indirect_anon'y
      <*> HasCField.readRaw (BG.Proxy @"indirect_anon'y_y") ptr0
      <*> HasCField.readRaw (BG.Proxy @"indirect_anon'y_anon'i") ptr0

instance Marshal.WriteRaw Indirect_anon'y where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Indirect_anon'y indirect_anon'y_y2 indirect_anon'y_anon'i3 ->
               HasCField.writeRaw (BG.Proxy @"indirect_anon'y_y") ptr0 indirect_anon'y_y2
            >> HasCField.writeRaw (BG.Proxy @"indirect_anon'y_anon'i") ptr0 indirect_anon'y_anon'i3

deriving via Marshal.EquivStorable Indirect_anon'y instance BG.Storable Indirect_anon'y

deriving via Struct.IsStructViaReadRaw Indirect_anon'y instance Struct.IsStruct Indirect_anon'y

{-| __C declaration:__ @y@

    __defined at:__ @types\/assert_layout.h 25:9@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "indirect_anon'y_y" Indirect_anon'y ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Indirect_anon'y { indirect_anon'y_y = y1
                          , indirect_anon'y_anon'i = BG.getField @"indirect_anon'y_anon'i" x0
                          }
      , BG.getField @"indirect_anon'y_y" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "indirect_anon'y_y" (BG.Ptr Indirect_anon'y) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"indirect_anon'y_y")

instance HasCField.HasCField Indirect_anon'y "indirect_anon'y_y" where

  type CFieldType Indirect_anon'y "indirect_anon'y_y" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @anon\'i@

    __defined at:__ @types\/assert_layout.h 26:5@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ Indirect_anon'y_anon'i
         ) => BG.CompatHasField.HasField "indirect_anon'y_anon'i" Indirect_anon'y ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Indirect_anon'y { indirect_anon'y_anon'i = y1
                          , indirect_anon'y_y = BG.getField @"indirect_anon'y_y" x0
                          }
      , BG.getField @"indirect_anon'y_anon'i" x0
      )

instance ( ty ~ Indirect_anon'y_anon'i
         ) => BG.HasField "indirect_anon'y_anon'i" (BG.Ptr Indirect_anon'y) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"indirect_anon'y_anon'i")

instance HasCField.HasCField Indirect_anon'y "indirect_anon'y_anon'i" where

  type CFieldType Indirect_anon'y "indirect_anon'y_anon'i" =
    Indirect_anon'y_anon'i

  offset# = \_ -> \_ -> 4

{-| __C declaration:__ @i@

    __defined at:__ @types\/assert_layout.h 26:17@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.HasField "indirect_anon'y_i" Indirect_anon'y ty where

  getField =
    \x0 ->
      BG.getField @"indirect_anon'y_anon'i_i" (BG.getField @"indirect_anon'y_anon'i" x0)

{-| __C declaration:__ @i@

    __defined at:__ @types\/assert_layout.h 26:17@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "indirect_anon'y_i" Indirect_anon'y ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"indirect_anon'y_anon'i" x0 (\z2 ->
                                                                        BG.CompatHasField.setField @"indirect_anon'y_anon'i_i" z2 y1)
      , BG.getField @"indirect_anon'y_i" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "indirect_anon'y_i" (BG.Ptr Indirect_anon'y) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"indirect_anon'y_i")

instance HasCField.HasCField Indirect_anon'y "indirect_anon'y_i" where

  type CFieldType Indirect_anon'y "indirect_anon'y_i" =
    BG.CInt

  offset# = \_ -> \_ -> 4

{-| __C declaration:__ @f@

    __defined at:__ @types\/assert_layout.h 26:26@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CFloat
         ) => BG.HasField "indirect_anon'y_f" Indirect_anon'y ty where

  getField =
    \x0 ->
      BG.getField @"indirect_anon'y_anon'i_f" (BG.getField @"indirect_anon'y_anon'i" x0)

{-| __C declaration:__ @f@

    __defined at:__ @types\/assert_layout.h 26:26@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CFloat
         ) => BG.CompatHasField.HasField "indirect_anon'y_f" Indirect_anon'y ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"indirect_anon'y_anon'i" x0 (\z2 ->
                                                                        BG.CompatHasField.setField @"indirect_anon'y_anon'i_f" z2 y1)
      , BG.getField @"indirect_anon'y_f" x0
      )

instance ( ty ~ BG.CFloat
         ) => BG.HasField "indirect_anon'y_f" (BG.Ptr Indirect_anon'y) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"indirect_anon'y_f")

instance HasCField.HasCField Indirect_anon'y "indirect_anon'y_f" where

  type CFieldType Indirect_anon'y "indirect_anon'y_f" =
    BG.CFloat

  offset# = \_ -> \_ -> 4

{-| __C declaration:__ @struct \@indirect_named@

    __defined at:__ @types\/assert_layout.h 28:3@

    __exported by:__ @types\/assert_layout.h@
-}
data Indirect_named = Indirect_named
  { indirect_named_z :: BG.CInt
    {- ^ __C declaration:__ @z@

         __defined at:__ @types\/assert_layout.h 28:16@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Indirect_named where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Indirect_named where

  readRaw =
    \ptr0 ->
          pure Indirect_named
      <*> HasCField.readRaw (BG.Proxy @"indirect_named_z") ptr0

instance Marshal.WriteRaw Indirect_named where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Indirect_named indirect_named_z2 ->
            HasCField.writeRaw (BG.Proxy @"indirect_named_z") ptr0 indirect_named_z2

deriving via Marshal.EquivStorable Indirect_named instance BG.Storable Indirect_named

deriving via Struct.IsStructViaReadRaw Indirect_named instance Struct.IsStruct Indirect_named

{-| __C declaration:__ @z@

    __defined at:__ @types\/assert_layout.h 28:16@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "indirect_named_z" Indirect_named ty where

  hasField =
    \x0 ->
      ( \y1 -> Indirect_named {indirect_named_z = y1}
      , BG.getField @"indirect_named_z" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "indirect_named_z" (BG.Ptr Indirect_named) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"indirect_named_z")

instance HasCField.HasCField Indirect_named "indirect_named_z" where

  type CFieldType Indirect_named "indirect_named_z" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct indirect@

    __defined at:__ @types\/assert_layout.h 22:8@

    __exported by:__ @types\/assert_layout.h@
-}
data Indirect = Indirect
  { indirect_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 23:7@

         __exported by:__ @types\/assert_layout.h@
    -}
  , indirect_anon'y :: Indirect_anon'y
    {- ^ __C declaration:__ @anon\'y@

         __defined at:__ @types\/assert_layout.h 24:3@

         __exported by:__ @types\/assert_layout.h@
    -}
  , indirect_named :: Indirect_named
    {- ^ __C declaration:__ @named@

         __defined at:__ @types\/assert_layout.h 28:21@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (BG.Generic)

instance Marshal.StaticSize Indirect where

  staticSizeOf = \_ -> (16 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Indirect where

  readRaw =
    \ptr0 ->
          pure Indirect
      <*> HasCField.readRaw (BG.Proxy @"indirect_x") ptr0
      <*> HasCField.readRaw (BG.Proxy @"indirect_anon'y") ptr0
      <*> HasCField.readRaw (BG.Proxy @"indirect_named") ptr0

instance Marshal.WriteRaw Indirect where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Indirect indirect_x2 indirect_anon'y3 indirect_named4 ->
               HasCField.writeRaw (BG.Proxy @"indirect_x") ptr0 indirect_x2
            >> HasCField.writeRaw (BG.Proxy @"indirect_anon'y") ptr0 indirect_anon'y3
            >> HasCField.writeRaw (BG.Proxy @"indirect_named") ptr0 indirect_named4

deriving via Marshal.EquivStorable Indirect instance BG.Storable Indirect

deriving via Struct.IsStructViaReadRaw Indirect instance Struct.IsStruct Indirect

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 23:7@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "indirect_x" Indirect ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Indirect { indirect_x = y1
                   , indirect_anon'y = BG.getField @"indirect_anon'y" x0
                   , indirect_named = BG.getField @"indirect_named" x0
                   }
      , BG.getField @"indirect_x" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "indirect_x" (BG.Ptr Indirect) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"indirect_x")

instance HasCField.HasCField Indirect "indirect_x" where

  type CFieldType Indirect "indirect_x" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @anon\'y@

    __defined at:__ @types\/assert_layout.h 24:3@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ Indirect_anon'y
         ) => BG.CompatHasField.HasField "indirect_anon'y" Indirect ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Indirect { indirect_anon'y = y1
                   , indirect_x = BG.getField @"indirect_x" x0
                   , indirect_named = BG.getField @"indirect_named" x0
                   }
      , BG.getField @"indirect_anon'y" x0
      )

instance ( ty ~ Indirect_anon'y
         ) => BG.HasField "indirect_anon'y" (BG.Ptr Indirect) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"indirect_anon'y")

instance HasCField.HasCField Indirect "indirect_anon'y" where

  type CFieldType Indirect "indirect_anon'y" =
    Indirect_anon'y

  offset# = \_ -> \_ -> 4

{-| __C declaration:__ @y@

    __defined at:__ @types\/assert_layout.h 25:9@

    __exported by:__ @types\/assert_layout.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "indirect_y" Indirect ty where

  getField =
    \x0 ->
      BG.getField @"indirect_anon'y_y" (BG.getField @"indirect_anon'y" x0)

{-| __C declaration:__ @y@

    __defined at:__ @types\/assert_layout.h 25:9@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "indirect_y" Indirect ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"indirect_anon'y" x0 (\z2 ->
                                                                 BG.CompatHasField.setField @"indirect_anon'y_y" z2 y1)
      , BG.getField @"indirect_y" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "indirect_y" (BG.Ptr Indirect) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"indirect_y")

instance HasCField.HasCField Indirect "indirect_y" where

  type CFieldType Indirect "indirect_y" = BG.CInt

  offset# = \_ -> \_ -> 4

{-| __C declaration:__ @i@

    __defined at:__ @types\/assert_layout.h 26:17@

    __exported by:__ @types\/assert_layout.h@
-}
instance (ty ~ BG.CInt) => BG.HasField "indirect_i" Indirect ty where

  getField =
    \x0 ->
      BG.getField @"indirect_anon'y_i" (BG.getField @"indirect_anon'y" x0)

{-| __C declaration:__ @i@

    __defined at:__ @types\/assert_layout.h 26:17@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "indirect_i" Indirect ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"indirect_anon'y" x0 (\z2 ->
                                                                 BG.CompatHasField.setField @"indirect_anon'y_i" z2 y1)
      , BG.getField @"indirect_i" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "indirect_i" (BG.Ptr Indirect) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"indirect_i")

instance HasCField.HasCField Indirect "indirect_i" where

  type CFieldType Indirect "indirect_i" = BG.CInt

  offset# = \_ -> \_ -> 8

{-| __C declaration:__ @f@

    __defined at:__ @types\/assert_layout.h 26:26@

    __exported by:__ @types\/assert_layout.h@
-}
instance (ty ~ BG.CFloat) => BG.HasField "indirect_f" Indirect ty where

  getField =
    \x0 ->
      BG.getField @"indirect_anon'y_f" (BG.getField @"indirect_anon'y" x0)

{-| __C declaration:__ @f@

    __defined at:__ @types\/assert_layout.h 26:26@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CFloat
         ) => BG.CompatHasField.HasField "indirect_f" Indirect ty where

  hasField =
    \x0 ->
      ( \y1 ->
          BG.CompatHasField.modifyField @"indirect_anon'y" x0 (\z2 ->
                                                                 BG.CompatHasField.setField @"indirect_anon'y_f" z2 y1)
      , BG.getField @"indirect_f" x0
      )

instance ( ty ~ BG.CFloat
         ) => BG.HasField "indirect_f" (BG.Ptr Indirect) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"indirect_f")

instance HasCField.HasCField Indirect "indirect_f" where

  type CFieldType Indirect "indirect_f" = BG.CFloat

  offset# = \_ -> \_ -> 8

{-| __C declaration:__ @named@

    __defined at:__ @types\/assert_layout.h 28:21@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ Indirect_named
         ) => BG.CompatHasField.HasField "indirect_named" Indirect ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Indirect { indirect_named = y1
                   , indirect_x = BG.getField @"indirect_x" x0
                   , indirect_anon'y = BG.getField @"indirect_anon'y" x0
                   }
      , BG.getField @"indirect_named" x0
      )

instance ( ty ~ Indirect_named
         ) => BG.HasField "indirect_named" (BG.Ptr Indirect) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"indirect_named")

instance HasCField.HasCField Indirect "indirect_named" where

  type CFieldType Indirect "indirect_named" =
    Indirect_named

  offset# = \_ -> \_ -> 12

{-| __C declaration:__ @struct only_typedef@

    __defined at:__ @types\/assert_layout.h 33:9@

    __exported by:__ @types\/assert_layout.h@
-}
data Only_typedef = Only_typedef
  { only_typedef_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 33:22@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Only_typedef where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Only_typedef where

  readRaw =
    \ptr0 ->
          pure Only_typedef
      <*> HasCField.readRaw (BG.Proxy @"only_typedef_x") ptr0

instance Marshal.WriteRaw Only_typedef where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Only_typedef only_typedef_x2 ->
            HasCField.writeRaw (BG.Proxy @"only_typedef_x") ptr0 only_typedef_x2

deriving via Marshal.EquivStorable Only_typedef instance BG.Storable Only_typedef

deriving via Struct.IsStructViaReadRaw Only_typedef instance Struct.IsStruct Only_typedef

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 33:22@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "only_typedef_x" Only_typedef ty where

  hasField =
    \x0 ->
      (\y1 ->
         Only_typedef {only_typedef_x = y1}, BG.getField @"only_typedef_x" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "only_typedef_x" (BG.Ptr Only_typedef) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"only_typedef_x")

instance HasCField.HasCField Only_typedef "only_typedef_x" where

  type CFieldType Only_typedef "only_typedef_x" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct same_name@

    __defined at:__ @types\/assert_layout.h 35:16@

    __exported by:__ @types\/assert_layout.h@
-}
data Same_name = Same_name
  { same_name_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 35:32@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Same_name where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Same_name where

  readRaw =
    \ptr0 ->
          pure Same_name
      <*> HasCField.readRaw (BG.Proxy @"same_name_x") ptr0

instance Marshal.WriteRaw Same_name where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Same_name same_name_x2 ->
            HasCField.writeRaw (BG.Proxy @"same_name_x") ptr0 same_name_x2

deriving via Marshal.EquivStorable Same_name instance BG.Storable Same_name

deriving via Struct.IsStructViaReadRaw Same_name instance Struct.IsStruct Same_name

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 35:32@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "same_name_x" Same_name ty where

  hasField =
    \x0 ->
      (\y1 ->
         Same_name {same_name_x = y1}, BG.getField @"same_name_x" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "same_name_x" (BG.Ptr Same_name) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"same_name_x")

instance HasCField.HasCField Same_name "same_name_x" where

  type CFieldType Same_name "same_name_x" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct tag@

    __defined at:__ @types\/assert_layout.h 37:16@

    __exported by:__ @types\/assert_layout.h@
-}
data Other_name = Other_name
  { other_name_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 37:26@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Other_name where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Other_name where

  readRaw =
    \ptr0 ->
          pure Other_name
      <*> HasCField.readRaw (BG.Proxy @"other_name_x") ptr0

instance Marshal.WriteRaw Other_name where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Other_name other_name_x2 ->
            HasCField.writeRaw (BG.Proxy @"other_name_x") ptr0 other_name_x2

deriving via Marshal.EquivStorable Other_name instance BG.Storable Other_name

deriving via Struct.IsStructViaReadRaw Other_name instance Struct.IsStruct Other_name

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 37:26@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "other_name_x" Other_name ty where

  hasField =
    \x0 ->
      (\y1 ->
         Other_name {other_name_x = y1}, BG.getField @"other_name_x" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "other_name_x" (BG.Ptr Other_name) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"other_name_x")

instance HasCField.HasCField Other_name "other_name_x" where

  type CFieldType Other_name "other_name_x" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct aligned_typedef@

    __defined at:__ @types\/assert_layout.h 40:9@

    __exported by:__ @types\/assert_layout.h@
-}
data Aligned_typedef = Aligned_typedef
  { aligned_typedef_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 40:22@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Aligned_typedef where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (16 :: Int)

instance Marshal.ReadRaw Aligned_typedef where

  readRaw =
    \ptr0 ->
          pure Aligned_typedef
      <*> HasCField.readRaw (BG.Proxy @"aligned_typedef_x") ptr0

instance Marshal.WriteRaw Aligned_typedef where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Aligned_typedef aligned_typedef_x2 ->
            HasCField.writeRaw (BG.Proxy @"aligned_typedef_x") ptr0 aligned_typedef_x2

deriving via Marshal.EquivStorable Aligned_typedef instance BG.Storable Aligned_typedef

deriving via Struct.IsStructViaReadRaw Aligned_typedef instance Struct.IsStruct Aligned_typedef

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 40:22@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "aligned_typedef_x" Aligned_typedef ty where

  hasField =
    \x0 ->
      ( \y1 -> Aligned_typedef {aligned_typedef_x = y1}
      , BG.getField @"aligned_typedef_x" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "aligned_typedef_x" (BG.Ptr Aligned_typedef) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"aligned_typedef_x")

instance HasCField.HasCField Aligned_typedef "aligned_typedef_x" where

  type CFieldType Aligned_typedef "aligned_typedef_x" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct aligned_tag@

    __defined at:__ @types\/assert_layout.h 42:16@

    __exported by:__ @types\/assert_layout.h@
-}
data Aligned_other_name = Aligned_other_name
  { aligned_other_name_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 42:34@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Aligned_other_name where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (16 :: Int)

instance Marshal.ReadRaw Aligned_other_name where

  readRaw =
    \ptr0 ->
          pure Aligned_other_name
      <*> HasCField.readRaw (BG.Proxy @"aligned_other_name_x") ptr0

instance Marshal.WriteRaw Aligned_other_name where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Aligned_other_name aligned_other_name_x2 ->
            HasCField.writeRaw (BG.Proxy @"aligned_other_name_x") ptr0 aligned_other_name_x2

deriving via Marshal.EquivStorable Aligned_other_name instance BG.Storable Aligned_other_name

deriving via Struct.IsStructViaReadRaw Aligned_other_name instance Struct.IsStruct Aligned_other_name

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 42:34@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "aligned_other_name_x" Aligned_other_name ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Aligned_other_name {aligned_other_name_x = y1}
      , BG.getField @"aligned_other_name_x" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "aligned_other_name_x" (BG.Ptr Aligned_other_name) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"aligned_other_name_x")

instance HasCField.HasCField Aligned_other_name "aligned_other_name_x" where

  type CFieldType Aligned_other_name "aligned_other_name_x" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct lowered_typedef@

    __defined at:__ @types\/assert_layout.h 46:9@

    __exported by:__ @types\/assert_layout.h@
-}
data Lowered_typedef = Lowered_typedef
  { lowered_typedef_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 46:22@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Lowered_typedef where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Lowered_typedef where

  readRaw =
    \ptr0 ->
          pure Lowered_typedef
      <*> HasCField.readRaw (BG.Proxy @"lowered_typedef_x") ptr0

instance Marshal.WriteRaw Lowered_typedef where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Lowered_typedef lowered_typedef_x2 ->
            HasCField.writeRaw (BG.Proxy @"lowered_typedef_x") ptr0 lowered_typedef_x2

deriving via Marshal.EquivStorable Lowered_typedef instance BG.Storable Lowered_typedef

deriving via Struct.IsStructViaReadRaw Lowered_typedef instance Struct.IsStruct Lowered_typedef

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 46:22@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "lowered_typedef_x" Lowered_typedef ty where

  hasField =
    \x0 ->
      ( \y1 -> Lowered_typedef {lowered_typedef_x = y1}
      , BG.getField @"lowered_typedef_x" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "lowered_typedef_x" (BG.Ptr Lowered_typedef) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"lowered_typedef_x")

instance HasCField.HasCField Lowered_typedef "lowered_typedef_x" where

  type CFieldType Lowered_typedef "lowered_typedef_x" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct \@const_typedef_Aux@

    __defined at:__ @types\/assert_layout.h 48:15@

    __exported by:__ @types\/assert_layout.h@
-}
data Const_typedef = Const_typedef
  { const_typedef_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 48:28@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Const_typedef where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Const_typedef where

  readRaw =
    \ptr0 ->
          pure Const_typedef
      <*> HasCField.readRaw (BG.Proxy @"const_typedef_x") ptr0

instance Marshal.WriteRaw Const_typedef where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Const_typedef const_typedef_x2 ->
            HasCField.writeRaw (BG.Proxy @"const_typedef_x") ptr0 const_typedef_x2

deriving via Marshal.EquivStorable Const_typedef instance BG.Storable Const_typedef

deriving via Struct.IsStructViaReadRaw Const_typedef instance Struct.IsStruct Const_typedef

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 48:28@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "const_typedef_x" Const_typedef ty where

  hasField =
    \x0 ->
      ( \y1 -> Const_typedef {const_typedef_x = y1}
      , BG.getField @"const_typedef_x" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "const_typedef_x" (BG.Ptr Const_typedef) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"const_typedef_x")

instance HasCField.HasCField Const_typedef "const_typedef_x" where

  type CFieldType Const_typedef "const_typedef_x" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct deprecated_struct@

    __defined at:__ @types\/assert_layout.h 52:36@

    __exported by:__ @types\/assert_layout.h@
-}
data Deprecated_struct = Deprecated_struct
  { deprecated_struct_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 52:60@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Deprecated_struct where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Deprecated_struct where

  readRaw =
    \ptr0 ->
          pure Deprecated_struct
      <*> HasCField.readRaw (BG.Proxy @"deprecated_struct_x") ptr0

instance Marshal.WriteRaw Deprecated_struct where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Deprecated_struct deprecated_struct_x2 ->
            HasCField.writeRaw (BG.Proxy @"deprecated_struct_x") ptr0 deprecated_struct_x2

deriving via Marshal.EquivStorable Deprecated_struct instance BG.Storable Deprecated_struct

deriving via Struct.IsStructViaReadRaw Deprecated_struct instance Struct.IsStruct Deprecated_struct

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 52:60@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "deprecated_struct_x" Deprecated_struct ty where

  hasField =
    \x0 ->
      ( \y1 -> Deprecated_struct {deprecated_struct_x = y1}
      , BG.getField @"deprecated_struct_x" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "deprecated_struct_x" (BG.Ptr Deprecated_struct) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"deprecated_struct_x")

instance HasCField.HasCField Deprecated_struct "deprecated_struct_x" where

  type CFieldType Deprecated_struct "deprecated_struct_x" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct deprecated_field@

    __defined at:__ @types\/assert_layout.h 54:8@

    __exported by:__ @types\/assert_layout.h@
-}
data Deprecated_field = Deprecated_field
  { deprecated_field_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 54:31@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Deprecated_field where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Deprecated_field where

  readRaw =
    \ptr0 ->
          pure Deprecated_field
      <*> HasCField.readRaw (BG.Proxy @"deprecated_field_x") ptr0

instance Marshal.WriteRaw Deprecated_field where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Deprecated_field deprecated_field_x2 ->
            HasCField.writeRaw (BG.Proxy @"deprecated_field_x") ptr0 deprecated_field_x2

deriving via Marshal.EquivStorable Deprecated_field instance BG.Storable Deprecated_field

deriving via Struct.IsStructViaReadRaw Deprecated_field instance Struct.IsStruct Deprecated_field

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 54:31@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "deprecated_field_x" Deprecated_field ty where

  hasField =
    \x0 ->
      ( \y1 -> Deprecated_field {deprecated_field_x = y1}
      , BG.getField @"deprecated_field_x" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "deprecated_field_x" (BG.Ptr Deprecated_field) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"deprecated_field_x")

instance HasCField.HasCField Deprecated_field "deprecated_field_x" where

  type CFieldType Deprecated_field "deprecated_field_x" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @struct macro_type@

    __defined at:__ @types\/assert_layout.h 58:8@

    __exported by:__ @types\/assert_layout.h@
-}
data Macro_type = Macro_type
  { macro_type_x :: BG.CInt
    {- ^ __C declaration:__ @x@

         __defined at:__ @types\/assert_layout.h 58:25@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Macro_type where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Macro_type where

  readRaw =
    \ptr0 ->
          pure Macro_type
      <*> HasCField.readRaw (BG.Proxy @"macro_type_x") ptr0

instance Marshal.WriteRaw Macro_type where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Macro_type macro_type_x2 ->
            HasCField.writeRaw (BG.Proxy @"macro_type_x") ptr0 macro_type_x2

deriving via Marshal.EquivStorable Macro_type instance BG.Storable Macro_type

deriving via Struct.IsStructViaReadRaw Macro_type instance Struct.IsStruct Macro_type

{-| __C declaration:__ @x@

    __defined at:__ @types\/assert_layout.h 58:25@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "macro_type_x" Macro_type ty where

  hasField =
    \x0 ->
      (\y1 ->
         Macro_type {macro_type_x = y1}, BG.getField @"macro_type_x" x0)

instance ( ty ~ BG.CInt
         ) => BG.HasField "macro_type_x" (BG.Ptr Macro_type) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"macro_type_x")

instance HasCField.HasCField Macro_type "macro_type_x" where

  type CFieldType Macro_type "macro_type_x" = BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @macro macro_type@

    __defined at:__ @types\/assert_layout.h 59:9@

    __exported by:__ @types\/assert_layout.h@
-}
macro_type :: BG.CInt
macro_type = (1 :: BG.CInt)

{-| __C declaration:__ @struct macro_field@

    __defined at:__ @types\/assert_layout.h 61:8@

    __exported by:__ @types\/assert_layout.h@
-}
data Macro_field = Macro_field
  { macro_field_kept :: BG.CInt
    {- ^ __C declaration:__ @kept@

         __defined at:__ @types\/assert_layout.h 61:26@

         __exported by:__ @types\/assert_layout.h@
    -}
  , macro_field_skipped :: BG.CInt
    {- ^ __C declaration:__ @skipped@

         __defined at:__ @types\/assert_layout.h 61:36@

         __exported by:__ @types\/assert_layout.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize Macro_field where

  staticSizeOf = \_ -> (8 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw Macro_field where

  readRaw =
    \ptr0 ->
          pure Macro_field
      <*> HasCField.readRaw (BG.Proxy @"macro_field_kept") ptr0
      <*> HasCField.readRaw (BG.Proxy @"macro_field_skipped") ptr0

instance Marshal.WriteRaw Macro_field where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          Macro_field macro_field_kept2 macro_field_skipped3 ->
               HasCField.writeRaw (BG.Proxy @"macro_field_kept") ptr0 macro_field_kept2
            >> HasCField.writeRaw (BG.Proxy @"macro_field_skipped") ptr0 macro_field_skipped3

deriving via Marshal.EquivStorable Macro_field instance BG.Storable Macro_field

deriving via Struct.IsStructViaReadRaw Macro_field instance Struct.IsStruct Macro_field

{-| __C declaration:__ @kept@

    __defined at:__ @types\/assert_layout.h 61:26@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "macro_field_kept" Macro_field ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Macro_field { macro_field_kept = y1
                      , macro_field_skipped = BG.getField @"macro_field_skipped" x0
                      }
      , BG.getField @"macro_field_kept" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "macro_field_kept" (BG.Ptr Macro_field) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"macro_field_kept")

instance HasCField.HasCField Macro_field "macro_field_kept" where

  type CFieldType Macro_field "macro_field_kept" =
    BG.CInt

  offset# = \_ -> \_ -> 0

{-| __C declaration:__ @skipped@

    __defined at:__ @types\/assert_layout.h 61:36@

    __exported by:__ @types\/assert_layout.h@
-}
instance ( ty ~ BG.CInt
         ) => BG.CompatHasField.HasField "macro_field_skipped" Macro_field ty where

  hasField =
    \x0 ->
      ( \y1 ->
          Macro_field { macro_field_skipped = y1
                      , macro_field_kept = BG.getField @"macro_field_kept" x0
                      }
      , BG.getField @"macro_field_skipped" x0
      )

instance ( ty ~ BG.CInt
         ) => BG.HasField "macro_field_skipped" (BG.Ptr Macro_field) (BG.Ptr ty) where

  getField =
    HasCField.fromPtr (BG.Proxy @"macro_field_skipped")

instance HasCField.HasCField Macro_field "macro_field_skipped" where

  type CFieldType Macro_field "macro_field_skipped" =
    BG.CInt

  offset# = \_ -> \_ -> 4

{-| __C declaration:__ @macro skipped@

    __defined at:__ @types\/assert_layout.h 62:9@

    __exported by:__ @types\/assert_layout.h@
-}
skipped :: BG.CInt
skipped = (2 :: BG.CInt)
