{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.thing_fun_1
    , Example.Safe.thing_fun_2
    , Example.Safe.thing_fun_3a
    , Example.Safe.thing_fun_3b
    )
  where

import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/structs/struct_arg.h>"
  , "signed int hs_bindgen_4ad25504590fdd2b ("
  , "  struct thing *arg1"
  , ")"
  , "{"
  , "  return (thing_fun_1)(*arg1);"
  , "}"
  , "void hs_bindgen_04a435522bf64978 ("
  , "  signed int arg1,"
  , "  struct thing *arg2"
  , ")"
  , "{"
  , "  *arg2 = (thing_fun_2)(arg1);"
  , "}"
  , "void hs_bindgen_5e3271324df7ced2 ("
  , "  signed int arg1,"
  , "  struct thing *arg2,"
  , "  double arg3,"
  , "  struct thing *arg4"
  , ")"
  , "{"
  , "  *arg4 = (thing_fun_3a)(arg1, *arg2, arg3);"
  , "}"
  , "char hs_bindgen_3525c7d1c72f2fae ("
  , "  signed int arg1,"
  , "  struct thing *arg2,"
  , "  double arg3"
  , ")"
  , "{"
  , "  return (thing_fun_3b)(arg1, *arg2, arg3);"
  , "}"
  ]))

-- __unique:__ @test_typesstructsstruct_arg_Example_Safe_thing_fun_1@
foreign import ccall safe "hs_bindgen_4ad25504590fdd2b" hs_bindgen_4ad25504590fdd2b_base ::
     BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @test_typesstructsstruct_arg_Example_Safe_thing_fun_1@
hs_bindgen_4ad25504590fdd2b ::
     BG.Ptr Thing
  -> IO BG.CInt
hs_bindgen_4ad25504590fdd2b =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_4ad25504590fdd2b_base (BG.toFFIType x0))

{-| __C declaration:__ @thing_fun_1@

    __defined at:__ @types\/structs\/struct_arg.h 6:5@

    __exported by:__ @types\/structs\/struct_arg.h@
-}
thing_fun_1 ::
     Thing
     -- ^ __C declaration:__ @x@
  -> IO BG.CInt
thing_fun_1 =
  \x0 ->
    Marshal.with x0 (\x1 ->
                       hs_bindgen_4ad25504590fdd2b x1)

-- __unique:__ @test_typesstructsstruct_arg_Example_Safe_thing_fun_2@
foreign import ccall safe "hs_bindgen_04a435522bf64978" hs_bindgen_04a435522bf64978_base ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_typesstructsstruct_arg_Example_Safe_thing_fun_2@
hs_bindgen_04a435522bf64978 ::
     BG.CInt
  -> BG.Ptr Thing
  -> IO ()
hs_bindgen_04a435522bf64978 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_04a435522bf64978_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @thing_fun_2@

    __defined at:__ @types\/structs\/struct_arg.h 7:14@

    __exported by:__ @types\/structs\/struct_arg.h@
-}
thing_fun_2 ::
     BG.CInt
     -- ^ __C declaration:__ @x@
  -> IO Thing
thing_fun_2 =
  \x0 ->
    BG.allocaAndReadRaw (\res1 ->
                           hs_bindgen_04a435522bf64978 x0 res1)

-- __unique:__ @test_typesstructsstruct_arg_Example_Safe_thing_fun_3a@
foreign import ccall safe "hs_bindgen_5e3271324df7ced2" hs_bindgen_5e3271324df7ced2_base ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> BG.CDouble
  -> BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_typesstructsstruct_arg_Example_Safe_thing_fun_3a@
hs_bindgen_5e3271324df7ced2 ::
     BG.CInt
  -> BG.Ptr Thing
  -> BG.CDouble
  -> BG.Ptr Thing
  -> IO ()
hs_bindgen_5e3271324df7ced2 =
  \x0 ->
    \x1 ->
      \x2 ->
        \x3 ->
          fmap BG.fromFFIType (hs_bindgen_5e3271324df7ced2_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2) (BG.toFFIType x3))

{-| __C declaration:__ @thing_fun_3a@

    __defined at:__ @types\/structs\/struct_arg.h 9:14@

    __exported by:__ @types\/structs\/struct_arg.h@
-}
thing_fun_3a ::
     BG.CInt
     -- ^ __C declaration:__ @x@
  -> Thing
     -- ^ __C declaration:__ @y@
  -> BG.CDouble
     -- ^ __C declaration:__ @z@
  -> IO Thing
thing_fun_3a =
  \x0 ->
    \y1 ->
      \z2 ->
        Marshal.with y1 (\y3 ->
                           BG.allocaAndReadRaw (\res4 ->
                                                  hs_bindgen_5e3271324df7ced2 x0 y3 z2 res4))

-- __unique:__ @test_typesstructsstruct_arg_Example_Safe_thing_fun_3b@
foreign import ccall safe "hs_bindgen_3525c7d1c72f2fae" hs_bindgen_3525c7d1c72f2fae_base ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> BG.CDouble
  -> IO BG.CChar

-- __unique:__ @test_typesstructsstruct_arg_Example_Safe_thing_fun_3b@
hs_bindgen_3525c7d1c72f2fae ::
     BG.CInt
  -> BG.Ptr Thing
  -> BG.CDouble
  -> IO BG.CChar
hs_bindgen_3525c7d1c72f2fae =
  \x0 ->
    \x1 ->
      \x2 ->
        fmap BG.fromFFIType (hs_bindgen_3525c7d1c72f2fae_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2))

{-| __C declaration:__ @thing_fun_3b@

    __defined at:__ @types\/structs\/struct_arg.h 10:6@

    __exported by:__ @types\/structs\/struct_arg.h@
-}
thing_fun_3b ::
     BG.CInt
     -- ^ __C declaration:__ @x@
  -> Thing
     -- ^ __C declaration:__ @y@
  -> BG.CDouble
     -- ^ __C declaration:__ @z@
  -> IO BG.CChar
thing_fun_3b =
  \x0 ->
    \y1 ->
      \z2 ->
        Marshal.with y1 (\y3 ->
                           hs_bindgen_3525c7d1c72f2fae x0 y3 z2)
