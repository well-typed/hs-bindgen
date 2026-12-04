{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.thing_fun_1
    , Example.Unsafe.thing_fun_2
    , Example.Unsafe.thing_fun_3a
    , Example.Unsafe.thing_fun_3b
    )
  where

import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/structs/struct_arg.h>"
  , "signed int hs_bindgen_0bdddf60550fc97b ("
  , "  struct thing *arg1"
  , ")"
  , "{"
  , "  return (thing_fun_1)(*arg1);"
  , "}"
  , "void hs_bindgen_c293d866e22be6fc ("
  , "  signed int arg1,"
  , "  struct thing *arg2"
  , ")"
  , "{"
  , "  *arg2 = (thing_fun_2)(arg1);"
  , "}"
  , "void hs_bindgen_cfd51a9e490a997c ("
  , "  signed int arg1,"
  , "  struct thing *arg2,"
  , "  double arg3,"
  , "  struct thing *arg4"
  , ")"
  , "{"
  , "  *arg4 = (thing_fun_3a)(arg1, *arg2, arg3);"
  , "}"
  , "char hs_bindgen_23fac8ee5044da6e ("
  , "  signed int arg1,"
  , "  struct thing *arg2,"
  , "  double arg3"
  , ")"
  , "{"
  , "  return (thing_fun_3b)(arg1, *arg2, arg3);"
  , "}"
  ]))

-- __unique:__ @test_typesstructsstruct_arg_Example_Unsafe_thing_fun_1@
foreign import ccall unsafe "hs_bindgen_0bdddf60550fc97b" hs_bindgen_0bdddf60550fc97b_base ::
     BG.Ptr BG.Void
  -> IO BG.CInt

-- __unique:__ @test_typesstructsstruct_arg_Example_Unsafe_thing_fun_1@
hs_bindgen_0bdddf60550fc97b ::
     BG.Ptr Thing
  -> IO BG.CInt
hs_bindgen_0bdddf60550fc97b =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_0bdddf60550fc97b_base (BG.toFFIType x0))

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
                       hs_bindgen_0bdddf60550fc97b x1)

-- __unique:__ @test_typesstructsstruct_arg_Example_Unsafe_thing_fun_2@
foreign import ccall unsafe "hs_bindgen_c293d866e22be6fc" hs_bindgen_c293d866e22be6fc_base ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_typesstructsstruct_arg_Example_Unsafe_thing_fun_2@
hs_bindgen_c293d866e22be6fc ::
     BG.CInt
  -> BG.Ptr Thing
  -> IO ()
hs_bindgen_c293d866e22be6fc =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_c293d866e22be6fc_base (BG.toFFIType x0) (BG.toFFIType x1))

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
                           hs_bindgen_c293d866e22be6fc x0 res1)

-- __unique:__ @test_typesstructsstruct_arg_Example_Unsafe_thing_fun_3a@
foreign import ccall unsafe "hs_bindgen_cfd51a9e490a997c" hs_bindgen_cfd51a9e490a997c_base ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> BG.CDouble
  -> BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_typesstructsstruct_arg_Example_Unsafe_thing_fun_3a@
hs_bindgen_cfd51a9e490a997c ::
     BG.CInt
  -> BG.Ptr Thing
  -> BG.CDouble
  -> BG.Ptr Thing
  -> IO ()
hs_bindgen_cfd51a9e490a997c =
  \x0 ->
    \x1 ->
      \x2 ->
        \x3 ->
          fmap BG.fromFFIType (hs_bindgen_cfd51a9e490a997c_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2) (BG.toFFIType x3))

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
                                                  hs_bindgen_cfd51a9e490a997c x0 y3 z2 res4))

-- __unique:__ @test_typesstructsstruct_arg_Example_Unsafe_thing_fun_3b@
foreign import ccall unsafe "hs_bindgen_23fac8ee5044da6e" hs_bindgen_23fac8ee5044da6e_base ::
     BG.CInt
  -> BG.Ptr BG.Void
  -> BG.CDouble
  -> IO BG.CChar

-- __unique:__ @test_typesstructsstruct_arg_Example_Unsafe_thing_fun_3b@
hs_bindgen_23fac8ee5044da6e ::
     BG.CInt
  -> BG.Ptr Thing
  -> BG.CDouble
  -> IO BG.CChar
hs_bindgen_23fac8ee5044da6e =
  \x0 ->
    \x1 ->
      \x2 ->
        fmap BG.fromFFIType (hs_bindgen_23fac8ee5044da6e_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2))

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
                           hs_bindgen_23fac8ee5044da6e x0 y3 z2)
