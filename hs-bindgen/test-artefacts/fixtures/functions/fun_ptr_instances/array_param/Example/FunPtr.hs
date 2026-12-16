{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.a
    , Example.FunPtr.b
    , Example.FunPtr.c
    , Example.FunPtr.d
    )
  where

import qualified HsBindgen.Runtime.ConstantArray as CA
import qualified HsBindgen.Runtime.IncompleteArray as IA
import qualified HsBindgen.Runtime.IsArray as IsA
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <functions/fun_ptr_instances/array_param.h>"
  , "/* test_functionsfun_ptr_instancesar_Example_get_a */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_a00185fdfc403c08 (void)) ("
  , "  void (*arg1) ("
  , "  T arg1[3]"
  , ")"
  , ")"
  , "{"
  , "  return &a;"
  , "}"
  , "/* test_functionsfun_ptr_instancesar_Example_get_b */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_61aa4f4505b22331 (void)) ("
  , "  void (*arg1) ("
  , "  T arg1[4]"
  , ")"
  , ")"
  , "{"
  , "  return &b;"
  , "}"
  , "/* test_functionsfun_ptr_instancesar_Example_get_c */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_431e64c43192e792 (void)) ("
  , "  void (*arg1) ("
  , "  T arg1[]"
  , ")"
  , ")"
  , "{"
  , "  return &c;"
  , "}"
  , "/* test_functionsfun_ptr_instancesar_Example_get_d */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_cc37245fefba4494 (void)) ("
  , "  void (*arg1) ("
  , "  T *arg1"
  , ")"
  , ")"
  , "{"
  , "  return &d;"
  , "}"
  ]))

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_get_a@
foreign import ccall unsafe "hs_bindgen_a00185fdfc403c08" hs_bindgen_a00185fdfc403c08_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_get_a@
hs_bindgen_a00185fdfc403c08 :: IO (BG.FunPtr (BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 3 T)) -> IO ()) -> IO ()))
hs_bindgen_a00185fdfc403c08 =
  fmap BG.fromFFIType hs_bindgen_a00185fdfc403c08_base

{-# NOINLINE a #-}
{-| __C declaration:__ @a@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 6:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
a :: BG.FunPtr (BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 3 T)) -> IO ()) -> IO ())
a = BG.unsafePerformIO hs_bindgen_a00185fdfc403c08

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_get_b@
foreign import ccall unsafe "hs_bindgen_61aa4f4505b22331" hs_bindgen_61aa4f4505b22331_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_get_b@
hs_bindgen_61aa4f4505b22331 :: IO (BG.FunPtr (BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 4 T)) -> IO ()) -> IO ()))
hs_bindgen_61aa4f4505b22331 =
  fmap BG.fromFFIType hs_bindgen_61aa4f4505b22331_base

{-# NOINLINE b #-}
{-| __C declaration:__ @b@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 10:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
b :: BG.FunPtr (BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 4 T)) -> IO ()) -> IO ())
b = BG.unsafePerformIO hs_bindgen_61aa4f4505b22331

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_get_c@
foreign import ccall unsafe "hs_bindgen_431e64c43192e792" hs_bindgen_431e64c43192e792_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_get_c@
hs_bindgen_431e64c43192e792 :: IO (BG.FunPtr (BG.FunPtr (BG.Ptr (IsA.Elem (IA.IncompleteArray T)) -> IO ()) -> IO ()))
hs_bindgen_431e64c43192e792 =
  fmap BG.fromFFIType hs_bindgen_431e64c43192e792_base

{-# NOINLINE c #-}
{-| __C declaration:__ @c@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 11:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
c :: BG.FunPtr (BG.FunPtr (BG.Ptr (IsA.Elem (IA.IncompleteArray T)) -> IO ()) -> IO ())
c = BG.unsafePerformIO hs_bindgen_431e64c43192e792

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_get_d@
foreign import ccall unsafe "hs_bindgen_cc37245fefba4494" hs_bindgen_cc37245fefba4494_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_get_d@
hs_bindgen_cc37245fefba4494 :: IO (BG.FunPtr (BG.FunPtr (BG.Ptr T -> IO ()) -> IO ()))
hs_bindgen_cc37245fefba4494 =
  fmap BG.fromFFIType hs_bindgen_cc37245fefba4494_base

{-# NOINLINE d #-}
{-| __C declaration:__ @d@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 12:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
d :: BG.FunPtr (BG.FunPtr (BG.Ptr T -> IO ()) -> IO ())
d = BG.unsafePerformIO hs_bindgen_cc37245fefba4494
