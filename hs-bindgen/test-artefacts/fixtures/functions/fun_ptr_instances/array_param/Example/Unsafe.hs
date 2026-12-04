{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.a
    , Example.Unsafe.b
    , Example.Unsafe.c
    , Example.Unsafe.d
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
  , "void hs_bindgen_54b0e4d35b7eab53 ("
  , "  void (*arg1) ("
  , "  T arg1[3]"
  , ")"
  , ")"
  , "{"
  , "  (a)(arg1);"
  , "}"
  , "void hs_bindgen_768ccff26a6745af ("
  , "  void (*arg1) ("
  , "  T arg1[4]"
  , ")"
  , ")"
  , "{"
  , "  (b)(arg1);"
  , "}"
  , "void hs_bindgen_8699072fa2cbdecf ("
  , "  void (*arg1) ("
  , "  T arg1[]"
  , ")"
  , ")"
  , "{"
  , "  (c)(arg1);"
  , "}"
  , "void hs_bindgen_6ad571a39e9a6176 ("
  , "  void (*arg1) ("
  , "  T *arg1"
  , ")"
  , ")"
  , "{"
  , "  (d)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Unsafe_a@
foreign import ccall unsafe "hs_bindgen_54b0e4d35b7eab53" hs_bindgen_54b0e4d35b7eab53_base ::
     BG.FunPtr BG.Void
  -> IO ()

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Unsafe_a@
hs_bindgen_54b0e4d35b7eab53 ::
     BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 3 T)) -> IO ())
  -> IO ()
hs_bindgen_54b0e4d35b7eab53 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_54b0e4d35b7eab53_base (BG.toFFIType x0))

{-| __C declaration:__ @a@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 6:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
a ::
     BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 3 T)) -> IO ())
     -- ^ __C declaration:__ @x@
  -> IO ()
a = hs_bindgen_54b0e4d35b7eab53

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Unsafe_b@
foreign import ccall unsafe "hs_bindgen_768ccff26a6745af" hs_bindgen_768ccff26a6745af_base ::
     BG.FunPtr BG.Void
  -> IO ()

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Unsafe_b@
hs_bindgen_768ccff26a6745af ::
     BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 4 T)) -> IO ())
  -> IO ()
hs_bindgen_768ccff26a6745af =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_768ccff26a6745af_base (BG.toFFIType x0))

{-| __C declaration:__ @b@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 10:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
b ::
     BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 4 T)) -> IO ())
     -- ^ __C declaration:__ @x@
  -> IO ()
b = hs_bindgen_768ccff26a6745af

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Unsafe_c@
foreign import ccall unsafe "hs_bindgen_8699072fa2cbdecf" hs_bindgen_8699072fa2cbdecf_base ::
     BG.FunPtr BG.Void
  -> IO ()

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Unsafe_c@
hs_bindgen_8699072fa2cbdecf ::
     BG.FunPtr (BG.Ptr (IsA.Elem (IA.IncompleteArray T)) -> IO ())
  -> IO ()
hs_bindgen_8699072fa2cbdecf =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_8699072fa2cbdecf_base (BG.toFFIType x0))

{-| __C declaration:__ @c@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 11:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
c ::
     BG.FunPtr (BG.Ptr (IsA.Elem (IA.IncompleteArray T)) -> IO ())
     -- ^ __C declaration:__ @x@
  -> IO ()
c = hs_bindgen_8699072fa2cbdecf

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Unsafe_d@
foreign import ccall unsafe "hs_bindgen_6ad571a39e9a6176" hs_bindgen_6ad571a39e9a6176_base ::
     BG.FunPtr BG.Void
  -> IO ()

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Unsafe_d@
hs_bindgen_6ad571a39e9a6176 ::
     BG.FunPtr (BG.Ptr T -> IO ())
  -> IO ()
hs_bindgen_6ad571a39e9a6176 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_6ad571a39e9a6176_base (BG.toFFIType x0))

{-| __C declaration:__ @d@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 12:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
d ::
     BG.FunPtr (BG.Ptr T -> IO ())
     -- ^ __C declaration:__ @x@
  -> IO ()
d = hs_bindgen_6ad571a39e9a6176
