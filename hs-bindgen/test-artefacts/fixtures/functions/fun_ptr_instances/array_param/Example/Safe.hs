{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.a
    , Example.Safe.b
    , Example.Safe.c
    , Example.Safe.d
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
  , "void hs_bindgen_e18829d03b61c1a3 ("
  , "  void (*arg1) ("
  , "  T arg1[3]"
  , ")"
  , ")"
  , "{"
  , "  (a)(arg1);"
  , "}"
  , "void hs_bindgen_effefb2fdc3d0d53 ("
  , "  void (*arg1) ("
  , "  T arg1[4]"
  , ")"
  , ")"
  , "{"
  , "  (b)(arg1);"
  , "}"
  , "void hs_bindgen_aa0d785f5608851c ("
  , "  void (*arg1) ("
  , "  T arg1[]"
  , ")"
  , ")"
  , "{"
  , "  (c)(arg1);"
  , "}"
  , "void hs_bindgen_a366f6b280828cc3 ("
  , "  void (*arg1) ("
  , "  T *arg1"
  , ")"
  , ")"
  , "{"
  , "  (d)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Safe_a@
foreign import ccall safe "hs_bindgen_e18829d03b61c1a3" hs_bindgen_e18829d03b61c1a3_base ::
     BG.FunPtr BG.Void
  -> IO ()

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Safe_a@
hs_bindgen_e18829d03b61c1a3 ::
     BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 3 T)) -> IO ())
  -> IO ()
hs_bindgen_e18829d03b61c1a3 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_e18829d03b61c1a3_base (BG.toFFIType x0))

{-| __C declaration:__ @a@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 6:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
a ::
     BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 3 T)) -> IO ())
     -- ^ __C declaration:__ @x@
  -> IO ()
a = hs_bindgen_e18829d03b61c1a3

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Safe_b@
foreign import ccall safe "hs_bindgen_effefb2fdc3d0d53" hs_bindgen_effefb2fdc3d0d53_base ::
     BG.FunPtr BG.Void
  -> IO ()

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Safe_b@
hs_bindgen_effefb2fdc3d0d53 ::
     BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 4 T)) -> IO ())
  -> IO ()
hs_bindgen_effefb2fdc3d0d53 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_effefb2fdc3d0d53_base (BG.toFFIType x0))

{-| __C declaration:__ @b@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 10:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
b ::
     BG.FunPtr (BG.Ptr (IsA.Elem (CA.ConstantArray 4 T)) -> IO ())
     -- ^ __C declaration:__ @x@
  -> IO ()
b = hs_bindgen_effefb2fdc3d0d53

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Safe_c@
foreign import ccall safe "hs_bindgen_aa0d785f5608851c" hs_bindgen_aa0d785f5608851c_base ::
     BG.FunPtr BG.Void
  -> IO ()

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Safe_c@
hs_bindgen_aa0d785f5608851c ::
     BG.FunPtr (BG.Ptr (IsA.Elem (IA.IncompleteArray T)) -> IO ())
  -> IO ()
hs_bindgen_aa0d785f5608851c =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_aa0d785f5608851c_base (BG.toFFIType x0))

{-| __C declaration:__ @c@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 11:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
c ::
     BG.FunPtr (BG.Ptr (IsA.Elem (IA.IncompleteArray T)) -> IO ())
     -- ^ __C declaration:__ @x@
  -> IO ()
c = hs_bindgen_aa0d785f5608851c

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Safe_d@
foreign import ccall safe "hs_bindgen_a366f6b280828cc3" hs_bindgen_a366f6b280828cc3_base ::
     BG.FunPtr BG.Void
  -> IO ()

-- __unique:__ @test_functionsfun_ptr_instancesar_Example_Safe_d@
hs_bindgen_a366f6b280828cc3 ::
     BG.FunPtr (BG.Ptr T -> IO ())
  -> IO ()
hs_bindgen_a366f6b280828cc3 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_a366f6b280828cc3_base (BG.toFFIType x0))

{-| __C declaration:__ @d@

    __defined at:__ @functions\/fun_ptr_instances\/array_param.h 12:6@

    __exported by:__ @functions\/fun_ptr_instances\/array_param.h@
-}
d ::
     BG.FunPtr (BG.Ptr T -> IO ())
     -- ^ __C declaration:__ @x@
  -> IO ()
d = hs_bindgen_a366f6b280828cc3
