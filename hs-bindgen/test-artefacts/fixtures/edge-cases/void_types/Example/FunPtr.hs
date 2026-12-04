{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.foo
    , Example.FunPtr.bar
    , Example.FunPtr.baz
    , Example.FunPtr.quux
    , Example.FunPtr.a_foo
    , Example.FunPtr.a_bar
    , Example.FunPtr.a_baz
    , Example.FunPtr.a_quux
    , Example.FunPtr.b_foo
    , Example.FunPtr.b_bar
    , Example.FunPtr.b_baz
    , Example.FunPtr.b_quux
    , Example.FunPtr.c_foo
    , Example.FunPtr.c_bar
    , Example.FunPtr.c_baz
    , Example.FunPtr.c_quux
    , Example.FunPtr.d_foo
    , Example.FunPtr.d_bar
    , Example.FunPtr.d_baz
    , Example.FunPtr.d_quux
    , Example.FunPtr.e_foo
    , Example.FunPtr.e_bar
    , Example.FunPtr.e_baz
    , Example.FunPtr.e_quux
    , Example.FunPtr.f_foo
    , Example.FunPtr.f_bar
    , Example.FunPtr.f_baz
    , Example.FunPtr.f_quux
    , Example.FunPtr.g_foo
    , Example.FunPtr.g_bar
    , Example.FunPtr.g_baz
    , Example.FunPtr.g_quux
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/void_types.h>"
  , "/* test_edgecasesvoid_types_Example_get_foo */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_0fbd9146292939be (void)) ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return &foo;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_bar */"
  , "__attribute__ ((const))"
  , "void *(*hs_bindgen_36802e8134f6557c (void)) ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return &bar;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_baz */"
  , "__attribute__ ((const))"
  , "void const (*hs_bindgen_2e4d4e2fd09a907a (void)) ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return &baz;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_quux */"
  , "__attribute__ ((const))"
  , "void const *(*hs_bindgen_79d4b584b464c5db (void)) ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return &quux;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_a_foo */"
  , "__attribute__ ((const))"
  , "A (*hs_bindgen_3f7aa9a63c1df608 (void)) ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return &a_foo;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_a_bar */"
  , "__attribute__ ((const))"
  , "A *(*hs_bindgen_5bbcea7b03f9f99e (void)) ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return &a_bar;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_a_baz */"
  , "__attribute__ ((const))"
  , "A const (*hs_bindgen_7d65c7b9760b341a (void)) ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return &a_baz;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_a_quux */"
  , "__attribute__ ((const))"
  , "A const *(*hs_bindgen_403f49d7ddda5bbf (void)) ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return &a_quux;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_b_foo */"
  , "__attribute__ ((const))"
  , "B (*hs_bindgen_731ffac1d524680f (void)) ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return &b_foo;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_b_bar */"
  , "__attribute__ ((const))"
  , "B *(*hs_bindgen_67b6b1d71eacb4b5 (void)) ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return &b_bar;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_b_baz */"
  , "__attribute__ ((const))"
  , "B const (*hs_bindgen_1b31bf82c165cff0 (void)) ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  return &b_baz;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_b_quux */"
  , "__attribute__ ((const))"
  , "B const *(*hs_bindgen_d26c95ad7c34784d (void)) ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  return &b_quux;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_c_foo */"
  , "__attribute__ ((const))"
  , "C (*hs_bindgen_0e9f11cbb5d9b78d (void)) ("
  , "  C *arg1"
  , ")"
  , "{"
  , "  return &c_foo;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_c_bar */"
  , "__attribute__ ((const))"
  , "C *(*hs_bindgen_3fd1cf92e58040d7 (void)) ("
  , "  C *arg1"
  , ")"
  , "{"
  , "  return &c_bar;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_c_baz */"
  , "__attribute__ ((const))"
  , "C const (*hs_bindgen_e90b59cc7a5864ed (void)) ("
  , "  C const *arg1"
  , ")"
  , "{"
  , "  return &c_baz;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_c_quux */"
  , "__attribute__ ((const))"
  , "C const *(*hs_bindgen_28335f0cbdcbf54f (void)) ("
  , "  C const *arg1"
  , ")"
  , "{"
  , "  return &c_quux;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_d_foo */"
  , "__attribute__ ((const))"
  , "D (*hs_bindgen_27e3a28204a222a3 (void)) ("
  , "  D *arg1"
  , ")"
  , "{"
  , "  return &d_foo;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_d_bar */"
  , "__attribute__ ((const))"
  , "D *(*hs_bindgen_182cb00e6d3c7ca7 (void)) ("
  , "  D *arg1"
  , ")"
  , "{"
  , "  return &d_bar;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_d_baz */"
  , "__attribute__ ((const))"
  , "D const (*hs_bindgen_ad41f105fa8b1d41 (void)) ("
  , "  D const *arg1"
  , ")"
  , "{"
  , "  return &d_baz;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_d_quux */"
  , "__attribute__ ((const))"
  , "D const *(*hs_bindgen_3c61fe412e3c0178 (void)) ("
  , "  D const *arg1"
  , ")"
  , "{"
  , "  return &d_quux;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_e_foo */"
  , "__attribute__ ((const))"
  , "E (*hs_bindgen_e704942fdd803fb7 (void)) ("
  , "  E *arg1"
  , ")"
  , "{"
  , "  return &e_foo;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_e_bar */"
  , "__attribute__ ((const))"
  , "E *(*hs_bindgen_fb3aa90ae8a52ae4 (void)) ("
  , "  E *arg1"
  , ")"
  , "{"
  , "  return &e_bar;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_e_baz */"
  , "__attribute__ ((const))"
  , "E const (*hs_bindgen_defdf2532bd272f4 (void)) ("
  , "  E const *arg1"
  , ")"
  , "{"
  , "  return &e_baz;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_e_quux */"
  , "__attribute__ ((const))"
  , "E const *(*hs_bindgen_ad20d9f2d5041426 (void)) ("
  , "  E const *arg1"
  , ")"
  , "{"
  , "  return &e_quux;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_f_foo */"
  , "__attribute__ ((const))"
  , "F (*hs_bindgen_06e3bdecf742e06c (void)) ("
  , "  F *arg1"
  , ")"
  , "{"
  , "  return &f_foo;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_f_bar */"
  , "__attribute__ ((const))"
  , "F *(*hs_bindgen_df91ca47ea3aef23 (void)) ("
  , "  F *arg1"
  , ")"
  , "{"
  , "  return &f_bar;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_f_baz */"
  , "__attribute__ ((const))"
  , "F const (*hs_bindgen_b28a846b0da1cf35 (void)) ("
  , "  F const *arg1"
  , ")"
  , "{"
  , "  return &f_baz;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_f_quux */"
  , "__attribute__ ((const))"
  , "F const *(*hs_bindgen_db801f7ab9549b9f (void)) ("
  , "  F const *arg1"
  , ")"
  , "{"
  , "  return &f_quux;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_g_foo */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_f52541f0453e0c72 (void)) ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return &g_foo;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_g_bar */"
  , "__attribute__ ((const))"
  , "void *(*hs_bindgen_def432067a39e28a (void)) ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return &g_bar;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_g_baz */"
  , "__attribute__ ((const))"
  , "void const (*hs_bindgen_168d57595de51ec2 (void)) ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return &g_baz;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_g_quux */"
  , "__attribute__ ((const))"
  , "void const *(*hs_bindgen_afd4a32822b1e50e (void)) ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return &g_quux;"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_Example_get_foo@
foreign import ccall unsafe "hs_bindgen_0fbd9146292939be" hs_bindgen_0fbd9146292939be_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_foo@
hs_bindgen_0fbd9146292939be :: IO (BG.FunPtr (BG.Ptr () -> IO ()))
hs_bindgen_0fbd9146292939be =
  fmap BG.fromFFIType hs_bindgen_0fbd9146292939be_base

{-# NOINLINE foo #-}
{-| __C declaration:__ @foo@

    __defined at:__ @edge-cases\/void_types.h 24:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
foo :: BG.FunPtr (BG.Ptr () -> IO ())
foo = BG.unsafePerformIO hs_bindgen_0fbd9146292939be

-- __unique:__ @test_edgecasesvoid_types_Example_get_bar@
foreign import ccall unsafe "hs_bindgen_36802e8134f6557c" hs_bindgen_36802e8134f6557c_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_bar@
hs_bindgen_36802e8134f6557c :: IO (BG.FunPtr (BG.Ptr () -> IO (BG.Ptr ())))
hs_bindgen_36802e8134f6557c =
  fmap BG.fromFFIType hs_bindgen_36802e8134f6557c_base

{-# NOINLINE bar #-}
{-| __C declaration:__ @bar@

    __defined at:__ @edge-cases\/void_types.h 25:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
bar :: BG.FunPtr (BG.Ptr () -> IO (BG.Ptr ()))
bar = BG.unsafePerformIO hs_bindgen_36802e8134f6557c

-- __unique:__ @test_edgecasesvoid_types_Example_get_baz@
foreign import ccall unsafe "hs_bindgen_2e4d4e2fd09a907a" hs_bindgen_2e4d4e2fd09a907a_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_baz@
hs_bindgen_2e4d4e2fd09a907a :: IO (BG.FunPtr (PtrConst.PtrConst () -> IO ()))
hs_bindgen_2e4d4e2fd09a907a =
  fmap BG.fromFFIType hs_bindgen_2e4d4e2fd09a907a_base

{-# NOINLINE baz #-}
{-| __C declaration:__ @baz@

    __defined at:__ @edge-cases\/void_types.h 26:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
baz :: BG.FunPtr (PtrConst.PtrConst () -> IO ())
baz = BG.unsafePerformIO hs_bindgen_2e4d4e2fd09a907a

-- __unique:__ @test_edgecasesvoid_types_Example_get_quux@
foreign import ccall unsafe "hs_bindgen_79d4b584b464c5db" hs_bindgen_79d4b584b464c5db_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_quux@
hs_bindgen_79d4b584b464c5db :: IO (BG.FunPtr (PtrConst.PtrConst () -> IO (PtrConst.PtrConst ())))
hs_bindgen_79d4b584b464c5db =
  fmap BG.fromFFIType hs_bindgen_79d4b584b464c5db_base

{-# NOINLINE quux #-}
{-| __C declaration:__ @quux@

    __defined at:__ @edge-cases\/void_types.h 27:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
quux :: BG.FunPtr (PtrConst.PtrConst () -> IO (PtrConst.PtrConst ()))
quux = BG.unsafePerformIO hs_bindgen_79d4b584b464c5db

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_foo@
foreign import ccall unsafe "hs_bindgen_3f7aa9a63c1df608" hs_bindgen_3f7aa9a63c1df608_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_foo@
hs_bindgen_3f7aa9a63c1df608 :: IO (BG.FunPtr (BG.Ptr A -> IO A))
hs_bindgen_3f7aa9a63c1df608 =
  fmap BG.fromFFIType hs_bindgen_3f7aa9a63c1df608_base

{-# NOINLINE a_foo #-}
{-| __C declaration:__ @a_foo@

    __defined at:__ @edge-cases\/void_types.h 35:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_foo :: BG.FunPtr (BG.Ptr A -> IO A)
a_foo =
  BG.unsafePerformIO hs_bindgen_3f7aa9a63c1df608

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_bar@
foreign import ccall unsafe "hs_bindgen_5bbcea7b03f9f99e" hs_bindgen_5bbcea7b03f9f99e_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_bar@
hs_bindgen_5bbcea7b03f9f99e :: IO (BG.FunPtr (BG.Ptr A -> IO (BG.Ptr A)))
hs_bindgen_5bbcea7b03f9f99e =
  fmap BG.fromFFIType hs_bindgen_5bbcea7b03f9f99e_base

{-# NOINLINE a_bar #-}
{-| __C declaration:__ @a_bar@

    __defined at:__ @edge-cases\/void_types.h 36:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_bar :: BG.FunPtr (BG.Ptr A -> IO (BG.Ptr A))
a_bar =
  BG.unsafePerformIO hs_bindgen_5bbcea7b03f9f99e

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_baz@
foreign import ccall unsafe "hs_bindgen_7d65c7b9760b341a" hs_bindgen_7d65c7b9760b341a_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_baz@
hs_bindgen_7d65c7b9760b341a :: IO (BG.FunPtr (PtrConst.PtrConst A -> IO A))
hs_bindgen_7d65c7b9760b341a =
  fmap BG.fromFFIType hs_bindgen_7d65c7b9760b341a_base

{-# NOINLINE a_baz #-}
{-| __C declaration:__ @a_baz@

    __defined at:__ @edge-cases\/void_types.h 37:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_baz :: BG.FunPtr (PtrConst.PtrConst A -> IO A)
a_baz =
  BG.unsafePerformIO hs_bindgen_7d65c7b9760b341a

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_quux@
foreign import ccall unsafe "hs_bindgen_403f49d7ddda5bbf" hs_bindgen_403f49d7ddda5bbf_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_quux@
hs_bindgen_403f49d7ddda5bbf :: IO (BG.FunPtr (PtrConst.PtrConst A -> IO (PtrConst.PtrConst A)))
hs_bindgen_403f49d7ddda5bbf =
  fmap BG.fromFFIType hs_bindgen_403f49d7ddda5bbf_base

{-# NOINLINE a_quux #-}
{-| __C declaration:__ @a_quux@

    __defined at:__ @edge-cases\/void_types.h 38:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_quux :: BG.FunPtr (PtrConst.PtrConst A -> IO (PtrConst.PtrConst A))
a_quux =
  BG.unsafePerformIO hs_bindgen_403f49d7ddda5bbf

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_foo@
foreign import ccall unsafe "hs_bindgen_731ffac1d524680f" hs_bindgen_731ffac1d524680f_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_foo@
hs_bindgen_731ffac1d524680f :: IO (BG.FunPtr (PtrConst.PtrConst B -> IO B))
hs_bindgen_731ffac1d524680f =
  fmap BG.fromFFIType hs_bindgen_731ffac1d524680f_base

{-# NOINLINE b_foo #-}
{-| __C declaration:__ @b_foo@

    __defined at:__ @edge-cases\/void_types.h 46:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_foo :: BG.FunPtr (PtrConst.PtrConst B -> IO B)
b_foo =
  BG.unsafePerformIO hs_bindgen_731ffac1d524680f

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_bar@
foreign import ccall unsafe "hs_bindgen_67b6b1d71eacb4b5" hs_bindgen_67b6b1d71eacb4b5_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_bar@
hs_bindgen_67b6b1d71eacb4b5 :: IO (BG.FunPtr (PtrConst.PtrConst B -> IO (PtrConst.PtrConst B)))
hs_bindgen_67b6b1d71eacb4b5 =
  fmap BG.fromFFIType hs_bindgen_67b6b1d71eacb4b5_base

{-# NOINLINE b_bar #-}
{-| __C declaration:__ @b_bar@

    __defined at:__ @edge-cases\/void_types.h 47:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_bar :: BG.FunPtr (PtrConst.PtrConst B -> IO (PtrConst.PtrConst B))
b_bar =
  BG.unsafePerformIO hs_bindgen_67b6b1d71eacb4b5

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_baz@
foreign import ccall unsafe "hs_bindgen_1b31bf82c165cff0" hs_bindgen_1b31bf82c165cff0_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_baz@
hs_bindgen_1b31bf82c165cff0 :: IO (BG.FunPtr (PtrConst.PtrConst B -> IO B))
hs_bindgen_1b31bf82c165cff0 =
  fmap BG.fromFFIType hs_bindgen_1b31bf82c165cff0_base

{-# NOINLINE b_baz #-}
{-| __C declaration:__ @b_baz@

    __defined at:__ @edge-cases\/void_types.h 48:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_baz :: BG.FunPtr (PtrConst.PtrConst B -> IO B)
b_baz =
  BG.unsafePerformIO hs_bindgen_1b31bf82c165cff0

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_quux@
foreign import ccall unsafe "hs_bindgen_d26c95ad7c34784d" hs_bindgen_d26c95ad7c34784d_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_quux@
hs_bindgen_d26c95ad7c34784d :: IO (BG.FunPtr (PtrConst.PtrConst B -> IO (PtrConst.PtrConst B)))
hs_bindgen_d26c95ad7c34784d =
  fmap BG.fromFFIType hs_bindgen_d26c95ad7c34784d_base

{-# NOINLINE b_quux #-}
{-| __C declaration:__ @b_quux@

    __defined at:__ @edge-cases\/void_types.h 49:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_quux :: BG.FunPtr (PtrConst.PtrConst B -> IO (PtrConst.PtrConst B))
b_quux =
  BG.unsafePerformIO hs_bindgen_d26c95ad7c34784d

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_foo@
foreign import ccall unsafe "hs_bindgen_0e9f11cbb5d9b78d" hs_bindgen_0e9f11cbb5d9b78d_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_foo@
hs_bindgen_0e9f11cbb5d9b78d :: IO (BG.FunPtr (BG.Ptr C -> IO C))
hs_bindgen_0e9f11cbb5d9b78d =
  fmap BG.fromFFIType hs_bindgen_0e9f11cbb5d9b78d_base

{-# NOINLINE c_foo #-}
{-| __C declaration:__ @c_foo@

    __defined at:__ @edge-cases\/void_types.h 57:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_foo :: BG.FunPtr (BG.Ptr C -> IO C)
c_foo =
  BG.unsafePerformIO hs_bindgen_0e9f11cbb5d9b78d

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_bar@
foreign import ccall unsafe "hs_bindgen_3fd1cf92e58040d7" hs_bindgen_3fd1cf92e58040d7_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_bar@
hs_bindgen_3fd1cf92e58040d7 :: IO (BG.FunPtr (BG.Ptr C -> IO (BG.Ptr C)))
hs_bindgen_3fd1cf92e58040d7 =
  fmap BG.fromFFIType hs_bindgen_3fd1cf92e58040d7_base

{-# NOINLINE c_bar #-}
{-| __C declaration:__ @c_bar@

    __defined at:__ @edge-cases\/void_types.h 58:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_bar :: BG.FunPtr (BG.Ptr C -> IO (BG.Ptr C))
c_bar =
  BG.unsafePerformIO hs_bindgen_3fd1cf92e58040d7

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_baz@
foreign import ccall unsafe "hs_bindgen_e90b59cc7a5864ed" hs_bindgen_e90b59cc7a5864ed_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_baz@
hs_bindgen_e90b59cc7a5864ed :: IO (BG.FunPtr (PtrConst.PtrConst C -> IO C))
hs_bindgen_e90b59cc7a5864ed =
  fmap BG.fromFFIType hs_bindgen_e90b59cc7a5864ed_base

{-# NOINLINE c_baz #-}
{-| __C declaration:__ @c_baz@

    __defined at:__ @edge-cases\/void_types.h 59:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_baz :: BG.FunPtr (PtrConst.PtrConst C -> IO C)
c_baz =
  BG.unsafePerformIO hs_bindgen_e90b59cc7a5864ed

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_quux@
foreign import ccall unsafe "hs_bindgen_28335f0cbdcbf54f" hs_bindgen_28335f0cbdcbf54f_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_quux@
hs_bindgen_28335f0cbdcbf54f :: IO (BG.FunPtr (PtrConst.PtrConst C -> IO (PtrConst.PtrConst C)))
hs_bindgen_28335f0cbdcbf54f =
  fmap BG.fromFFIType hs_bindgen_28335f0cbdcbf54f_base

{-# NOINLINE c_quux #-}
{-| __C declaration:__ @c_quux@

    __defined at:__ @edge-cases\/void_types.h 60:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_quux :: BG.FunPtr (PtrConst.PtrConst C -> IO (PtrConst.PtrConst C))
c_quux =
  BG.unsafePerformIO hs_bindgen_28335f0cbdcbf54f

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_foo@
foreign import ccall unsafe "hs_bindgen_27e3a28204a222a3" hs_bindgen_27e3a28204a222a3_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_foo@
hs_bindgen_27e3a28204a222a3 :: IO (BG.FunPtr (PtrConst.PtrConst D -> IO D))
hs_bindgen_27e3a28204a222a3 =
  fmap BG.fromFFIType hs_bindgen_27e3a28204a222a3_base

{-# NOINLINE d_foo #-}
{-| __C declaration:__ @d_foo@

    __defined at:__ @edge-cases\/void_types.h 68:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_foo :: BG.FunPtr (PtrConst.PtrConst D -> IO D)
d_foo =
  BG.unsafePerformIO hs_bindgen_27e3a28204a222a3

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_bar@
foreign import ccall unsafe "hs_bindgen_182cb00e6d3c7ca7" hs_bindgen_182cb00e6d3c7ca7_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_bar@
hs_bindgen_182cb00e6d3c7ca7 :: IO (BG.FunPtr (PtrConst.PtrConst D -> IO (PtrConst.PtrConst D)))
hs_bindgen_182cb00e6d3c7ca7 =
  fmap BG.fromFFIType hs_bindgen_182cb00e6d3c7ca7_base

{-# NOINLINE d_bar #-}
{-| __C declaration:__ @d_bar@

    __defined at:__ @edge-cases\/void_types.h 69:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_bar :: BG.FunPtr (PtrConst.PtrConst D -> IO (PtrConst.PtrConst D))
d_bar =
  BG.unsafePerformIO hs_bindgen_182cb00e6d3c7ca7

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_baz@
foreign import ccall unsafe "hs_bindgen_ad41f105fa8b1d41" hs_bindgen_ad41f105fa8b1d41_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_baz@
hs_bindgen_ad41f105fa8b1d41 :: IO (BG.FunPtr (PtrConst.PtrConst D -> IO D))
hs_bindgen_ad41f105fa8b1d41 =
  fmap BG.fromFFIType hs_bindgen_ad41f105fa8b1d41_base

{-# NOINLINE d_baz #-}
{-| __C declaration:__ @d_baz@

    __defined at:__ @edge-cases\/void_types.h 70:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_baz :: BG.FunPtr (PtrConst.PtrConst D -> IO D)
d_baz =
  BG.unsafePerformIO hs_bindgen_ad41f105fa8b1d41

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_quux@
foreign import ccall unsafe "hs_bindgen_3c61fe412e3c0178" hs_bindgen_3c61fe412e3c0178_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_quux@
hs_bindgen_3c61fe412e3c0178 :: IO (BG.FunPtr (PtrConst.PtrConst D -> IO (PtrConst.PtrConst D)))
hs_bindgen_3c61fe412e3c0178 =
  fmap BG.fromFFIType hs_bindgen_3c61fe412e3c0178_base

{-# NOINLINE d_quux #-}
{-| __C declaration:__ @d_quux@

    __defined at:__ @edge-cases\/void_types.h 71:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_quux :: BG.FunPtr (PtrConst.PtrConst D -> IO (PtrConst.PtrConst D))
d_quux =
  BG.unsafePerformIO hs_bindgen_3c61fe412e3c0178

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_foo@
foreign import ccall unsafe "hs_bindgen_e704942fdd803fb7" hs_bindgen_e704942fdd803fb7_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_foo@
hs_bindgen_e704942fdd803fb7 :: IO (BG.FunPtr (PtrConst.PtrConst E -> IO E))
hs_bindgen_e704942fdd803fb7 =
  fmap BG.fromFFIType hs_bindgen_e704942fdd803fb7_base

{-# NOINLINE e_foo #-}
{-| __C declaration:__ @e_foo@

    __defined at:__ @edge-cases\/void_types.h 79:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_foo :: BG.FunPtr (PtrConst.PtrConst E -> IO E)
e_foo =
  BG.unsafePerformIO hs_bindgen_e704942fdd803fb7

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_bar@
foreign import ccall unsafe "hs_bindgen_fb3aa90ae8a52ae4" hs_bindgen_fb3aa90ae8a52ae4_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_bar@
hs_bindgen_fb3aa90ae8a52ae4 :: IO (BG.FunPtr (PtrConst.PtrConst E -> IO (PtrConst.PtrConst E)))
hs_bindgen_fb3aa90ae8a52ae4 =
  fmap BG.fromFFIType hs_bindgen_fb3aa90ae8a52ae4_base

{-# NOINLINE e_bar #-}
{-| __C declaration:__ @e_bar@

    __defined at:__ @edge-cases\/void_types.h 80:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_bar :: BG.FunPtr (PtrConst.PtrConst E -> IO (PtrConst.PtrConst E))
e_bar =
  BG.unsafePerformIO hs_bindgen_fb3aa90ae8a52ae4

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_baz@
foreign import ccall unsafe "hs_bindgen_defdf2532bd272f4" hs_bindgen_defdf2532bd272f4_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_baz@
hs_bindgen_defdf2532bd272f4 :: IO (BG.FunPtr (PtrConst.PtrConst E -> IO E))
hs_bindgen_defdf2532bd272f4 =
  fmap BG.fromFFIType hs_bindgen_defdf2532bd272f4_base

{-# NOINLINE e_baz #-}
{-| __C declaration:__ @e_baz@

    __defined at:__ @edge-cases\/void_types.h 81:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_baz :: BG.FunPtr (PtrConst.PtrConst E -> IO E)
e_baz =
  BG.unsafePerformIO hs_bindgen_defdf2532bd272f4

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_quux@
foreign import ccall unsafe "hs_bindgen_ad20d9f2d5041426" hs_bindgen_ad20d9f2d5041426_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_quux@
hs_bindgen_ad20d9f2d5041426 :: IO (BG.FunPtr (PtrConst.PtrConst E -> IO (PtrConst.PtrConst E)))
hs_bindgen_ad20d9f2d5041426 =
  fmap BG.fromFFIType hs_bindgen_ad20d9f2d5041426_base

{-# NOINLINE e_quux #-}
{-| __C declaration:__ @e_quux@

    __defined at:__ @edge-cases\/void_types.h 82:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_quux :: BG.FunPtr (PtrConst.PtrConst E -> IO (PtrConst.PtrConst E))
e_quux =
  BG.unsafePerformIO hs_bindgen_ad20d9f2d5041426

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_foo@
foreign import ccall unsafe "hs_bindgen_06e3bdecf742e06c" hs_bindgen_06e3bdecf742e06c_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_foo@
hs_bindgen_06e3bdecf742e06c :: IO (BG.FunPtr (PtrConst.PtrConst F -> IO F))
hs_bindgen_06e3bdecf742e06c =
  fmap BG.fromFFIType hs_bindgen_06e3bdecf742e06c_base

{-# NOINLINE f_foo #-}
{-| __C declaration:__ @f_foo@

    __defined at:__ @edge-cases\/void_types.h 90:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_foo :: BG.FunPtr (PtrConst.PtrConst F -> IO F)
f_foo =
  BG.unsafePerformIO hs_bindgen_06e3bdecf742e06c

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_bar@
foreign import ccall unsafe "hs_bindgen_df91ca47ea3aef23" hs_bindgen_df91ca47ea3aef23_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_bar@
hs_bindgen_df91ca47ea3aef23 :: IO (BG.FunPtr (PtrConst.PtrConst F -> IO (PtrConst.PtrConst F)))
hs_bindgen_df91ca47ea3aef23 =
  fmap BG.fromFFIType hs_bindgen_df91ca47ea3aef23_base

{-# NOINLINE f_bar #-}
{-| __C declaration:__ @f_bar@

    __defined at:__ @edge-cases\/void_types.h 91:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_bar :: BG.FunPtr (PtrConst.PtrConst F -> IO (PtrConst.PtrConst F))
f_bar =
  BG.unsafePerformIO hs_bindgen_df91ca47ea3aef23

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_baz@
foreign import ccall unsafe "hs_bindgen_b28a846b0da1cf35" hs_bindgen_b28a846b0da1cf35_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_baz@
hs_bindgen_b28a846b0da1cf35 :: IO (BG.FunPtr (PtrConst.PtrConst F -> IO F))
hs_bindgen_b28a846b0da1cf35 =
  fmap BG.fromFFIType hs_bindgen_b28a846b0da1cf35_base

{-# NOINLINE f_baz #-}
{-| __C declaration:__ @f_baz@

    __defined at:__ @edge-cases\/void_types.h 92:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_baz :: BG.FunPtr (PtrConst.PtrConst F -> IO F)
f_baz =
  BG.unsafePerformIO hs_bindgen_b28a846b0da1cf35

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_quux@
foreign import ccall unsafe "hs_bindgen_db801f7ab9549b9f" hs_bindgen_db801f7ab9549b9f_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_quux@
hs_bindgen_db801f7ab9549b9f :: IO (BG.FunPtr (PtrConst.PtrConst F -> IO (PtrConst.PtrConst F)))
hs_bindgen_db801f7ab9549b9f =
  fmap BG.fromFFIType hs_bindgen_db801f7ab9549b9f_base

{-# NOINLINE f_quux #-}
{-| __C declaration:__ @f_quux@

    __defined at:__ @edge-cases\/void_types.h 93:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_quux :: BG.FunPtr (PtrConst.PtrConst F -> IO (PtrConst.PtrConst F))
f_quux =
  BG.unsafePerformIO hs_bindgen_db801f7ab9549b9f

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_foo@
foreign import ccall unsafe "hs_bindgen_f52541f0453e0c72" hs_bindgen_f52541f0453e0c72_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_foo@
hs_bindgen_f52541f0453e0c72 :: IO (BG.FunPtr (BG.Ptr () -> IO ()))
hs_bindgen_f52541f0453e0c72 =
  fmap BG.fromFFIType hs_bindgen_f52541f0453e0c72_base

{-# NOINLINE g_foo #-}
{-| __C declaration:__ @g_foo@

    __defined at:__ @edge-cases\/void_types.h 101:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_foo :: BG.FunPtr (BG.Ptr () -> IO ())
g_foo =
  BG.unsafePerformIO hs_bindgen_f52541f0453e0c72

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_bar@
foreign import ccall unsafe "hs_bindgen_def432067a39e28a" hs_bindgen_def432067a39e28a_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_bar@
hs_bindgen_def432067a39e28a :: IO (BG.FunPtr (BG.Ptr () -> IO (BG.Ptr ())))
hs_bindgen_def432067a39e28a =
  fmap BG.fromFFIType hs_bindgen_def432067a39e28a_base

{-# NOINLINE g_bar #-}
{-| __C declaration:__ @g_bar@

    __defined at:__ @edge-cases\/void_types.h 102:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_bar :: BG.FunPtr (BG.Ptr () -> IO (BG.Ptr ()))
g_bar =
  BG.unsafePerformIO hs_bindgen_def432067a39e28a

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_baz@
foreign import ccall unsafe "hs_bindgen_168d57595de51ec2" hs_bindgen_168d57595de51ec2_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_baz@
hs_bindgen_168d57595de51ec2 :: IO (BG.FunPtr (PtrConst.PtrConst () -> IO ()))
hs_bindgen_168d57595de51ec2 =
  fmap BG.fromFFIType hs_bindgen_168d57595de51ec2_base

{-# NOINLINE g_baz #-}
{-| __C declaration:__ @g_baz@

    __defined at:__ @edge-cases\/void_types.h 103:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_baz :: BG.FunPtr (PtrConst.PtrConst () -> IO ())
g_baz =
  BG.unsafePerformIO hs_bindgen_168d57595de51ec2

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_quux@
foreign import ccall unsafe "hs_bindgen_afd4a32822b1e50e" hs_bindgen_afd4a32822b1e50e_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_quux@
hs_bindgen_afd4a32822b1e50e :: IO (BG.FunPtr (PtrConst.PtrConst () -> IO (PtrConst.PtrConst ())))
hs_bindgen_afd4a32822b1e50e =
  fmap BG.fromFFIType hs_bindgen_afd4a32822b1e50e_base

{-# NOINLINE g_quux #-}
{-| __C declaration:__ @g_quux@

    __defined at:__ @edge-cases\/void_types.h 104:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_quux :: BG.FunPtr (PtrConst.PtrConst () -> IO (PtrConst.PtrConst ()))
g_quux =
  BG.unsafePerformIO hs_bindgen_afd4a32822b1e50e
