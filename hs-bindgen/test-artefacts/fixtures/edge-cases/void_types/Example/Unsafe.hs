{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.foo
    , Example.Unsafe.bar
    , Example.Unsafe.baz
    , Example.Unsafe.quux
    , Example.Unsafe.a_bar
    , Example.Unsafe.a_quux
    , Example.Unsafe.b_bar
    , Example.Unsafe.b_quux
    , Example.Unsafe.c_bar
    , Example.Unsafe.c_quux
    , Example.Unsafe.d_bar
    , Example.Unsafe.d_quux
    , Example.Unsafe.e_bar
    , Example.Unsafe.e_quux
    , Example.Unsafe.f_bar
    , Example.Unsafe.f_quux
    , Example.Unsafe.g_foo
    , Example.Unsafe.g_bar
    , Example.Unsafe.g_baz
    , Example.Unsafe.g_quux
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/void_types.h>"
  , "void hs_bindgen_0d141d63d7ab2525 ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  (foo)(arg1);"
  , "}"
  , "void *hs_bindgen_c7f7beb137ae4971 ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return (bar)(arg1);"
  , "}"
  , "void hs_bindgen_a8a0424ef8122ced ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  (baz)(arg1);"
  , "}"
  , "void const *hs_bindgen_fbaf472bee265263 ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return (quux)(arg1);"
  , "}"
  , "A *hs_bindgen_1514d471eb2653bf ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return (a_bar)(arg1);"
  , "}"
  , "A const *hs_bindgen_77a017d633214fce ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return (a_quux)(arg1);"
  , "}"
  , "B *hs_bindgen_1b8f0e5475f54b22 ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return (b_bar)(arg1);"
  , "}"
  , "B const *hs_bindgen_71ee32eb5687e156 ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  return (b_quux)(arg1);"
  , "}"
  , "C *hs_bindgen_ae7234802c8e6743 ("
  , "  C *arg1"
  , ")"
  , "{"
  , "  return (c_bar)(arg1);"
  , "}"
  , "C const *hs_bindgen_489649dca299f63d ("
  , "  C const *arg1"
  , ")"
  , "{"
  , "  return (c_quux)(arg1);"
  , "}"
  , "D *hs_bindgen_b9e49463d5a073f5 ("
  , "  D *arg1"
  , ")"
  , "{"
  , "  return (d_bar)(arg1);"
  , "}"
  , "D const *hs_bindgen_fdacad3097216f1a ("
  , "  D const *arg1"
  , ")"
  , "{"
  , "  return (d_quux)(arg1);"
  , "}"
  , "E *hs_bindgen_ac129511c2eeaad1 ("
  , "  E *arg1"
  , ")"
  , "{"
  , "  return (e_bar)(arg1);"
  , "}"
  , "E const *hs_bindgen_3be5760c89fb2696 ("
  , "  E const *arg1"
  , ")"
  , "{"
  , "  return (e_quux)(arg1);"
  , "}"
  , "F *hs_bindgen_6fb3c1039e6017b0 ("
  , "  F *arg1"
  , ")"
  , "{"
  , "  return (f_bar)(arg1);"
  , "}"
  , "F const *hs_bindgen_6307558f6e4f4516 ("
  , "  F const *arg1"
  , ")"
  , "{"
  , "  return (f_quux)(arg1);"
  , "}"
  , "void hs_bindgen_4857b9f929c938f0 ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  (g_foo)(arg1);"
  , "}"
  , "void *hs_bindgen_866a6d6eb89ac7f5 ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return (g_bar)(arg1);"
  , "}"
  , "void hs_bindgen_3d457cce2abaf8f5 ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  (g_baz)(arg1);"
  , "}"
  , "void const *hs_bindgen_45f9937f05cb4e4a ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return (g_quux)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_foo@
foreign import ccall unsafe "hs_bindgen_0d141d63d7ab2525" hs_bindgen_0d141d63d7ab2525_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_foo@
hs_bindgen_0d141d63d7ab2525 ::
     BG.Ptr BG.Void
  -> IO ()
hs_bindgen_0d141d63d7ab2525 =
  \x0 ->
    hs_bindgen_0d141d63d7ab2525_base (BG.toFFIType x0)

{-| __C declaration:__ @foo@

    __defined at:__ @edge-cases\/void_types.h 24:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
foo ::
     BG.Ptr BG.Void
  -> IO ()
foo = hs_bindgen_0d141d63d7ab2525

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_bar@
foreign import ccall unsafe "hs_bindgen_c7f7beb137ae4971" hs_bindgen_c7f7beb137ae4971_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_bar@
hs_bindgen_c7f7beb137ae4971 ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)
hs_bindgen_c7f7beb137ae4971 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_c7f7beb137ae4971_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @edge-cases\/void_types.h 25:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
bar ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)
bar = hs_bindgen_c7f7beb137ae4971

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_baz@
foreign import ccall unsafe "hs_bindgen_a8a0424ef8122ced" hs_bindgen_a8a0424ef8122ced_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_baz@
hs_bindgen_a8a0424ef8122ced ::
     PtrConst.PtrConst BG.Void
  -> IO ()
hs_bindgen_a8a0424ef8122ced =
  \x0 ->
    hs_bindgen_a8a0424ef8122ced_base (BG.toFFIType x0)

{-| __C declaration:__ @baz@

    __defined at:__ @edge-cases\/void_types.h 26:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
baz ::
     PtrConst.PtrConst BG.Void
  -> IO ()
baz = hs_bindgen_a8a0424ef8122ced

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_quux@
foreign import ccall unsafe "hs_bindgen_fbaf472bee265263" hs_bindgen_fbaf472bee265263_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_quux@
hs_bindgen_fbaf472bee265263 ::
     PtrConst.PtrConst BG.Void
  -> IO (PtrConst.PtrConst BG.Void)
hs_bindgen_fbaf472bee265263 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_fbaf472bee265263_base (BG.toFFIType x0))

{-| __C declaration:__ @quux@

    __defined at:__ @edge-cases\/void_types.h 27:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
quux ::
     PtrConst.PtrConst BG.Void
  -> IO (PtrConst.PtrConst BG.Void)
quux = hs_bindgen_fbaf472bee265263

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_a_bar@
foreign import ccall unsafe "hs_bindgen_1514d471eb2653bf" hs_bindgen_1514d471eb2653bf_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_a_bar@
hs_bindgen_1514d471eb2653bf ::
     BG.Ptr A
  -> IO (BG.Ptr A)
hs_bindgen_1514d471eb2653bf =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_1514d471eb2653bf_base (BG.toFFIType x0))

{-| __C declaration:__ @a_bar@

    __defined at:__ @edge-cases\/void_types.h 36:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_bar ::
     BG.Ptr A
  -> IO (BG.Ptr A)
a_bar = hs_bindgen_1514d471eb2653bf

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_a_quux@
foreign import ccall unsafe "hs_bindgen_77a017d633214fce" hs_bindgen_77a017d633214fce_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_a_quux@
hs_bindgen_77a017d633214fce ::
     PtrConst.PtrConst A
  -> IO (PtrConst.PtrConst A)
hs_bindgen_77a017d633214fce =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_77a017d633214fce_base (BG.toFFIType x0))

{-| __C declaration:__ @a_quux@

    __defined at:__ @edge-cases\/void_types.h 38:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_quux ::
     PtrConst.PtrConst A
  -> IO (PtrConst.PtrConst A)
a_quux = hs_bindgen_77a017d633214fce

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_b_bar@
foreign import ccall unsafe "hs_bindgen_1b8f0e5475f54b22" hs_bindgen_1b8f0e5475f54b22_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_b_bar@
hs_bindgen_1b8f0e5475f54b22 ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
hs_bindgen_1b8f0e5475f54b22 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_1b8f0e5475f54b22_base (BG.toFFIType x0))

{-| __C declaration:__ @b_bar@

    __defined at:__ @edge-cases\/void_types.h 47:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_bar ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
b_bar = hs_bindgen_1b8f0e5475f54b22

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_b_quux@
foreign import ccall unsafe "hs_bindgen_71ee32eb5687e156" hs_bindgen_71ee32eb5687e156_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_b_quux@
hs_bindgen_71ee32eb5687e156 ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
hs_bindgen_71ee32eb5687e156 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_71ee32eb5687e156_base (BG.toFFIType x0))

{-| __C declaration:__ @b_quux@

    __defined at:__ @edge-cases\/void_types.h 49:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_quux ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
b_quux = hs_bindgen_71ee32eb5687e156

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_c_bar@
foreign import ccall unsafe "hs_bindgen_ae7234802c8e6743" hs_bindgen_ae7234802c8e6743_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_c_bar@
hs_bindgen_ae7234802c8e6743 ::
     BG.Ptr C
  -> IO (BG.Ptr C)
hs_bindgen_ae7234802c8e6743 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_ae7234802c8e6743_base (BG.toFFIType x0))

{-| __C declaration:__ @c_bar@

    __defined at:__ @edge-cases\/void_types.h 58:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_bar ::
     BG.Ptr C
  -> IO (BG.Ptr C)
c_bar = hs_bindgen_ae7234802c8e6743

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_c_quux@
foreign import ccall unsafe "hs_bindgen_489649dca299f63d" hs_bindgen_489649dca299f63d_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_c_quux@
hs_bindgen_489649dca299f63d ::
     PtrConst.PtrConst C
  -> IO (PtrConst.PtrConst C)
hs_bindgen_489649dca299f63d =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_489649dca299f63d_base (BG.toFFIType x0))

{-| __C declaration:__ @c_quux@

    __defined at:__ @edge-cases\/void_types.h 60:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_quux ::
     PtrConst.PtrConst C
  -> IO (PtrConst.PtrConst C)
c_quux = hs_bindgen_489649dca299f63d

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_d_bar@
foreign import ccall unsafe "hs_bindgen_b9e49463d5a073f5" hs_bindgen_b9e49463d5a073f5_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_d_bar@
hs_bindgen_b9e49463d5a073f5 ::
     PtrConst.PtrConst D
  -> IO (PtrConst.PtrConst D)
hs_bindgen_b9e49463d5a073f5 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_b9e49463d5a073f5_base (BG.toFFIType x0))

{-| __C declaration:__ @d_bar@

    __defined at:__ @edge-cases\/void_types.h 69:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_bar ::
     PtrConst.PtrConst D
  -> IO (PtrConst.PtrConst D)
d_bar = hs_bindgen_b9e49463d5a073f5

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_d_quux@
foreign import ccall unsafe "hs_bindgen_fdacad3097216f1a" hs_bindgen_fdacad3097216f1a_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_d_quux@
hs_bindgen_fdacad3097216f1a ::
     PtrConst.PtrConst D
  -> IO (PtrConst.PtrConst D)
hs_bindgen_fdacad3097216f1a =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_fdacad3097216f1a_base (BG.toFFIType x0))

{-| __C declaration:__ @d_quux@

    __defined at:__ @edge-cases\/void_types.h 71:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_quux ::
     PtrConst.PtrConst D
  -> IO (PtrConst.PtrConst D)
d_quux = hs_bindgen_fdacad3097216f1a

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_e_bar@
foreign import ccall unsafe "hs_bindgen_ac129511c2eeaad1" hs_bindgen_ac129511c2eeaad1_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_e_bar@
hs_bindgen_ac129511c2eeaad1 ::
     PtrConst.PtrConst E
  -> IO (PtrConst.PtrConst E)
hs_bindgen_ac129511c2eeaad1 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_ac129511c2eeaad1_base (BG.toFFIType x0))

{-| __C declaration:__ @e_bar@

    __defined at:__ @edge-cases\/void_types.h 80:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_bar ::
     PtrConst.PtrConst E
  -> IO (PtrConst.PtrConst E)
e_bar = hs_bindgen_ac129511c2eeaad1

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_e_quux@
foreign import ccall unsafe "hs_bindgen_3be5760c89fb2696" hs_bindgen_3be5760c89fb2696_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_e_quux@
hs_bindgen_3be5760c89fb2696 ::
     PtrConst.PtrConst E
  -> IO (PtrConst.PtrConst E)
hs_bindgen_3be5760c89fb2696 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_3be5760c89fb2696_base (BG.toFFIType x0))

{-| __C declaration:__ @e_quux@

    __defined at:__ @edge-cases\/void_types.h 82:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_quux ::
     PtrConst.PtrConst E
  -> IO (PtrConst.PtrConst E)
e_quux = hs_bindgen_3be5760c89fb2696

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_f_bar@
foreign import ccall unsafe "hs_bindgen_6fb3c1039e6017b0" hs_bindgen_6fb3c1039e6017b0_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_f_bar@
hs_bindgen_6fb3c1039e6017b0 ::
     PtrConst.PtrConst F
  -> IO (PtrConst.PtrConst F)
hs_bindgen_6fb3c1039e6017b0 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_6fb3c1039e6017b0_base (BG.toFFIType x0))

{-| __C declaration:__ @f_bar@

    __defined at:__ @edge-cases\/void_types.h 91:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_bar ::
     PtrConst.PtrConst F
  -> IO (PtrConst.PtrConst F)
f_bar = hs_bindgen_6fb3c1039e6017b0

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_f_quux@
foreign import ccall unsafe "hs_bindgen_6307558f6e4f4516" hs_bindgen_6307558f6e4f4516_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_f_quux@
hs_bindgen_6307558f6e4f4516 ::
     PtrConst.PtrConst F
  -> IO (PtrConst.PtrConst F)
hs_bindgen_6307558f6e4f4516 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_6307558f6e4f4516_base (BG.toFFIType x0))

{-| __C declaration:__ @f_quux@

    __defined at:__ @edge-cases\/void_types.h 93:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_quux ::
     PtrConst.PtrConst F
  -> IO (PtrConst.PtrConst F)
f_quux = hs_bindgen_6307558f6e4f4516

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_g_foo@
foreign import ccall unsafe "hs_bindgen_4857b9f929c938f0" hs_bindgen_4857b9f929c938f0_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_g_foo@
hs_bindgen_4857b9f929c938f0 ::
     BG.Ptr BG.Void
  -> IO ()
hs_bindgen_4857b9f929c938f0 =
  \x0 ->
    hs_bindgen_4857b9f929c938f0_base (BG.toFFIType x0)

{-| __C declaration:__ @g_foo@

    __defined at:__ @edge-cases\/void_types.h 101:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_foo ::
     BG.Ptr BG.Void
  -> IO ()
g_foo = hs_bindgen_4857b9f929c938f0

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_g_bar@
foreign import ccall unsafe "hs_bindgen_866a6d6eb89ac7f5" hs_bindgen_866a6d6eb89ac7f5_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_g_bar@
hs_bindgen_866a6d6eb89ac7f5 ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)
hs_bindgen_866a6d6eb89ac7f5 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_866a6d6eb89ac7f5_base (BG.toFFIType x0))

{-| __C declaration:__ @g_bar@

    __defined at:__ @edge-cases\/void_types.h 102:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_bar ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)
g_bar = hs_bindgen_866a6d6eb89ac7f5

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_g_baz@
foreign import ccall unsafe "hs_bindgen_3d457cce2abaf8f5" hs_bindgen_3d457cce2abaf8f5_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_g_baz@
hs_bindgen_3d457cce2abaf8f5 ::
     PtrConst.PtrConst BG.Void
  -> IO ()
hs_bindgen_3d457cce2abaf8f5 =
  \x0 ->
    hs_bindgen_3d457cce2abaf8f5_base (BG.toFFIType x0)

{-| __C declaration:__ @g_baz@

    __defined at:__ @edge-cases\/void_types.h 103:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_baz ::
     PtrConst.PtrConst BG.Void
  -> IO ()
g_baz = hs_bindgen_3d457cce2abaf8f5

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_g_quux@
foreign import ccall unsafe "hs_bindgen_45f9937f05cb4e4a" hs_bindgen_45f9937f05cb4e4a_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Unsafe_g_quux@
hs_bindgen_45f9937f05cb4e4a ::
     PtrConst.PtrConst BG.Void
  -> IO (PtrConst.PtrConst BG.Void)
hs_bindgen_45f9937f05cb4e4a =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_45f9937f05cb4e4a_base (BG.toFFIType x0))

{-| __C declaration:__ @g_quux@

    __defined at:__ @edge-cases\/void_types.h 104:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_quux ::
     PtrConst.PtrConst BG.Void
  -> IO (PtrConst.PtrConst BG.Void)
g_quux = hs_bindgen_45f9937f05cb4e4a
