{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.foo
    , Example.Unsafe.bar
    , Example.Unsafe.baz
    , Example.Unsafe.quux
    , Example.Unsafe.a_foo
    , Example.Unsafe.a_bar
    , Example.Unsafe.a_baz
    , Example.Unsafe.a_quux
    , Example.Unsafe.b_foo
    , Example.Unsafe.b_bar
    , Example.Unsafe.b_baz
    , Example.Unsafe.b_quux
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import qualified M
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/void_types_external.h>"
  , "void hs_bindgen_e0520ab4e709998c ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  (foo)(arg1);"
  , "}"
  , "void *hs_bindgen_6ecbe9f5c6fd68e2 ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return (bar)(arg1);"
  , "}"
  , "void const hs_bindgen_75d7073c2de1e6c0 ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  (baz)(arg1);"
  , "}"
  , "void const *hs_bindgen_eb21e21a6604ee27 ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return (quux)(arg1);"
  , "}"
  , "A hs_bindgen_80ee42178ccf4e39 ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  (a_foo)(arg1);"
  , "}"
  , "A *hs_bindgen_4b0ff4679ddb562c ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return (a_bar)(arg1);"
  , "}"
  , "A const hs_bindgen_2ce4f08949ee1dd6 ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  (a_baz)(arg1);"
  , "}"
  , "A const *hs_bindgen_ce7d0e70ff56b174 ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return (a_quux)(arg1);"
  , "}"
  , "B hs_bindgen_3d597f2a22d1cf8b ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  (b_foo)(arg1);"
  , "}"
  , "B *hs_bindgen_a28b22c21a8e4488 ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return (b_bar)(arg1);"
  , "}"
  , "B const hs_bindgen_61058cce7c152895 ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  (b_baz)(arg1);"
  , "}"
  , "B const *hs_bindgen_7e1cadc1ee41b776 ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  return (b_quux)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_foo@
foreign import ccall unsafe "hs_bindgen_e0520ab4e709998c" hs_bindgen_e0520ab4e709998c_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_foo@
hs_bindgen_e0520ab4e709998c ::
     BG.Ptr ()
  -> IO ()
hs_bindgen_e0520ab4e709998c =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_e0520ab4e709998c_base (BG.toFFIType x0))

{-| __C declaration:__ @foo@

    __defined at:__ @edge-cases\/void_types_external.h 3:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
foo ::
     BG.Ptr ()
  -> IO ()
foo = hs_bindgen_e0520ab4e709998c

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_bar@
foreign import ccall unsafe "hs_bindgen_6ecbe9f5c6fd68e2" hs_bindgen_6ecbe9f5c6fd68e2_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_bar@
hs_bindgen_6ecbe9f5c6fd68e2 ::
     BG.Ptr ()
  -> IO (BG.Ptr ())
hs_bindgen_6ecbe9f5c6fd68e2 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_6ecbe9f5c6fd68e2_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @edge-cases\/void_types_external.h 4:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
bar ::
     BG.Ptr ()
  -> IO (BG.Ptr ())
bar = hs_bindgen_6ecbe9f5c6fd68e2

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_baz@
foreign import ccall unsafe "hs_bindgen_75d7073c2de1e6c0" hs_bindgen_75d7073c2de1e6c0_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_baz@
hs_bindgen_75d7073c2de1e6c0 ::
     PtrConst.PtrConst ()
  -> IO ()
hs_bindgen_75d7073c2de1e6c0 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_75d7073c2de1e6c0_base (BG.toFFIType x0))

{-| __C declaration:__ @baz@

    __defined at:__ @edge-cases\/void_types_external.h 5:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
baz ::
     PtrConst.PtrConst ()
  -> IO ()
baz = hs_bindgen_75d7073c2de1e6c0

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_quux@
foreign import ccall unsafe "hs_bindgen_eb21e21a6604ee27" hs_bindgen_eb21e21a6604ee27_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_quux@
hs_bindgen_eb21e21a6604ee27 ::
     PtrConst.PtrConst ()
  -> IO (PtrConst.PtrConst ())
hs_bindgen_eb21e21a6604ee27 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_eb21e21a6604ee27_base (BG.toFFIType x0))

{-| __C declaration:__ @quux@

    __defined at:__ @edge-cases\/void_types_external.h 6:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
quux ::
     PtrConst.PtrConst ()
  -> IO (PtrConst.PtrConst ())
quux = hs_bindgen_eb21e21a6604ee27

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_a_foo@
foreign import ccall unsafe "hs_bindgen_80ee42178ccf4e39" hs_bindgen_80ee42178ccf4e39_base ::
     BG.Ptr BG.Void
  -> IO HsBindgen.Runtime.Support.Unit

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_a_foo@
hs_bindgen_80ee42178ccf4e39 ::
     BG.Ptr M.A
  -> IO M.A
hs_bindgen_80ee42178ccf4e39 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_80ee42178ccf4e39_base (BG.toFFIType x0))

{-| __C declaration:__ @a_foo@

    __defined at:__ @edge-cases\/void_types_external.h 14:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_foo ::
     BG.Ptr M.A
  -> IO M.A
a_foo = hs_bindgen_80ee42178ccf4e39

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_a_bar@
foreign import ccall unsafe "hs_bindgen_4b0ff4679ddb562c" hs_bindgen_4b0ff4679ddb562c_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_a_bar@
hs_bindgen_4b0ff4679ddb562c ::
     BG.Ptr M.A
  -> IO (BG.Ptr M.A)
hs_bindgen_4b0ff4679ddb562c =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_4b0ff4679ddb562c_base (BG.toFFIType x0))

{-| __C declaration:__ @a_bar@

    __defined at:__ @edge-cases\/void_types_external.h 15:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_bar ::
     BG.Ptr M.A
  -> IO (BG.Ptr M.A)
a_bar = hs_bindgen_4b0ff4679ddb562c

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_a_baz@
foreign import ccall unsafe "hs_bindgen_2ce4f08949ee1dd6" hs_bindgen_2ce4f08949ee1dd6_base ::
     BG.Ptr BG.Void
  -> IO HsBindgen.Runtime.Support.Unit

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_a_baz@
hs_bindgen_2ce4f08949ee1dd6 ::
     PtrConst.PtrConst M.A
  -> IO M.A
hs_bindgen_2ce4f08949ee1dd6 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_2ce4f08949ee1dd6_base (BG.toFFIType x0))

{-| __C declaration:__ @a_baz@

    __defined at:__ @edge-cases\/void_types_external.h 16:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_baz ::
     PtrConst.PtrConst M.A
  -> IO M.A
a_baz = hs_bindgen_2ce4f08949ee1dd6

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_a_quux@
foreign import ccall unsafe "hs_bindgen_ce7d0e70ff56b174" hs_bindgen_ce7d0e70ff56b174_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_a_quux@
hs_bindgen_ce7d0e70ff56b174 ::
     PtrConst.PtrConst M.A
  -> IO (PtrConst.PtrConst M.A)
hs_bindgen_ce7d0e70ff56b174 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_ce7d0e70ff56b174_base (BG.toFFIType x0))

{-| __C declaration:__ @a_quux@

    __defined at:__ @edge-cases\/void_types_external.h 17:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_quux ::
     PtrConst.PtrConst M.A
  -> IO (PtrConst.PtrConst M.A)
a_quux = hs_bindgen_ce7d0e70ff56b174

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_b_foo@
foreign import ccall unsafe "hs_bindgen_3d597f2a22d1cf8b" hs_bindgen_3d597f2a22d1cf8b_base ::
     BG.Ptr BG.Void
  -> IO HsBindgen.Runtime.Support.Unit

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_b_foo@
hs_bindgen_3d597f2a22d1cf8b ::
     BG.Ptr B
  -> IO B
hs_bindgen_3d597f2a22d1cf8b =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_3d597f2a22d1cf8b_base (BG.toFFIType x0))

{-| __C declaration:__ @b_foo@

    __defined at:__ @edge-cases\/void_types_external.h 25:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_foo ::
     BG.Ptr B
  -> IO B
b_foo = hs_bindgen_3d597f2a22d1cf8b

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_b_bar@
foreign import ccall unsafe "hs_bindgen_a28b22c21a8e4488" hs_bindgen_a28b22c21a8e4488_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_b_bar@
hs_bindgen_a28b22c21a8e4488 ::
     BG.Ptr B
  -> IO (BG.Ptr B)
hs_bindgen_a28b22c21a8e4488 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_a28b22c21a8e4488_base (BG.toFFIType x0))

{-| __C declaration:__ @b_bar@

    __defined at:__ @edge-cases\/void_types_external.h 26:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_bar ::
     BG.Ptr B
  -> IO (BG.Ptr B)
b_bar = hs_bindgen_a28b22c21a8e4488

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_b_baz@
foreign import ccall unsafe "hs_bindgen_61058cce7c152895" hs_bindgen_61058cce7c152895_base ::
     BG.Ptr BG.Void
  -> IO HsBindgen.Runtime.Support.Unit

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_b_baz@
hs_bindgen_61058cce7c152895 ::
     PtrConst.PtrConst B
  -> IO B
hs_bindgen_61058cce7c152895 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_61058cce7c152895_base (BG.toFFIType x0))

{-| __C declaration:__ @b_baz@

    __defined at:__ @edge-cases\/void_types_external.h 27:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_baz ::
     PtrConst.PtrConst B
  -> IO B
b_baz = hs_bindgen_61058cce7c152895

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_b_quux@
foreign import ccall unsafe "hs_bindgen_7e1cadc1ee41b776" hs_bindgen_7e1cadc1ee41b776_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_b_quux@
hs_bindgen_7e1cadc1ee41b776 ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
hs_bindgen_7e1cadc1ee41b776 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_7e1cadc1ee41b776_base (BG.toFFIType x0))

{-| __C declaration:__ @b_quux@

    __defined at:__ @edge-cases\/void_types_external.h 28:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_quux ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
b_quux = hs_bindgen_7e1cadc1ee41b776
