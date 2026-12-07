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
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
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
  , "void hs_bindgen_75d7073c2de1e6c0 ("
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
  , "A *hs_bindgen_4b0ff4679ddb562c ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return (a_bar)(arg1);"
  , "}"
  , "A const *hs_bindgen_ce7d0e70ff56b174 ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return (a_quux)(arg1);"
  , "}"
  , "B *hs_bindgen_a28b22c21a8e4488 ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return (b_bar)(arg1);"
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
     BG.Ptr BG.Void
  -> IO ()
hs_bindgen_e0520ab4e709998c =
  \x0 ->
    hs_bindgen_e0520ab4e709998c_base (BG.toFFIType x0)

{-| __C declaration:__ @foo@

    __defined at:__ @edge-cases\/void_types_external.h 3:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
foo ::
     BG.Ptr BG.Void
  -> IO ()
foo = hs_bindgen_e0520ab4e709998c

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_bar@
foreign import ccall unsafe "hs_bindgen_6ecbe9f5c6fd68e2" hs_bindgen_6ecbe9f5c6fd68e2_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_bar@
hs_bindgen_6ecbe9f5c6fd68e2 ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)
hs_bindgen_6ecbe9f5c6fd68e2 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_6ecbe9f5c6fd68e2_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @edge-cases\/void_types_external.h 4:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
bar ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)
bar = hs_bindgen_6ecbe9f5c6fd68e2

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_baz@
foreign import ccall unsafe "hs_bindgen_75d7073c2de1e6c0" hs_bindgen_75d7073c2de1e6c0_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_baz@
hs_bindgen_75d7073c2de1e6c0 ::
     PtrConst.PtrConst BG.Void
  -> IO ()
hs_bindgen_75d7073c2de1e6c0 =
  \x0 ->
    hs_bindgen_75d7073c2de1e6c0_base (BG.toFFIType x0)

{-| __C declaration:__ @baz@

    __defined at:__ @edge-cases\/void_types_external.h 5:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
baz ::
     PtrConst.PtrConst BG.Void
  -> IO ()
baz = hs_bindgen_75d7073c2de1e6c0

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_quux@
foreign import ccall unsafe "hs_bindgen_eb21e21a6604ee27" hs_bindgen_eb21e21a6604ee27_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Unsafe_quux@
hs_bindgen_eb21e21a6604ee27 ::
     PtrConst.PtrConst BG.Void
  -> IO (PtrConst.PtrConst BG.Void)
hs_bindgen_eb21e21a6604ee27 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_eb21e21a6604ee27_base (BG.toFFIType x0))

{-| __C declaration:__ @quux@

    __defined at:__ @edge-cases\/void_types_external.h 6:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
quux ::
     PtrConst.PtrConst BG.Void
  -> IO (PtrConst.PtrConst BG.Void)
quux = hs_bindgen_eb21e21a6604ee27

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
