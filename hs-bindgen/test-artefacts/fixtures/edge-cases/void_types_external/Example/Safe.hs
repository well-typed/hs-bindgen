{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.foo
    , Example.Safe.bar
    , Example.Safe.baz
    , Example.Safe.quux
    , Example.Safe.a_foo
    , Example.Safe.a_bar
    , Example.Safe.a_baz
    , Example.Safe.a_quux
    , Example.Safe.b_foo
    , Example.Safe.b_bar
    , Example.Safe.b_baz
    , Example.Safe.b_quux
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
  , "void hs_bindgen_7d5ea2f3d0c2252f ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  (foo)(arg1);"
  , "}"
  , "void *hs_bindgen_49c06f8ae935a22f ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return (bar)(arg1);"
  , "}"
  , "void const hs_bindgen_29f0ae77dffa2d1d ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  (baz)(arg1);"
  , "}"
  , "void const *hs_bindgen_db71c187b5abe83c ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return (quux)(arg1);"
  , "}"
  , "A hs_bindgen_6d3facbee1e00059 ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  (a_foo)(arg1);"
  , "}"
  , "A *hs_bindgen_3682f133217648c7 ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return (a_bar)(arg1);"
  , "}"
  , "A const hs_bindgen_38ed0232b7011800 ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  (a_baz)(arg1);"
  , "}"
  , "A const *hs_bindgen_d7962c93f70cd281 ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return (a_quux)(arg1);"
  , "}"
  , "B hs_bindgen_81d15d59b2a58133 ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  (b_foo)(arg1);"
  , "}"
  , "B *hs_bindgen_95446be220a40b31 ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return (b_bar)(arg1);"
  , "}"
  , "B const hs_bindgen_cc885f8ac4b5d774 ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  (b_baz)(arg1);"
  , "}"
  , "B const *hs_bindgen_ce61469bc89a2958 ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  return (b_quux)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_foo@
foreign import ccall safe "hs_bindgen_7d5ea2f3d0c2252f" hs_bindgen_7d5ea2f3d0c2252f_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_foo@
hs_bindgen_7d5ea2f3d0c2252f ::
     BG.Ptr ()
  -> IO ()
hs_bindgen_7d5ea2f3d0c2252f =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_7d5ea2f3d0c2252f_base (BG.toFFIType x0))

{-| __C declaration:__ @foo@

    __defined at:__ @edge-cases\/void_types_external.h 3:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
foo ::
     BG.Ptr ()
  -> IO ()
foo = hs_bindgen_7d5ea2f3d0c2252f

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_bar@
foreign import ccall safe "hs_bindgen_49c06f8ae935a22f" hs_bindgen_49c06f8ae935a22f_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_bar@
hs_bindgen_49c06f8ae935a22f ::
     BG.Ptr ()
  -> IO (BG.Ptr ())
hs_bindgen_49c06f8ae935a22f =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_49c06f8ae935a22f_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @edge-cases\/void_types_external.h 4:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
bar ::
     BG.Ptr ()
  -> IO (BG.Ptr ())
bar = hs_bindgen_49c06f8ae935a22f

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_baz@
foreign import ccall safe "hs_bindgen_29f0ae77dffa2d1d" hs_bindgen_29f0ae77dffa2d1d_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_baz@
hs_bindgen_29f0ae77dffa2d1d ::
     PtrConst.PtrConst ()
  -> IO ()
hs_bindgen_29f0ae77dffa2d1d =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_29f0ae77dffa2d1d_base (BG.toFFIType x0))

{-| __C declaration:__ @baz@

    __defined at:__ @edge-cases\/void_types_external.h 5:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
baz ::
     PtrConst.PtrConst ()
  -> IO ()
baz = hs_bindgen_29f0ae77dffa2d1d

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_quux@
foreign import ccall safe "hs_bindgen_db71c187b5abe83c" hs_bindgen_db71c187b5abe83c_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_quux@
hs_bindgen_db71c187b5abe83c ::
     PtrConst.PtrConst ()
  -> IO (PtrConst.PtrConst ())
hs_bindgen_db71c187b5abe83c =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_db71c187b5abe83c_base (BG.toFFIType x0))

{-| __C declaration:__ @quux@

    __defined at:__ @edge-cases\/void_types_external.h 6:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
quux ::
     PtrConst.PtrConst ()
  -> IO (PtrConst.PtrConst ())
quux = hs_bindgen_db71c187b5abe83c

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_a_foo@
foreign import ccall safe "hs_bindgen_6d3facbee1e00059" hs_bindgen_6d3facbee1e00059_base ::
     BG.Ptr BG.Void
  -> IO HsBindgen.Runtime.Support.Unit

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_a_foo@
hs_bindgen_6d3facbee1e00059 ::
     BG.Ptr M.A
  -> IO M.A
hs_bindgen_6d3facbee1e00059 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_6d3facbee1e00059_base (BG.toFFIType x0))

{-| __C declaration:__ @a_foo@

    __defined at:__ @edge-cases\/void_types_external.h 14:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_foo ::
     BG.Ptr M.A
  -> IO M.A
a_foo = hs_bindgen_6d3facbee1e00059

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_a_bar@
foreign import ccall safe "hs_bindgen_3682f133217648c7" hs_bindgen_3682f133217648c7_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_a_bar@
hs_bindgen_3682f133217648c7 ::
     BG.Ptr M.A
  -> IO (BG.Ptr M.A)
hs_bindgen_3682f133217648c7 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_3682f133217648c7_base (BG.toFFIType x0))

{-| __C declaration:__ @a_bar@

    __defined at:__ @edge-cases\/void_types_external.h 15:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_bar ::
     BG.Ptr M.A
  -> IO (BG.Ptr M.A)
a_bar = hs_bindgen_3682f133217648c7

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_a_baz@
foreign import ccall safe "hs_bindgen_38ed0232b7011800" hs_bindgen_38ed0232b7011800_base ::
     BG.Ptr BG.Void
  -> IO HsBindgen.Runtime.Support.Unit

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_a_baz@
hs_bindgen_38ed0232b7011800 ::
     PtrConst.PtrConst M.A
  -> IO M.A
hs_bindgen_38ed0232b7011800 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_38ed0232b7011800_base (BG.toFFIType x0))

{-| __C declaration:__ @a_baz@

    __defined at:__ @edge-cases\/void_types_external.h 16:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_baz ::
     PtrConst.PtrConst M.A
  -> IO M.A
a_baz = hs_bindgen_38ed0232b7011800

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_a_quux@
foreign import ccall safe "hs_bindgen_d7962c93f70cd281" hs_bindgen_d7962c93f70cd281_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_a_quux@
hs_bindgen_d7962c93f70cd281 ::
     PtrConst.PtrConst M.A
  -> IO (PtrConst.PtrConst M.A)
hs_bindgen_d7962c93f70cd281 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_d7962c93f70cd281_base (BG.toFFIType x0))

{-| __C declaration:__ @a_quux@

    __defined at:__ @edge-cases\/void_types_external.h 17:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_quux ::
     PtrConst.PtrConst M.A
  -> IO (PtrConst.PtrConst M.A)
a_quux = hs_bindgen_d7962c93f70cd281

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_b_foo@
foreign import ccall safe "hs_bindgen_81d15d59b2a58133" hs_bindgen_81d15d59b2a58133_base ::
     BG.Ptr BG.Void
  -> IO HsBindgen.Runtime.Support.Unit

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_b_foo@
hs_bindgen_81d15d59b2a58133 ::
     BG.Ptr B
  -> IO B
hs_bindgen_81d15d59b2a58133 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_81d15d59b2a58133_base (BG.toFFIType x0))

{-| __C declaration:__ @b_foo@

    __defined at:__ @edge-cases\/void_types_external.h 25:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_foo ::
     BG.Ptr B
  -> IO B
b_foo = hs_bindgen_81d15d59b2a58133

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_b_bar@
foreign import ccall safe "hs_bindgen_95446be220a40b31" hs_bindgen_95446be220a40b31_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_b_bar@
hs_bindgen_95446be220a40b31 ::
     BG.Ptr B
  -> IO (BG.Ptr B)
hs_bindgen_95446be220a40b31 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_95446be220a40b31_base (BG.toFFIType x0))

{-| __C declaration:__ @b_bar@

    __defined at:__ @edge-cases\/void_types_external.h 26:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_bar ::
     BG.Ptr B
  -> IO (BG.Ptr B)
b_bar = hs_bindgen_95446be220a40b31

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_b_baz@
foreign import ccall safe "hs_bindgen_cc885f8ac4b5d774" hs_bindgen_cc885f8ac4b5d774_base ::
     BG.Ptr BG.Void
  -> IO HsBindgen.Runtime.Support.Unit

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_b_baz@
hs_bindgen_cc885f8ac4b5d774 ::
     PtrConst.PtrConst B
  -> IO B
hs_bindgen_cc885f8ac4b5d774 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_cc885f8ac4b5d774_base (BG.toFFIType x0))

{-| __C declaration:__ @b_baz@

    __defined at:__ @edge-cases\/void_types_external.h 27:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_baz ::
     PtrConst.PtrConst B
  -> IO B
b_baz = hs_bindgen_cc885f8ac4b5d774

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_b_quux@
foreign import ccall safe "hs_bindgen_ce61469bc89a2958" hs_bindgen_ce61469bc89a2958_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_b_quux@
hs_bindgen_ce61469bc89a2958 ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
hs_bindgen_ce61469bc89a2958 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_ce61469bc89a2958_base (BG.toFFIType x0))

{-| __C declaration:__ @b_quux@

    __defined at:__ @edge-cases\/void_types_external.h 28:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_quux ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
b_quux = hs_bindgen_ce61469bc89a2958
