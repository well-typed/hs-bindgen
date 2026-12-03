{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.foo
    , Example.Safe.bar
    , Example.Safe.baz
    , Example.Safe.quux
    , Example.Safe.a_bar
    , Example.Safe.a_quux
    , Example.Safe.b_bar
    , Example.Safe.b_quux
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
  , "void hs_bindgen_29f0ae77dffa2d1d ("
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
  , "A *hs_bindgen_3682f133217648c7 ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return (a_bar)(arg1);"
  , "}"
  , "A const *hs_bindgen_d7962c93f70cd281 ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return (a_quux)(arg1);"
  , "}"
  , "B *hs_bindgen_95446be220a40b31 ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return (b_bar)(arg1);"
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
     BG.Ptr BG.Void
  -> IO ()
hs_bindgen_7d5ea2f3d0c2252f =
  \x0 ->
    hs_bindgen_7d5ea2f3d0c2252f_base (BG.toFFIType x0)

{-| __C declaration:__ @foo@

    __defined at:__ @edge-cases\/void_types_external.h 3:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
foo ::
     BG.Ptr BG.Void
  -> IO ()
foo = hs_bindgen_7d5ea2f3d0c2252f

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_bar@
foreign import ccall safe "hs_bindgen_49c06f8ae935a22f" hs_bindgen_49c06f8ae935a22f_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_bar@
hs_bindgen_49c06f8ae935a22f ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)
hs_bindgen_49c06f8ae935a22f =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_49c06f8ae935a22f_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @edge-cases\/void_types_external.h 4:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
bar ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)
bar = hs_bindgen_49c06f8ae935a22f

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_baz@
foreign import ccall safe "hs_bindgen_29f0ae77dffa2d1d" hs_bindgen_29f0ae77dffa2d1d_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_baz@
hs_bindgen_29f0ae77dffa2d1d ::
     PtrConst.PtrConst BG.Void
  -> IO ()
hs_bindgen_29f0ae77dffa2d1d =
  \x0 ->
    hs_bindgen_29f0ae77dffa2d1d_base (BG.toFFIType x0)

{-| __C declaration:__ @baz@

    __defined at:__ @edge-cases\/void_types_external.h 5:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
baz ::
     PtrConst.PtrConst BG.Void
  -> IO ()
baz = hs_bindgen_29f0ae77dffa2d1d

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_quux@
foreign import ccall safe "hs_bindgen_db71c187b5abe83c" hs_bindgen_db71c187b5abe83c_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_Safe_quux@
hs_bindgen_db71c187b5abe83c ::
     PtrConst.PtrConst BG.Void
  -> IO (PtrConst.PtrConst BG.Void)
hs_bindgen_db71c187b5abe83c =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_db71c187b5abe83c_base (BG.toFFIType x0))

{-| __C declaration:__ @quux@

    __defined at:__ @edge-cases\/void_types_external.h 6:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
quux ::
     PtrConst.PtrConst BG.Void
  -> IO (PtrConst.PtrConst BG.Void)
quux = hs_bindgen_db71c187b5abe83c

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

    __defined at:__ @edge-cases\/void_types_external.h 13:17@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_bar ::
     BG.Ptr M.A
  -> IO (BG.Ptr M.A)
a_bar = hs_bindgen_3682f133217648c7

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

    __defined at:__ @edge-cases\/void_types_external.h 15:17@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_quux ::
     PtrConst.PtrConst M.A
  -> IO (PtrConst.PtrConst M.A)
a_quux = hs_bindgen_d7962c93f70cd281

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

    __defined at:__ @edge-cases\/void_types_external.h 22:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_bar ::
     BG.Ptr B
  -> IO (BG.Ptr B)
b_bar = hs_bindgen_95446be220a40b31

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

    __defined at:__ @edge-cases\/void_types_external.h 24:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_quux ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
b_quux = hs_bindgen_ce61469bc89a2958
