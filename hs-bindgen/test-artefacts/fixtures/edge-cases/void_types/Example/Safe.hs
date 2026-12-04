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
    , Example.Safe.c_foo
    , Example.Safe.c_bar
    , Example.Safe.c_baz
    , Example.Safe.c_quux
    , Example.Safe.d_foo
    , Example.Safe.d_bar
    , Example.Safe.d_baz
    , Example.Safe.d_quux
    , Example.Safe.e_foo
    , Example.Safe.e_bar
    , Example.Safe.e_baz
    , Example.Safe.e_quux
    , Example.Safe.f_foo
    , Example.Safe.f_bar
    , Example.Safe.f_baz
    , Example.Safe.f_quux
    , Example.Safe.g_foo
    , Example.Safe.g_bar
    , Example.Safe.g_baz
    , Example.Safe.g_quux
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/void_types.h>"
  , "void hs_bindgen_7cf43513e3726282 ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  (foo)(arg1);"
  , "}"
  , "void *hs_bindgen_4b735a77bda34f8b ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return (bar)(arg1);"
  , "}"
  , "void const hs_bindgen_254d28517f0a9301 ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  (baz)(arg1);"
  , "}"
  , "void const *hs_bindgen_2cbea3993941e1ce ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return (quux)(arg1);"
  , "}"
  , "A hs_bindgen_d902fed922e9f31a ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  (a_foo)(arg1);"
  , "}"
  , "A *hs_bindgen_7235449688140f86 ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return (a_bar)(arg1);"
  , "}"
  , "A const hs_bindgen_41900f3f0feafb14 ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  (a_baz)(arg1);"
  , "}"
  , "A const *hs_bindgen_ffef4ca06b132a05 ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return (a_quux)(arg1);"
  , "}"
  , "B hs_bindgen_42c8869f6bda7bdd ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  (b_foo)(arg1);"
  , "}"
  , "B *hs_bindgen_64a89f00d6faed02 ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return (b_bar)(arg1);"
  , "}"
  , "B const hs_bindgen_3bff373d775d2502 ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  (b_baz)(arg1);"
  , "}"
  , "B const *hs_bindgen_1c3b4c01e4d064ff ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  return (b_quux)(arg1);"
  , "}"
  , "C hs_bindgen_c1c18c7fe05ea9a6 ("
  , "  C *arg1"
  , ")"
  , "{"
  , "  (c_foo)(arg1);"
  , "}"
  , "C *hs_bindgen_48051803df673e3b ("
  , "  C *arg1"
  , ")"
  , "{"
  , "  return (c_bar)(arg1);"
  , "}"
  , "C const hs_bindgen_2fff079210c1b140 ("
  , "  C const *arg1"
  , ")"
  , "{"
  , "  (c_baz)(arg1);"
  , "}"
  , "C const *hs_bindgen_5f774874803e5353 ("
  , "  C const *arg1"
  , ")"
  , "{"
  , "  return (c_quux)(arg1);"
  , "}"
  , "D hs_bindgen_52de88c89854736d ("
  , "  D *arg1"
  , ")"
  , "{"
  , "  (d_foo)(arg1);"
  , "}"
  , "D *hs_bindgen_3043990f12a4a1d3 ("
  , "  D *arg1"
  , ")"
  , "{"
  , "  return (d_bar)(arg1);"
  , "}"
  , "D const hs_bindgen_1c70bda8ab8ce413 ("
  , "  D const *arg1"
  , ")"
  , "{"
  , "  (d_baz)(arg1);"
  , "}"
  , "D const *hs_bindgen_835eba251c84cf66 ("
  , "  D const *arg1"
  , ")"
  , "{"
  , "  return (d_quux)(arg1);"
  , "}"
  , "E hs_bindgen_94c3575655efacf8 ("
  , "  E *arg1"
  , ")"
  , "{"
  , "  (e_foo)(arg1);"
  , "}"
  , "E *hs_bindgen_d805285e935ca17d ("
  , "  E *arg1"
  , ")"
  , "{"
  , "  return (e_bar)(arg1);"
  , "}"
  , "E const hs_bindgen_c2283918c61beab5 ("
  , "  E const *arg1"
  , ")"
  , "{"
  , "  (e_baz)(arg1);"
  , "}"
  , "E const *hs_bindgen_ec21918bcf44903b ("
  , "  E const *arg1"
  , ")"
  , "{"
  , "  return (e_quux)(arg1);"
  , "}"
  , "F hs_bindgen_22d03ce14e3f4ac3 ("
  , "  F *arg1"
  , ")"
  , "{"
  , "  (f_foo)(arg1);"
  , "}"
  , "F *hs_bindgen_201a0320314311da ("
  , "  F *arg1"
  , ")"
  , "{"
  , "  return (f_bar)(arg1);"
  , "}"
  , "F const hs_bindgen_93aa293d1e924233 ("
  , "  F const *arg1"
  , ")"
  , "{"
  , "  (f_baz)(arg1);"
  , "}"
  , "F const *hs_bindgen_59383279a6948a53 ("
  , "  F const *arg1"
  , ")"
  , "{"
  , "  return (f_quux)(arg1);"
  , "}"
  , "void hs_bindgen_22ad6d82f6426fae ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  (g_foo)(arg1);"
  , "}"
  , "void *hs_bindgen_1afdcd778da38f76 ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return (g_bar)(arg1);"
  , "}"
  , "void const hs_bindgen_86d7b6d5f170ab3e ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  (g_baz)(arg1);"
  , "}"
  , "void const *hs_bindgen_ba77806d7ee335d5 ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return (g_quux)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_foo@
foreign import ccall safe "hs_bindgen_7cf43513e3726282" hs_bindgen_7cf43513e3726282_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_foo@
hs_bindgen_7cf43513e3726282 ::
     BG.Ptr ()
  -> IO ()
hs_bindgen_7cf43513e3726282 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_7cf43513e3726282_base (BG.toFFIType x0))

{-| __C declaration:__ @foo@

    __defined at:__ @edge-cases\/void_types.h 24:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
foo ::
     BG.Ptr ()
  -> IO ()
foo = hs_bindgen_7cf43513e3726282

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_bar@
foreign import ccall safe "hs_bindgen_4b735a77bda34f8b" hs_bindgen_4b735a77bda34f8b_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_bar@
hs_bindgen_4b735a77bda34f8b ::
     BG.Ptr ()
  -> IO (BG.Ptr ())
hs_bindgen_4b735a77bda34f8b =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_4b735a77bda34f8b_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @edge-cases\/void_types.h 25:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
bar ::
     BG.Ptr ()
  -> IO (BG.Ptr ())
bar = hs_bindgen_4b735a77bda34f8b

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_baz@
foreign import ccall safe "hs_bindgen_254d28517f0a9301" hs_bindgen_254d28517f0a9301_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_baz@
hs_bindgen_254d28517f0a9301 ::
     PtrConst.PtrConst ()
  -> IO ()
hs_bindgen_254d28517f0a9301 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_254d28517f0a9301_base (BG.toFFIType x0))

{-| __C declaration:__ @baz@

    __defined at:__ @edge-cases\/void_types.h 26:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
baz ::
     PtrConst.PtrConst ()
  -> IO ()
baz = hs_bindgen_254d28517f0a9301

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_quux@
foreign import ccall safe "hs_bindgen_2cbea3993941e1ce" hs_bindgen_2cbea3993941e1ce_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_quux@
hs_bindgen_2cbea3993941e1ce ::
     PtrConst.PtrConst ()
  -> IO (PtrConst.PtrConst ())
hs_bindgen_2cbea3993941e1ce =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_2cbea3993941e1ce_base (BG.toFFIType x0))

{-| __C declaration:__ @quux@

    __defined at:__ @edge-cases\/void_types.h 27:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
quux ::
     PtrConst.PtrConst ()
  -> IO (PtrConst.PtrConst ())
quux = hs_bindgen_2cbea3993941e1ce

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_a_foo@
foreign import ccall safe "hs_bindgen_d902fed922e9f31a" hs_bindgen_d902fed922e9f31a_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_a_foo@
hs_bindgen_d902fed922e9f31a ::
     BG.Ptr A
  -> IO A
hs_bindgen_d902fed922e9f31a =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_d902fed922e9f31a_base (BG.toFFIType x0))

{-| __C declaration:__ @a_foo@

    __defined at:__ @edge-cases\/void_types.h 35:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_foo ::
     BG.Ptr A
  -> IO A
a_foo = hs_bindgen_d902fed922e9f31a

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_a_bar@
foreign import ccall safe "hs_bindgen_7235449688140f86" hs_bindgen_7235449688140f86_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_a_bar@
hs_bindgen_7235449688140f86 ::
     BG.Ptr A
  -> IO (BG.Ptr A)
hs_bindgen_7235449688140f86 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_7235449688140f86_base (BG.toFFIType x0))

{-| __C declaration:__ @a_bar@

    __defined at:__ @edge-cases\/void_types.h 36:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_bar ::
     BG.Ptr A
  -> IO (BG.Ptr A)
a_bar = hs_bindgen_7235449688140f86

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_a_baz@
foreign import ccall safe "hs_bindgen_41900f3f0feafb14" hs_bindgen_41900f3f0feafb14_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_a_baz@
hs_bindgen_41900f3f0feafb14 ::
     PtrConst.PtrConst A
  -> IO A
hs_bindgen_41900f3f0feafb14 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_41900f3f0feafb14_base (BG.toFFIType x0))

{-| __C declaration:__ @a_baz@

    __defined at:__ @edge-cases\/void_types.h 37:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_baz ::
     PtrConst.PtrConst A
  -> IO A
a_baz = hs_bindgen_41900f3f0feafb14

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_a_quux@
foreign import ccall safe "hs_bindgen_ffef4ca06b132a05" hs_bindgen_ffef4ca06b132a05_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_a_quux@
hs_bindgen_ffef4ca06b132a05 ::
     PtrConst.PtrConst A
  -> IO (PtrConst.PtrConst A)
hs_bindgen_ffef4ca06b132a05 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_ffef4ca06b132a05_base (BG.toFFIType x0))

{-| __C declaration:__ @a_quux@

    __defined at:__ @edge-cases\/void_types.h 38:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_quux ::
     PtrConst.PtrConst A
  -> IO (PtrConst.PtrConst A)
a_quux = hs_bindgen_ffef4ca06b132a05

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_b_foo@
foreign import ccall safe "hs_bindgen_42c8869f6bda7bdd" hs_bindgen_42c8869f6bda7bdd_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_b_foo@
hs_bindgen_42c8869f6bda7bdd ::
     PtrConst.PtrConst B
  -> IO B
hs_bindgen_42c8869f6bda7bdd =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_42c8869f6bda7bdd_base (BG.toFFIType x0))

{-| __C declaration:__ @b_foo@

    __defined at:__ @edge-cases\/void_types.h 46:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_foo ::
     PtrConst.PtrConst B
  -> IO B
b_foo = hs_bindgen_42c8869f6bda7bdd

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_b_bar@
foreign import ccall safe "hs_bindgen_64a89f00d6faed02" hs_bindgen_64a89f00d6faed02_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_b_bar@
hs_bindgen_64a89f00d6faed02 ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
hs_bindgen_64a89f00d6faed02 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_64a89f00d6faed02_base (BG.toFFIType x0))

{-| __C declaration:__ @b_bar@

    __defined at:__ @edge-cases\/void_types.h 47:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_bar ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
b_bar = hs_bindgen_64a89f00d6faed02

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_b_baz@
foreign import ccall safe "hs_bindgen_3bff373d775d2502" hs_bindgen_3bff373d775d2502_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_b_baz@
hs_bindgen_3bff373d775d2502 ::
     PtrConst.PtrConst B
  -> IO B
hs_bindgen_3bff373d775d2502 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_3bff373d775d2502_base (BG.toFFIType x0))

{-| __C declaration:__ @b_baz@

    __defined at:__ @edge-cases\/void_types.h 48:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_baz ::
     PtrConst.PtrConst B
  -> IO B
b_baz = hs_bindgen_3bff373d775d2502

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_b_quux@
foreign import ccall safe "hs_bindgen_1c3b4c01e4d064ff" hs_bindgen_1c3b4c01e4d064ff_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_b_quux@
hs_bindgen_1c3b4c01e4d064ff ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
hs_bindgen_1c3b4c01e4d064ff =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_1c3b4c01e4d064ff_base (BG.toFFIType x0))

{-| __C declaration:__ @b_quux@

    __defined at:__ @edge-cases\/void_types.h 49:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_quux ::
     PtrConst.PtrConst B
  -> IO (PtrConst.PtrConst B)
b_quux = hs_bindgen_1c3b4c01e4d064ff

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_c_foo@
foreign import ccall safe "hs_bindgen_c1c18c7fe05ea9a6" hs_bindgen_c1c18c7fe05ea9a6_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_c_foo@
hs_bindgen_c1c18c7fe05ea9a6 ::
     BG.Ptr C
  -> IO C
hs_bindgen_c1c18c7fe05ea9a6 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_c1c18c7fe05ea9a6_base (BG.toFFIType x0))

{-| __C declaration:__ @c_foo@

    __defined at:__ @edge-cases\/void_types.h 57:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_foo ::
     BG.Ptr C
  -> IO C
c_foo = hs_bindgen_c1c18c7fe05ea9a6

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_c_bar@
foreign import ccall safe "hs_bindgen_48051803df673e3b" hs_bindgen_48051803df673e3b_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_c_bar@
hs_bindgen_48051803df673e3b ::
     BG.Ptr C
  -> IO (BG.Ptr C)
hs_bindgen_48051803df673e3b =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_48051803df673e3b_base (BG.toFFIType x0))

{-| __C declaration:__ @c_bar@

    __defined at:__ @edge-cases\/void_types.h 58:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_bar ::
     BG.Ptr C
  -> IO (BG.Ptr C)
c_bar = hs_bindgen_48051803df673e3b

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_c_baz@
foreign import ccall safe "hs_bindgen_2fff079210c1b140" hs_bindgen_2fff079210c1b140_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_c_baz@
hs_bindgen_2fff079210c1b140 ::
     PtrConst.PtrConst C
  -> IO C
hs_bindgen_2fff079210c1b140 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_2fff079210c1b140_base (BG.toFFIType x0))

{-| __C declaration:__ @c_baz@

    __defined at:__ @edge-cases\/void_types.h 59:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_baz ::
     PtrConst.PtrConst C
  -> IO C
c_baz = hs_bindgen_2fff079210c1b140

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_c_quux@
foreign import ccall safe "hs_bindgen_5f774874803e5353" hs_bindgen_5f774874803e5353_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_c_quux@
hs_bindgen_5f774874803e5353 ::
     PtrConst.PtrConst C
  -> IO (PtrConst.PtrConst C)
hs_bindgen_5f774874803e5353 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_5f774874803e5353_base (BG.toFFIType x0))

{-| __C declaration:__ @c_quux@

    __defined at:__ @edge-cases\/void_types.h 60:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_quux ::
     PtrConst.PtrConst C
  -> IO (PtrConst.PtrConst C)
c_quux = hs_bindgen_5f774874803e5353

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_d_foo@
foreign import ccall safe "hs_bindgen_52de88c89854736d" hs_bindgen_52de88c89854736d_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_d_foo@
hs_bindgen_52de88c89854736d ::
     PtrConst.PtrConst D
  -> IO D
hs_bindgen_52de88c89854736d =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_52de88c89854736d_base (BG.toFFIType x0))

{-| __C declaration:__ @d_foo@

    __defined at:__ @edge-cases\/void_types.h 68:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_foo ::
     PtrConst.PtrConst D
  -> IO D
d_foo = hs_bindgen_52de88c89854736d

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_d_bar@
foreign import ccall safe "hs_bindgen_3043990f12a4a1d3" hs_bindgen_3043990f12a4a1d3_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_d_bar@
hs_bindgen_3043990f12a4a1d3 ::
     PtrConst.PtrConst D
  -> IO (PtrConst.PtrConst D)
hs_bindgen_3043990f12a4a1d3 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_3043990f12a4a1d3_base (BG.toFFIType x0))

{-| __C declaration:__ @d_bar@

    __defined at:__ @edge-cases\/void_types.h 69:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_bar ::
     PtrConst.PtrConst D
  -> IO (PtrConst.PtrConst D)
d_bar = hs_bindgen_3043990f12a4a1d3

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_d_baz@
foreign import ccall safe "hs_bindgen_1c70bda8ab8ce413" hs_bindgen_1c70bda8ab8ce413_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_d_baz@
hs_bindgen_1c70bda8ab8ce413 ::
     PtrConst.PtrConst D
  -> IO D
hs_bindgen_1c70bda8ab8ce413 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_1c70bda8ab8ce413_base (BG.toFFIType x0))

{-| __C declaration:__ @d_baz@

    __defined at:__ @edge-cases\/void_types.h 70:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_baz ::
     PtrConst.PtrConst D
  -> IO D
d_baz = hs_bindgen_1c70bda8ab8ce413

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_d_quux@
foreign import ccall safe "hs_bindgen_835eba251c84cf66" hs_bindgen_835eba251c84cf66_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_d_quux@
hs_bindgen_835eba251c84cf66 ::
     PtrConst.PtrConst D
  -> IO (PtrConst.PtrConst D)
hs_bindgen_835eba251c84cf66 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_835eba251c84cf66_base (BG.toFFIType x0))

{-| __C declaration:__ @d_quux@

    __defined at:__ @edge-cases\/void_types.h 71:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_quux ::
     PtrConst.PtrConst D
  -> IO (PtrConst.PtrConst D)
d_quux = hs_bindgen_835eba251c84cf66

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_e_foo@
foreign import ccall safe "hs_bindgen_94c3575655efacf8" hs_bindgen_94c3575655efacf8_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_e_foo@
hs_bindgen_94c3575655efacf8 ::
     PtrConst.PtrConst E
  -> IO E
hs_bindgen_94c3575655efacf8 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_94c3575655efacf8_base (BG.toFFIType x0))

{-| __C declaration:__ @e_foo@

    __defined at:__ @edge-cases\/void_types.h 79:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_foo ::
     PtrConst.PtrConst E
  -> IO E
e_foo = hs_bindgen_94c3575655efacf8

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_e_bar@
foreign import ccall safe "hs_bindgen_d805285e935ca17d" hs_bindgen_d805285e935ca17d_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_e_bar@
hs_bindgen_d805285e935ca17d ::
     PtrConst.PtrConst E
  -> IO (PtrConst.PtrConst E)
hs_bindgen_d805285e935ca17d =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_d805285e935ca17d_base (BG.toFFIType x0))

{-| __C declaration:__ @e_bar@

    __defined at:__ @edge-cases\/void_types.h 80:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_bar ::
     PtrConst.PtrConst E
  -> IO (PtrConst.PtrConst E)
e_bar = hs_bindgen_d805285e935ca17d

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_e_baz@
foreign import ccall safe "hs_bindgen_c2283918c61beab5" hs_bindgen_c2283918c61beab5_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_e_baz@
hs_bindgen_c2283918c61beab5 ::
     PtrConst.PtrConst E
  -> IO E
hs_bindgen_c2283918c61beab5 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_c2283918c61beab5_base (BG.toFFIType x0))

{-| __C declaration:__ @e_baz@

    __defined at:__ @edge-cases\/void_types.h 81:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_baz ::
     PtrConst.PtrConst E
  -> IO E
e_baz = hs_bindgen_c2283918c61beab5

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_e_quux@
foreign import ccall safe "hs_bindgen_ec21918bcf44903b" hs_bindgen_ec21918bcf44903b_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_e_quux@
hs_bindgen_ec21918bcf44903b ::
     PtrConst.PtrConst E
  -> IO (PtrConst.PtrConst E)
hs_bindgen_ec21918bcf44903b =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_ec21918bcf44903b_base (BG.toFFIType x0))

{-| __C declaration:__ @e_quux@

    __defined at:__ @edge-cases\/void_types.h 82:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_quux ::
     PtrConst.PtrConst E
  -> IO (PtrConst.PtrConst E)
e_quux = hs_bindgen_ec21918bcf44903b

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_f_foo@
foreign import ccall safe "hs_bindgen_22d03ce14e3f4ac3" hs_bindgen_22d03ce14e3f4ac3_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_f_foo@
hs_bindgen_22d03ce14e3f4ac3 ::
     PtrConst.PtrConst F
  -> IO F
hs_bindgen_22d03ce14e3f4ac3 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_22d03ce14e3f4ac3_base (BG.toFFIType x0))

{-| __C declaration:__ @f_foo@

    __defined at:__ @edge-cases\/void_types.h 90:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_foo ::
     PtrConst.PtrConst F
  -> IO F
f_foo = hs_bindgen_22d03ce14e3f4ac3

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_f_bar@
foreign import ccall safe "hs_bindgen_201a0320314311da" hs_bindgen_201a0320314311da_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_f_bar@
hs_bindgen_201a0320314311da ::
     PtrConst.PtrConst F
  -> IO (PtrConst.PtrConst F)
hs_bindgen_201a0320314311da =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_201a0320314311da_base (BG.toFFIType x0))

{-| __C declaration:__ @f_bar@

    __defined at:__ @edge-cases\/void_types.h 91:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_bar ::
     PtrConst.PtrConst F
  -> IO (PtrConst.PtrConst F)
f_bar = hs_bindgen_201a0320314311da

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_f_baz@
foreign import ccall safe "hs_bindgen_93aa293d1e924233" hs_bindgen_93aa293d1e924233_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_f_baz@
hs_bindgen_93aa293d1e924233 ::
     PtrConst.PtrConst F
  -> IO F
hs_bindgen_93aa293d1e924233 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_93aa293d1e924233_base (BG.toFFIType x0))

{-| __C declaration:__ @f_baz@

    __defined at:__ @edge-cases\/void_types.h 92:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_baz ::
     PtrConst.PtrConst F
  -> IO F
f_baz = hs_bindgen_93aa293d1e924233

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_f_quux@
foreign import ccall safe "hs_bindgen_59383279a6948a53" hs_bindgen_59383279a6948a53_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_f_quux@
hs_bindgen_59383279a6948a53 ::
     PtrConst.PtrConst F
  -> IO (PtrConst.PtrConst F)
hs_bindgen_59383279a6948a53 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_59383279a6948a53_base (BG.toFFIType x0))

{-| __C declaration:__ @f_quux@

    __defined at:__ @edge-cases\/void_types.h 93:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_quux ::
     PtrConst.PtrConst F
  -> IO (PtrConst.PtrConst F)
f_quux = hs_bindgen_59383279a6948a53

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_g_foo@
foreign import ccall safe "hs_bindgen_22ad6d82f6426fae" hs_bindgen_22ad6d82f6426fae_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_g_foo@
hs_bindgen_22ad6d82f6426fae ::
     BG.Ptr ()
  -> IO ()
hs_bindgen_22ad6d82f6426fae =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_22ad6d82f6426fae_base (BG.toFFIType x0))

{-| __C declaration:__ @g_foo@

    __defined at:__ @edge-cases\/void_types.h 101:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_foo ::
     BG.Ptr ()
  -> IO ()
g_foo = hs_bindgen_22ad6d82f6426fae

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_g_bar@
foreign import ccall safe "hs_bindgen_1afdcd778da38f76" hs_bindgen_1afdcd778da38f76_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_g_bar@
hs_bindgen_1afdcd778da38f76 ::
     BG.Ptr ()
  -> IO (BG.Ptr ())
hs_bindgen_1afdcd778da38f76 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_1afdcd778da38f76_base (BG.toFFIType x0))

{-| __C declaration:__ @g_bar@

    __defined at:__ @edge-cases\/void_types.h 102:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_bar ::
     BG.Ptr ()
  -> IO (BG.Ptr ())
g_bar = hs_bindgen_1afdcd778da38f76

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_g_baz@
foreign import ccall safe "hs_bindgen_86d7b6d5f170ab3e" hs_bindgen_86d7b6d5f170ab3e_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_g_baz@
hs_bindgen_86d7b6d5f170ab3e ::
     PtrConst.PtrConst ()
  -> IO ()
hs_bindgen_86d7b6d5f170ab3e =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_86d7b6d5f170ab3e_base (BG.toFFIType x0))

{-| __C declaration:__ @g_baz@

    __defined at:__ @edge-cases\/void_types.h 103:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_baz ::
     PtrConst.PtrConst ()
  -> IO ()
g_baz = hs_bindgen_86d7b6d5f170ab3e

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_g_quux@
foreign import ccall safe "hs_bindgen_ba77806d7ee335d5" hs_bindgen_ba77806d7ee335d5_base ::
     BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_Safe_g_quux@
hs_bindgen_ba77806d7ee335d5 ::
     PtrConst.PtrConst ()
  -> IO (PtrConst.PtrConst ())
hs_bindgen_ba77806d7ee335d5 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_ba77806d7ee335d5_base (BG.toFFIType x0))

{-| __C declaration:__ @g_quux@

    __defined at:__ @edge-cases\/void_types.h 104:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_quux ::
     PtrConst.PtrConst ()
  -> IO (PtrConst.PtrConst ())
g_quux = hs_bindgen_ba77806d7ee335d5
