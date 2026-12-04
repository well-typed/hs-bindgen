{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.quux1
    , Example.Safe.quux2
    , Example.Safe.wam1
    , Example.Safe.wam2
    , Example.Safe.struct_typedef1
    , Example.Safe.struct_typedef2
    , Example.Safe.struct_typedef3
    , Example.Safe.struct_name1
    , Example.Safe.struct_name2
    , Example.Safe.struct_name3
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <macros/macro_in_fundecl_vs_typedef.h>"
  , "char hs_bindgen_02e0e3b28d470fd4 ("
  , "  char arg1,"
  , "  TC arg2"
  , ")"
  , "{"
  , "  return (quux1)(arg1, arg2);"
  , "}"
  , "TC hs_bindgen_bb79188c8775e2e4 ("
  , "  char arg1,"
  , "  char arg2"
  , ")"
  , "{"
  , "  return (quux2)(arg1, arg2);"
  , "}"
  , "char *hs_bindgen_a398fb73645271c5 ("
  , "  float arg1,"
  , "  TC *arg2"
  , ")"
  , "{"
  , "  return (wam1)(arg1, arg2);"
  , "}"
  , "TC *hs_bindgen_ad904da072e0711e ("
  , "  float arg1,"
  , "  char *arg2"
  , ")"
  , "{"
  , "  return (wam2)(arg1, arg2);"
  , "}"
  , "void hs_bindgen_88e976dc10571000 ("
  , "  struct2 *arg1,"
  , "  char arg2"
  , ")"
  , "{"
  , "  (struct_typedef1)(arg1, arg2);"
  , "}"
  , "void hs_bindgen_edb3806d45d7605b ("
  , "  struct3_t *arg1,"
  , "  char arg2"
  , ")"
  , "{"
  , "  (struct_typedef2)(arg1, arg2);"
  , "}"
  , "void hs_bindgen_7c7f3ab0dd790fe8 ("
  , "  struct4 *arg1,"
  , "  char arg2"
  , ")"
  , "{"
  , "  (struct_typedef3)(arg1, arg2);"
  , "}"
  , "void hs_bindgen_2cfbb4f5834d4bcb ("
  , "  struct struct1 *arg1,"
  , "  char arg2"
  , ")"
  , "{"
  , "  (struct_name1)(arg1, arg2);"
  , "}"
  , "void hs_bindgen_c8b765fa70f95167 ("
  , "  struct struct3 *arg1,"
  , "  char arg2"
  , ")"
  , "{"
  , "  (struct_name2)(arg1, arg2);"
  , "}"
  , "void hs_bindgen_0ff3632971f092bb ("
  , "  struct struct4 *arg1,"
  , "  char arg2"
  , ")"
  , "{"
  , "  (struct_name3)(arg1, arg2);"
  , "}"
  ]))

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_quux1@
foreign import ccall safe "hs_bindgen_02e0e3b28d470fd4" hs_bindgen_02e0e3b28d470fd4_base ::
     BG.CChar
  -> BG.CChar
  -> IO BG.CChar

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_quux1@
hs_bindgen_02e0e3b28d470fd4 ::
     BG.CChar
  -> TC
  -> IO BG.CChar
hs_bindgen_02e0e3b28d470fd4 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_02e0e3b28d470fd4_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @quux1@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 8:6@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
quux1 ::
     BG.CChar
     -- ^ __C declaration:__ @x@
  -> TC
     -- ^ __C declaration:__ @y@
  -> IO BG.CChar
quux1 = hs_bindgen_02e0e3b28d470fd4

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_quux2@
foreign import ccall safe "hs_bindgen_bb79188c8775e2e4" hs_bindgen_bb79188c8775e2e4_base ::
     BG.CChar
  -> BG.CChar
  -> IO BG.CChar

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_quux2@
hs_bindgen_bb79188c8775e2e4 ::
     BG.CChar
  -> BG.CChar
  -> IO TC
hs_bindgen_bb79188c8775e2e4 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_bb79188c8775e2e4_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @quux2@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 9:4@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
quux2 ::
     BG.CChar
     -- ^ __C declaration:__ @x@
  -> BG.CChar
     -- ^ __C declaration:__ @y@
  -> IO TC
quux2 = hs_bindgen_bb79188c8775e2e4

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_wam1@
foreign import ccall safe "hs_bindgen_a398fb73645271c5" hs_bindgen_a398fb73645271c5_base ::
     BG.CFloat
  -> BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_wam1@
hs_bindgen_a398fb73645271c5 ::
     BG.CFloat
  -> BG.Ptr TC
  -> IO (BG.Ptr BG.CChar)
hs_bindgen_a398fb73645271c5 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_a398fb73645271c5_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @wam1@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 10:5@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
wam1 ::
     BG.CFloat
     -- ^ __C declaration:__ @x@
  -> BG.Ptr TC
     -- ^ __C declaration:__ @y@
  -> IO (BG.Ptr BG.CChar)
wam1 = hs_bindgen_a398fb73645271c5

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_wam2@
foreign import ccall safe "hs_bindgen_ad904da072e0711e" hs_bindgen_ad904da072e0711e_base ::
     BG.CFloat
  -> BG.Ptr BG.Void
  -> IO (BG.Ptr BG.Void)

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_wam2@
hs_bindgen_ad904da072e0711e ::
     BG.CFloat
  -> BG.Ptr BG.CChar
  -> IO (BG.Ptr TC)
hs_bindgen_ad904da072e0711e =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_ad904da072e0711e_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @wam2@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 11:5@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
wam2 ::
     BG.CFloat
     -- ^ __C declaration:__ @x@
  -> BG.Ptr BG.CChar
     -- ^ __C declaration:__ @y@
  -> IO (BG.Ptr TC)
wam2 = hs_bindgen_ad904da072e0711e

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_typedef1@
foreign import ccall safe "hs_bindgen_88e976dc10571000" hs_bindgen_88e976dc10571000_base ::
     BG.Ptr BG.Void
  -> BG.CChar
  -> IO ()

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_typedef1@
hs_bindgen_88e976dc10571000 ::
     BG.Ptr Struct2
  -> BG.CChar
  -> IO ()
hs_bindgen_88e976dc10571000 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_88e976dc10571000_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @struct_typedef1@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 23:6@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
struct_typedef1 ::
     BG.Ptr Struct2
     -- ^ __C declaration:__ @s@
  -> BG.CChar
     -- ^ __C declaration:__ @x@
  -> IO ()
struct_typedef1 = hs_bindgen_88e976dc10571000

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_typedef2@
foreign import ccall safe "hs_bindgen_edb3806d45d7605b" hs_bindgen_edb3806d45d7605b_base ::
     BG.Ptr BG.Void
  -> BG.CChar
  -> IO ()

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_typedef2@
hs_bindgen_edb3806d45d7605b ::
     BG.Ptr Struct3_t
  -> BG.CChar
  -> IO ()
hs_bindgen_edb3806d45d7605b =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_edb3806d45d7605b_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @struct_typedef2@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 24:6@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
struct_typedef2 ::
     BG.Ptr Struct3_t
     -- ^ __C declaration:__ @s@
  -> BG.CChar
     -- ^ __C declaration:__ @x@
  -> IO ()
struct_typedef2 = hs_bindgen_edb3806d45d7605b

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_typedef3@
foreign import ccall safe "hs_bindgen_7c7f3ab0dd790fe8" hs_bindgen_7c7f3ab0dd790fe8_base ::
     BG.Ptr BG.Void
  -> BG.CChar
  -> IO ()

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_typedef3@
hs_bindgen_7c7f3ab0dd790fe8 ::
     BG.Ptr Struct4
  -> BG.CChar
  -> IO ()
hs_bindgen_7c7f3ab0dd790fe8 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_7c7f3ab0dd790fe8_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @struct_typedef3@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 25:6@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
struct_typedef3 ::
     BG.Ptr Struct4
     -- ^ __C declaration:__ @s@
  -> BG.CChar
     -- ^ __C declaration:__ @x@
  -> IO ()
struct_typedef3 = hs_bindgen_7c7f3ab0dd790fe8

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_name1@
foreign import ccall safe "hs_bindgen_2cfbb4f5834d4bcb" hs_bindgen_2cfbb4f5834d4bcb_base ::
     BG.Ptr BG.Void
  -> BG.CChar
  -> IO ()

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_name1@
hs_bindgen_2cfbb4f5834d4bcb ::
     BG.Ptr Struct1
  -> BG.CChar
  -> IO ()
hs_bindgen_2cfbb4f5834d4bcb =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_2cfbb4f5834d4bcb_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @struct_name1@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 27:6@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
struct_name1 ::
     BG.Ptr Struct1
     -- ^ __C declaration:__ @s@
  -> BG.CChar
     -- ^ __C declaration:__ @x@
  -> IO ()
struct_name1 = hs_bindgen_2cfbb4f5834d4bcb

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_name2@
foreign import ccall safe "hs_bindgen_c8b765fa70f95167" hs_bindgen_c8b765fa70f95167_base ::
     BG.Ptr BG.Void
  -> BG.CChar
  -> IO ()

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_name2@
hs_bindgen_c8b765fa70f95167 ::
     BG.Ptr Struct3
  -> BG.CChar
  -> IO ()
hs_bindgen_c8b765fa70f95167 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_c8b765fa70f95167_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @struct_name2@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 28:6@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
struct_name2 ::
     BG.Ptr Struct3
     -- ^ __C declaration:__ @s@
  -> BG.CChar
     -- ^ __C declaration:__ @x@
  -> IO ()
struct_name2 = hs_bindgen_c8b765fa70f95167

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_name3@
foreign import ccall safe "hs_bindgen_0ff3632971f092bb" hs_bindgen_0ff3632971f092bb_base ::
     BG.Ptr BG.Void
  -> BG.CChar
  -> IO ()

-- __unique:__ @test_macrosmacro_in_fundecl_vs_typ_Example_Safe_struct_name3@
hs_bindgen_0ff3632971f092bb ::
     BG.Ptr Struct4
  -> BG.CChar
  -> IO ()
hs_bindgen_0ff3632971f092bb =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_0ff3632971f092bb_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @struct_name3@

    __defined at:__ @macros\/macro_in_fundecl_vs_typedef.h 29:6@

    __exported by:__ @macros\/macro_in_fundecl_vs_typedef.h@
-}
struct_name3 ::
     BG.Ptr Struct4
     -- ^ __C declaration:__ @s@
  -> BG.CChar
     -- ^ __C declaration:__ @x@
  -> IO ()
struct_name3 = hs_bindgen_0ff3632971f092bb
