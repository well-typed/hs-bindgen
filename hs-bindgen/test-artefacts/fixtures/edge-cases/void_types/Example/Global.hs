{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Global
    ( Example.Global.shme
    , Example.Global.wibble
    , Example.Global.a_shme
    , Example.Global.a_wibble
    , Example.Global.b_shme
    , Example.Global.b_wibble
    , Example.Global.c_shme
    , Example.Global.c_wibble
    , Example.Global.d_shme
    , Example.Global.d_wibble
    , Example.Global.e_shme
    , Example.Global.e_wibble
    , Example.Global.f_shme
    , Example.Global.f_wibble
    , Example.Global.g_shme
    , Example.Global.g_wibble
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/void_types.h>"
  , "/* test_edgecasesvoid_types_Example_get_shme */"
  , "__attribute__ ((const))"
  , "void **hs_bindgen_c2549a679ff50c6f (void)"
  , "{"
  , "  return &shme;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_wibble */"
  , "__attribute__ ((const))"
  , "void const **hs_bindgen_08667edb9a6d1294 (void)"
  , "{"
  , "  return &wibble;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_a_shme */"
  , "__attribute__ ((const))"
  , "A **hs_bindgen_34d3d73504afb14b (void)"
  , "{"
  , "  return &a_shme;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_a_wibble */"
  , "__attribute__ ((const))"
  , "A const **hs_bindgen_0103e181b6a2c231 (void)"
  , "{"
  , "  return &a_wibble;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_b_shme */"
  , "__attribute__ ((const))"
  , "B **hs_bindgen_c7f691c441eb4d63 (void)"
  , "{"
  , "  return &b_shme;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_b_wibble */"
  , "__attribute__ ((const))"
  , "B const **hs_bindgen_d91c91e00c3aabaf (void)"
  , "{"
  , "  return &b_wibble;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_c_shme */"
  , "__attribute__ ((const))"
  , "C **hs_bindgen_7d4a93fbbd9001ec (void)"
  , "{"
  , "  return &c_shme;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_c_wibble */"
  , "__attribute__ ((const))"
  , "C const **hs_bindgen_50741615311c30e7 (void)"
  , "{"
  , "  return &c_wibble;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_d_shme */"
  , "__attribute__ ((const))"
  , "D **hs_bindgen_1fc9a8d7dc799a5f (void)"
  , "{"
  , "  return &d_shme;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_d_wibble */"
  , "__attribute__ ((const))"
  , "D const **hs_bindgen_695100a424b7a6f0 (void)"
  , "{"
  , "  return &d_wibble;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_e_shme */"
  , "__attribute__ ((const))"
  , "E **hs_bindgen_4a4516a89c64f170 (void)"
  , "{"
  , "  return &e_shme;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_e_wibble */"
  , "__attribute__ ((const))"
  , "E const **hs_bindgen_122d127ae381bdbc (void)"
  , "{"
  , "  return &e_wibble;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_f_shme */"
  , "__attribute__ ((const))"
  , "F **hs_bindgen_a3bc307fdca8b7cc (void)"
  , "{"
  , "  return &f_shme;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_f_wibble */"
  , "__attribute__ ((const))"
  , "F const **hs_bindgen_548f74b237ea82e1 (void)"
  , "{"
  , "  return &f_wibble;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_g_shme */"
  , "__attribute__ ((const))"
  , "void **hs_bindgen_ef69d5d28763f2cf (void)"
  , "{"
  , "  return &g_shme;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_g_wibble */"
  , "__attribute__ ((const))"
  , "void const **hs_bindgen_04afc51f9efadd4c (void)"
  , "{"
  , "  return &g_wibble;"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_Example_get_shme@
foreign import ccall unsafe "hs_bindgen_c2549a679ff50c6f" hs_bindgen_c2549a679ff50c6f_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_shme@
hs_bindgen_c2549a679ff50c6f :: IO (BG.Ptr (BG.Ptr BG.Void))
hs_bindgen_c2549a679ff50c6f =
  fmap BG.fromFFIType hs_bindgen_c2549a679ff50c6f_base

{-# NOINLINE shme #-}
{-| __C declaration:__ @shme@

    __defined at:__ @edge-cases\/void_types.h 29:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
shme :: BG.Ptr (BG.Ptr BG.Void)
shme = BG.unsafePerformIO hs_bindgen_c2549a679ff50c6f

-- __unique:__ @test_edgecasesvoid_types_Example_get_wibble@
foreign import ccall unsafe "hs_bindgen_08667edb9a6d1294" hs_bindgen_08667edb9a6d1294_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_wibble@
hs_bindgen_08667edb9a6d1294 :: IO (BG.Ptr (PtrConst.PtrConst BG.Void))
hs_bindgen_08667edb9a6d1294 =
  fmap BG.fromFFIType hs_bindgen_08667edb9a6d1294_base

{-# NOINLINE wibble #-}
{-| __C declaration:__ @wibble@

    __defined at:__ @edge-cases\/void_types.h 31:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
wibble :: BG.Ptr (PtrConst.PtrConst BG.Void)
wibble =
  BG.unsafePerformIO hs_bindgen_08667edb9a6d1294

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_shme@
foreign import ccall unsafe "hs_bindgen_34d3d73504afb14b" hs_bindgen_34d3d73504afb14b_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_shme@
hs_bindgen_34d3d73504afb14b :: IO (BG.Ptr (BG.Ptr A))
hs_bindgen_34d3d73504afb14b =
  fmap BG.fromFFIType hs_bindgen_34d3d73504afb14b_base

{-# NOINLINE a_shme #-}
{-| __C declaration:__ @a_shme@

    __defined at:__ @edge-cases\/void_types.h 40:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_shme :: BG.Ptr (BG.Ptr A)
a_shme =
  BG.unsafePerformIO hs_bindgen_34d3d73504afb14b

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_wibble@
foreign import ccall unsafe "hs_bindgen_0103e181b6a2c231" hs_bindgen_0103e181b6a2c231_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_wibble@
hs_bindgen_0103e181b6a2c231 :: IO (BG.Ptr (PtrConst.PtrConst A))
hs_bindgen_0103e181b6a2c231 =
  fmap BG.fromFFIType hs_bindgen_0103e181b6a2c231_base

{-# NOINLINE a_wibble #-}
{-| __C declaration:__ @a_wibble@

    __defined at:__ @edge-cases\/void_types.h 42:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_wibble :: BG.Ptr (PtrConst.PtrConst A)
a_wibble =
  BG.unsafePerformIO hs_bindgen_0103e181b6a2c231

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_shme@
foreign import ccall unsafe "hs_bindgen_c7f691c441eb4d63" hs_bindgen_c7f691c441eb4d63_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_shme@
hs_bindgen_c7f691c441eb4d63 :: IO (BG.Ptr (PtrConst.PtrConst B))
hs_bindgen_c7f691c441eb4d63 =
  fmap BG.fromFFIType hs_bindgen_c7f691c441eb4d63_base

{-# NOINLINE b_shme #-}
{-| __C declaration:__ @b_shme@

    __defined at:__ @edge-cases\/void_types.h 51:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_shme :: BG.Ptr (PtrConst.PtrConst B)
b_shme =
  BG.unsafePerformIO hs_bindgen_c7f691c441eb4d63

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_wibble@
foreign import ccall unsafe "hs_bindgen_d91c91e00c3aabaf" hs_bindgen_d91c91e00c3aabaf_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_wibble@
hs_bindgen_d91c91e00c3aabaf :: IO (BG.Ptr (PtrConst.PtrConst B))
hs_bindgen_d91c91e00c3aabaf =
  fmap BG.fromFFIType hs_bindgen_d91c91e00c3aabaf_base

{-# NOINLINE b_wibble #-}
{-| __C declaration:__ @b_wibble@

    __defined at:__ @edge-cases\/void_types.h 53:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_wibble :: BG.Ptr (PtrConst.PtrConst B)
b_wibble =
  BG.unsafePerformIO hs_bindgen_d91c91e00c3aabaf

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_shme@
foreign import ccall unsafe "hs_bindgen_7d4a93fbbd9001ec" hs_bindgen_7d4a93fbbd9001ec_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_shme@
hs_bindgen_7d4a93fbbd9001ec :: IO (BG.Ptr (BG.Ptr C))
hs_bindgen_7d4a93fbbd9001ec =
  fmap BG.fromFFIType hs_bindgen_7d4a93fbbd9001ec_base

{-# NOINLINE c_shme #-}
{-| __C declaration:__ @c_shme@

    __defined at:__ @edge-cases\/void_types.h 62:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_shme :: BG.Ptr (BG.Ptr C)
c_shme =
  BG.unsafePerformIO hs_bindgen_7d4a93fbbd9001ec

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_wibble@
foreign import ccall unsafe "hs_bindgen_50741615311c30e7" hs_bindgen_50741615311c30e7_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_wibble@
hs_bindgen_50741615311c30e7 :: IO (BG.Ptr (PtrConst.PtrConst C))
hs_bindgen_50741615311c30e7 =
  fmap BG.fromFFIType hs_bindgen_50741615311c30e7_base

{-# NOINLINE c_wibble #-}
{-| __C declaration:__ @c_wibble@

    __defined at:__ @edge-cases\/void_types.h 64:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_wibble :: BG.Ptr (PtrConst.PtrConst C)
c_wibble =
  BG.unsafePerformIO hs_bindgen_50741615311c30e7

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_shme@
foreign import ccall unsafe "hs_bindgen_1fc9a8d7dc799a5f" hs_bindgen_1fc9a8d7dc799a5f_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_shme@
hs_bindgen_1fc9a8d7dc799a5f :: IO (BG.Ptr (PtrConst.PtrConst D))
hs_bindgen_1fc9a8d7dc799a5f =
  fmap BG.fromFFIType hs_bindgen_1fc9a8d7dc799a5f_base

{-# NOINLINE d_shme #-}
{-| __C declaration:__ @d_shme@

    __defined at:__ @edge-cases\/void_types.h 73:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_shme :: BG.Ptr (PtrConst.PtrConst D)
d_shme =
  BG.unsafePerformIO hs_bindgen_1fc9a8d7dc799a5f

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_wibble@
foreign import ccall unsafe "hs_bindgen_695100a424b7a6f0" hs_bindgen_695100a424b7a6f0_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_wibble@
hs_bindgen_695100a424b7a6f0 :: IO (BG.Ptr (PtrConst.PtrConst D))
hs_bindgen_695100a424b7a6f0 =
  fmap BG.fromFFIType hs_bindgen_695100a424b7a6f0_base

{-# NOINLINE d_wibble #-}
{-| __C declaration:__ @d_wibble@

    __defined at:__ @edge-cases\/void_types.h 75:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_wibble :: BG.Ptr (PtrConst.PtrConst D)
d_wibble =
  BG.unsafePerformIO hs_bindgen_695100a424b7a6f0

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_shme@
foreign import ccall unsafe "hs_bindgen_4a4516a89c64f170" hs_bindgen_4a4516a89c64f170_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_shme@
hs_bindgen_4a4516a89c64f170 :: IO (BG.Ptr (PtrConst.PtrConst E))
hs_bindgen_4a4516a89c64f170 =
  fmap BG.fromFFIType hs_bindgen_4a4516a89c64f170_base

{-# NOINLINE e_shme #-}
{-| __C declaration:__ @e_shme@

    __defined at:__ @edge-cases\/void_types.h 84:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_shme :: BG.Ptr (PtrConst.PtrConst E)
e_shme =
  BG.unsafePerformIO hs_bindgen_4a4516a89c64f170

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_wibble@
foreign import ccall unsafe "hs_bindgen_122d127ae381bdbc" hs_bindgen_122d127ae381bdbc_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_wibble@
hs_bindgen_122d127ae381bdbc :: IO (BG.Ptr (PtrConst.PtrConst E))
hs_bindgen_122d127ae381bdbc =
  fmap BG.fromFFIType hs_bindgen_122d127ae381bdbc_base

{-# NOINLINE e_wibble #-}
{-| __C declaration:__ @e_wibble@

    __defined at:__ @edge-cases\/void_types.h 86:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_wibble :: BG.Ptr (PtrConst.PtrConst E)
e_wibble =
  BG.unsafePerformIO hs_bindgen_122d127ae381bdbc

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_shme@
foreign import ccall unsafe "hs_bindgen_a3bc307fdca8b7cc" hs_bindgen_a3bc307fdca8b7cc_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_shme@
hs_bindgen_a3bc307fdca8b7cc :: IO (BG.Ptr (PtrConst.PtrConst F))
hs_bindgen_a3bc307fdca8b7cc =
  fmap BG.fromFFIType hs_bindgen_a3bc307fdca8b7cc_base

{-# NOINLINE f_shme #-}
{-| __C declaration:__ @f_shme@

    __defined at:__ @edge-cases\/void_types.h 95:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_shme :: BG.Ptr (PtrConst.PtrConst F)
f_shme =
  BG.unsafePerformIO hs_bindgen_a3bc307fdca8b7cc

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_wibble@
foreign import ccall unsafe "hs_bindgen_548f74b237ea82e1" hs_bindgen_548f74b237ea82e1_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_wibble@
hs_bindgen_548f74b237ea82e1 :: IO (BG.Ptr (PtrConst.PtrConst F))
hs_bindgen_548f74b237ea82e1 =
  fmap BG.fromFFIType hs_bindgen_548f74b237ea82e1_base

{-# NOINLINE f_wibble #-}
{-| __C declaration:__ @f_wibble@

    __defined at:__ @edge-cases\/void_types.h 97:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_wibble :: BG.Ptr (PtrConst.PtrConst F)
f_wibble =
  BG.unsafePerformIO hs_bindgen_548f74b237ea82e1

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_shme@
foreign import ccall unsafe "hs_bindgen_ef69d5d28763f2cf" hs_bindgen_ef69d5d28763f2cf_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_shme@
hs_bindgen_ef69d5d28763f2cf :: IO (BG.Ptr (BG.Ptr BG.Void))
hs_bindgen_ef69d5d28763f2cf =
  fmap BG.fromFFIType hs_bindgen_ef69d5d28763f2cf_base

{-# NOINLINE g_shme #-}
{-| __C declaration:__ @g_shme@

    __defined at:__ @edge-cases\/void_types.h 106:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_shme :: BG.Ptr (BG.Ptr BG.Void)
g_shme =
  BG.unsafePerformIO hs_bindgen_ef69d5d28763f2cf

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_wibble@
foreign import ccall unsafe "hs_bindgen_04afc51f9efadd4c" hs_bindgen_04afc51f9efadd4c_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_wibble@
hs_bindgen_04afc51f9efadd4c :: IO (BG.Ptr (PtrConst.PtrConst BG.Void))
hs_bindgen_04afc51f9efadd4c =
  fmap BG.fromFFIType hs_bindgen_04afc51f9efadd4c_base

{-# NOINLINE g_wibble #-}
{-| __C declaration:__ @g_wibble@

    __defined at:__ @edge-cases\/void_types.h 108:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_wibble :: BG.Ptr (PtrConst.PtrConst BG.Void)
g_wibble =
  BG.unsafePerformIO hs_bindgen_04afc51f9efadd4c
