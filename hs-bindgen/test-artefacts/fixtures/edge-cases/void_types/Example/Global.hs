{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Global
    ( Example.Global.glob
    , Example.Global.cglob
    , Example.Global.a_glob
    , Example.Global.a_cglob
    , Example.Global.b_glob
    , Example.Global.b_cglob
    , Example.Global.c_glob
    , Example.Global.c_cglob
    , Example.Global.d_glob
    , Example.Global.d_cglob
    , Example.Global.e_glob
    , Example.Global.e_cglob
    , Example.Global.f_glob
    , Example.Global.f_cglob
    , Example.Global.g_glob
    , Example.Global.g_cglob
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/void_types.h>"
  , "/* test_edgecasesvoid_types_Example_get_glob */"
  , "__attribute__ ((const))"
  , "void **hs_bindgen_36f44b4ea8a95dee (void)"
  , "{"
  , "  return &glob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_cglob */"
  , "__attribute__ ((const))"
  , "void const **hs_bindgen_c96e23905cf0d4b0 (void)"
  , "{"
  , "  return &cglob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_a_glob */"
  , "__attribute__ ((const))"
  , "A **hs_bindgen_df33d4482b546832 (void)"
  , "{"
  , "  return &a_glob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_a_cglob */"
  , "__attribute__ ((const))"
  , "A const **hs_bindgen_ede22da41b03e3c9 (void)"
  , "{"
  , "  return &a_cglob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_b_glob */"
  , "__attribute__ ((const))"
  , "B **hs_bindgen_334775e74248d3ab (void)"
  , "{"
  , "  return &b_glob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_b_cglob */"
  , "__attribute__ ((const))"
  , "B const **hs_bindgen_c63cc9f96d240c47 (void)"
  , "{"
  , "  return &b_cglob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_c_glob */"
  , "__attribute__ ((const))"
  , "C **hs_bindgen_4a82a4ed712e2dea (void)"
  , "{"
  , "  return &c_glob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_c_cglob */"
  , "__attribute__ ((const))"
  , "C const **hs_bindgen_740f9d7634b63733 (void)"
  , "{"
  , "  return &c_cglob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_d_glob */"
  , "__attribute__ ((const))"
  , "D **hs_bindgen_ccbe1fb522b346bb (void)"
  , "{"
  , "  return &d_glob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_d_cglob */"
  , "__attribute__ ((const))"
  , "D const **hs_bindgen_46ea26fec84eb81a (void)"
  , "{"
  , "  return &d_cglob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_e_glob */"
  , "__attribute__ ((const))"
  , "E **hs_bindgen_42d84817fe58a3d8 (void)"
  , "{"
  , "  return &e_glob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_e_cglob */"
  , "__attribute__ ((const))"
  , "E const **hs_bindgen_3efdd5da1b6deede (void)"
  , "{"
  , "  return &e_cglob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_f_glob */"
  , "__attribute__ ((const))"
  , "F **hs_bindgen_9e116c34b766bbbb (void)"
  , "{"
  , "  return &f_glob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_f_cglob */"
  , "__attribute__ ((const))"
  , "F const **hs_bindgen_3813ec92fce5fa52 (void)"
  , "{"
  , "  return &f_cglob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_g_glob */"
  , "__attribute__ ((const))"
  , "void **hs_bindgen_9ce816c585f725f3 (void)"
  , "{"
  , "  return &g_glob;"
  , "}"
  , "/* test_edgecasesvoid_types_Example_get_g_cglob */"
  , "__attribute__ ((const))"
  , "void const **hs_bindgen_f704d6b042fd18b7 (void)"
  , "{"
  , "  return &g_cglob;"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_Example_get_glob@
foreign import ccall unsafe "hs_bindgen_36f44b4ea8a95dee" hs_bindgen_36f44b4ea8a95dee_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_glob@
hs_bindgen_36f44b4ea8a95dee :: IO (BG.Ptr (BG.Ptr BG.Void))
hs_bindgen_36f44b4ea8a95dee =
  fmap BG.fromFFIType hs_bindgen_36f44b4ea8a95dee_base

{-# NOINLINE glob #-}
{-| __C declaration:__ @glob@

    __defined at:__ @edge-cases\/void_types.h 26:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
glob :: BG.Ptr (BG.Ptr BG.Void)
glob = BG.unsafePerformIO hs_bindgen_36f44b4ea8a95dee

-- __unique:__ @test_edgecasesvoid_types_Example_get_cglob@
foreign import ccall unsafe "hs_bindgen_c96e23905cf0d4b0" hs_bindgen_c96e23905cf0d4b0_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_cglob@
hs_bindgen_c96e23905cf0d4b0 :: IO (BG.Ptr (PtrConst.PtrConst BG.Void))
hs_bindgen_c96e23905cf0d4b0 =
  fmap BG.fromFFIType hs_bindgen_c96e23905cf0d4b0_base

{-# NOINLINE cglob #-}
{-| __C declaration:__ @cglob@

    __defined at:__ @edge-cases\/void_types.h 27:21@

    __exported by:__ @edge-cases\/void_types.h@
-}
cglob :: BG.Ptr (PtrConst.PtrConst BG.Void)
cglob =
  BG.unsafePerformIO hs_bindgen_c96e23905cf0d4b0

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_glob@
foreign import ccall unsafe "hs_bindgen_df33d4482b546832" hs_bindgen_df33d4482b546832_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_glob@
hs_bindgen_df33d4482b546832 :: IO (BG.Ptr (BG.Ptr A))
hs_bindgen_df33d4482b546832 =
  fmap BG.fromFFIType hs_bindgen_df33d4482b546832_base

{-# NOINLINE a_glob #-}
{-| __C declaration:__ @a_glob@

    __defined at:__ @edge-cases\/void_types.h 35:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_glob :: BG.Ptr (BG.Ptr A)
a_glob =
  BG.unsafePerformIO hs_bindgen_df33d4482b546832

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_cglob@
foreign import ccall unsafe "hs_bindgen_ede22da41b03e3c9" hs_bindgen_ede22da41b03e3c9_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_a_cglob@
hs_bindgen_ede22da41b03e3c9 :: IO (BG.Ptr (PtrConst.PtrConst A))
hs_bindgen_ede22da41b03e3c9 =
  fmap BG.fromFFIType hs_bindgen_ede22da41b03e3c9_base

{-# NOINLINE a_cglob #-}
{-| __C declaration:__ @a_cglob@

    __defined at:__ @edge-cases\/void_types.h 36:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
a_cglob :: BG.Ptr (PtrConst.PtrConst A)
a_cglob =
  BG.unsafePerformIO hs_bindgen_ede22da41b03e3c9

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_glob@
foreign import ccall unsafe "hs_bindgen_334775e74248d3ab" hs_bindgen_334775e74248d3ab_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_glob@
hs_bindgen_334775e74248d3ab :: IO (BG.Ptr (PtrConst.PtrConst B))
hs_bindgen_334775e74248d3ab =
  fmap BG.fromFFIType hs_bindgen_334775e74248d3ab_base

{-# NOINLINE b_glob #-}
{-| __C declaration:__ @b_glob@

    __defined at:__ @edge-cases\/void_types.h 44:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_glob :: BG.Ptr (PtrConst.PtrConst B)
b_glob =
  BG.unsafePerformIO hs_bindgen_334775e74248d3ab

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_cglob@
foreign import ccall unsafe "hs_bindgen_c63cc9f96d240c47" hs_bindgen_c63cc9f96d240c47_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_b_cglob@
hs_bindgen_c63cc9f96d240c47 :: IO (BG.Ptr (PtrConst.PtrConst B))
hs_bindgen_c63cc9f96d240c47 =
  fmap BG.fromFFIType hs_bindgen_c63cc9f96d240c47_base

{-# NOINLINE b_cglob #-}
{-| __C declaration:__ @b_cglob@

    __defined at:__ @edge-cases\/void_types.h 45:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
b_cglob :: BG.Ptr (PtrConst.PtrConst B)
b_cglob =
  BG.unsafePerformIO hs_bindgen_c63cc9f96d240c47

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_glob@
foreign import ccall unsafe "hs_bindgen_4a82a4ed712e2dea" hs_bindgen_4a82a4ed712e2dea_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_glob@
hs_bindgen_4a82a4ed712e2dea :: IO (BG.Ptr (BG.Ptr C))
hs_bindgen_4a82a4ed712e2dea =
  fmap BG.fromFFIType hs_bindgen_4a82a4ed712e2dea_base

{-# NOINLINE c_glob #-}
{-| __C declaration:__ @c_glob@

    __defined at:__ @edge-cases\/void_types.h 53:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_glob :: BG.Ptr (BG.Ptr C)
c_glob =
  BG.unsafePerformIO hs_bindgen_4a82a4ed712e2dea

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_cglob@
foreign import ccall unsafe "hs_bindgen_740f9d7634b63733" hs_bindgen_740f9d7634b63733_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_c_cglob@
hs_bindgen_740f9d7634b63733 :: IO (BG.Ptr (PtrConst.PtrConst C))
hs_bindgen_740f9d7634b63733 =
  fmap BG.fromFFIType hs_bindgen_740f9d7634b63733_base

{-# NOINLINE c_cglob #-}
{-| __C declaration:__ @c_cglob@

    __defined at:__ @edge-cases\/void_types.h 54:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
c_cglob :: BG.Ptr (PtrConst.PtrConst C)
c_cglob =
  BG.unsafePerformIO hs_bindgen_740f9d7634b63733

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_glob@
foreign import ccall unsafe "hs_bindgen_ccbe1fb522b346bb" hs_bindgen_ccbe1fb522b346bb_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_glob@
hs_bindgen_ccbe1fb522b346bb :: IO (BG.Ptr (PtrConst.PtrConst D))
hs_bindgen_ccbe1fb522b346bb =
  fmap BG.fromFFIType hs_bindgen_ccbe1fb522b346bb_base

{-# NOINLINE d_glob #-}
{-| __C declaration:__ @d_glob@

    __defined at:__ @edge-cases\/void_types.h 62:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_glob :: BG.Ptr (PtrConst.PtrConst D)
d_glob =
  BG.unsafePerformIO hs_bindgen_ccbe1fb522b346bb

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_cglob@
foreign import ccall unsafe "hs_bindgen_46ea26fec84eb81a" hs_bindgen_46ea26fec84eb81a_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_d_cglob@
hs_bindgen_46ea26fec84eb81a :: IO (BG.Ptr (PtrConst.PtrConst D))
hs_bindgen_46ea26fec84eb81a =
  fmap BG.fromFFIType hs_bindgen_46ea26fec84eb81a_base

{-# NOINLINE d_cglob #-}
{-| __C declaration:__ @d_cglob@

    __defined at:__ @edge-cases\/void_types.h 63:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
d_cglob :: BG.Ptr (PtrConst.PtrConst D)
d_cglob =
  BG.unsafePerformIO hs_bindgen_46ea26fec84eb81a

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_glob@
foreign import ccall unsafe "hs_bindgen_42d84817fe58a3d8" hs_bindgen_42d84817fe58a3d8_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_glob@
hs_bindgen_42d84817fe58a3d8 :: IO (BG.Ptr (PtrConst.PtrConst E))
hs_bindgen_42d84817fe58a3d8 =
  fmap BG.fromFFIType hs_bindgen_42d84817fe58a3d8_base

{-# NOINLINE e_glob #-}
{-| __C declaration:__ @e_glob@

    __defined at:__ @edge-cases\/void_types.h 71:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_glob :: BG.Ptr (PtrConst.PtrConst E)
e_glob =
  BG.unsafePerformIO hs_bindgen_42d84817fe58a3d8

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_cglob@
foreign import ccall unsafe "hs_bindgen_3efdd5da1b6deede" hs_bindgen_3efdd5da1b6deede_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_e_cglob@
hs_bindgen_3efdd5da1b6deede :: IO (BG.Ptr (PtrConst.PtrConst E))
hs_bindgen_3efdd5da1b6deede =
  fmap BG.fromFFIType hs_bindgen_3efdd5da1b6deede_base

{-# NOINLINE e_cglob #-}
{-| __C declaration:__ @e_cglob@

    __defined at:__ @edge-cases\/void_types.h 72:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
e_cglob :: BG.Ptr (PtrConst.PtrConst E)
e_cglob =
  BG.unsafePerformIO hs_bindgen_3efdd5da1b6deede

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_glob@
foreign import ccall unsafe "hs_bindgen_9e116c34b766bbbb" hs_bindgen_9e116c34b766bbbb_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_glob@
hs_bindgen_9e116c34b766bbbb :: IO (BG.Ptr (PtrConst.PtrConst F))
hs_bindgen_9e116c34b766bbbb =
  fmap BG.fromFFIType hs_bindgen_9e116c34b766bbbb_base

{-# NOINLINE f_glob #-}
{-| __C declaration:__ @f_glob@

    __defined at:__ @edge-cases\/void_types.h 80:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_glob :: BG.Ptr (PtrConst.PtrConst F)
f_glob =
  BG.unsafePerformIO hs_bindgen_9e116c34b766bbbb

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_cglob@
foreign import ccall unsafe "hs_bindgen_3813ec92fce5fa52" hs_bindgen_3813ec92fce5fa52_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_f_cglob@
hs_bindgen_3813ec92fce5fa52 :: IO (BG.Ptr (PtrConst.PtrConst F))
hs_bindgen_3813ec92fce5fa52 =
  fmap BG.fromFFIType hs_bindgen_3813ec92fce5fa52_base

{-# NOINLINE f_cglob #-}
{-| __C declaration:__ @f_cglob@

    __defined at:__ @edge-cases\/void_types.h 81:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
f_cglob :: BG.Ptr (PtrConst.PtrConst F)
f_cglob =
  BG.unsafePerformIO hs_bindgen_3813ec92fce5fa52

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_glob@
foreign import ccall unsafe "hs_bindgen_9ce816c585f725f3" hs_bindgen_9ce816c585f725f3_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_glob@
hs_bindgen_9ce816c585f725f3 :: IO (BG.Ptr (BG.Ptr BG.Void))
hs_bindgen_9ce816c585f725f3 =
  fmap BG.fromFFIType hs_bindgen_9ce816c585f725f3_base

{-# NOINLINE g_glob #-}
{-| __C declaration:__ @g_glob@

    __defined at:__ @edge-cases\/void_types.h 89:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_glob :: BG.Ptr (BG.Ptr BG.Void)
g_glob =
  BG.unsafePerformIO hs_bindgen_9ce816c585f725f3

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_cglob@
foreign import ccall unsafe "hs_bindgen_f704d6b042fd18b7" hs_bindgen_f704d6b042fd18b7_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_Example_get_g_cglob@
hs_bindgen_f704d6b042fd18b7 :: IO (BG.Ptr (PtrConst.PtrConst BG.Void))
hs_bindgen_f704d6b042fd18b7 =
  fmap BG.fromFFIType hs_bindgen_f704d6b042fd18b7_base

{-# NOINLINE g_cglob #-}
{-| __C declaration:__ @g_cglob@

    __defined at:__ @edge-cases\/void_types.h 90:18@

    __exported by:__ @edge-cases\/void_types.h@
-}
g_cglob :: BG.Ptr (PtrConst.PtrConst BG.Void)
g_cglob =
  BG.unsafePerformIO hs_bindgen_f704d6b042fd18b7
