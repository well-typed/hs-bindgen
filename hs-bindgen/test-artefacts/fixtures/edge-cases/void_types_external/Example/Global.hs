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
  , "/* test_edgecasesvoid_types_external_Example_get_shme */"
  , "__attribute__ ((const))"
  , "void **hs_bindgen_590a9240985e473d (void)"
  , "{"
  , "  return &shme;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_wibble */"
  , "__attribute__ ((const))"
  , "void const **hs_bindgen_a2308db7d4b587da (void)"
  , "{"
  , "  return &wibble;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_a_shme */"
  , "__attribute__ ((const))"
  , "A **hs_bindgen_bdddcb9c4d0d9482 (void)"
  , "{"
  , "  return &a_shme;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_a_wibble */"
  , "__attribute__ ((const))"
  , "A const **hs_bindgen_de2a3efbc6ed3f51 (void)"
  , "{"
  , "  return &a_wibble;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_b_shme */"
  , "__attribute__ ((const))"
  , "B **hs_bindgen_f1017c528be18032 (void)"
  , "{"
  , "  return &b_shme;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_b_wibble */"
  , "__attribute__ ((const))"
  , "B const **hs_bindgen_d291fecac887818c (void)"
  , "{"
  , "  return &b_wibble;"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_shme@
foreign import ccall unsafe "hs_bindgen_590a9240985e473d" hs_bindgen_590a9240985e473d_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_shme@
hs_bindgen_590a9240985e473d :: IO (BG.Ptr (BG.Ptr BG.Void))
hs_bindgen_590a9240985e473d =
  fmap BG.fromFFIType hs_bindgen_590a9240985e473d_base

{-# NOINLINE shme #-}
{-| __C declaration:__ @shme@

    __defined at:__ @edge-cases\/void_types_external.h 8:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
shme :: BG.Ptr (BG.Ptr BG.Void)
shme = BG.unsafePerformIO hs_bindgen_590a9240985e473d

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_wibble@
foreign import ccall unsafe "hs_bindgen_a2308db7d4b587da" hs_bindgen_a2308db7d4b587da_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_wibble@
hs_bindgen_a2308db7d4b587da :: IO (BG.Ptr (PtrConst.PtrConst BG.Void))
hs_bindgen_a2308db7d4b587da =
  fmap BG.fromFFIType hs_bindgen_a2308db7d4b587da_base

{-# NOINLINE wibble #-}
{-| __C declaration:__ @wibble@

    __defined at:__ @edge-cases\/void_types_external.h 10:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
wibble :: BG.Ptr (PtrConst.PtrConst BG.Void)
wibble =
  BG.unsafePerformIO hs_bindgen_a2308db7d4b587da

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_shme@
foreign import ccall unsafe "hs_bindgen_bdddcb9c4d0d9482" hs_bindgen_bdddcb9c4d0d9482_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_shme@
hs_bindgen_bdddcb9c4d0d9482 :: IO (BG.Ptr (BG.Ptr M.A))
hs_bindgen_bdddcb9c4d0d9482 =
  fmap BG.fromFFIType hs_bindgen_bdddcb9c4d0d9482_base

{-# NOINLINE a_shme #-}
{-| __C declaration:__ @a_shme@

    __defined at:__ @edge-cases\/void_types_external.h 19:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_shme :: BG.Ptr (BG.Ptr M.A)
a_shme =
  BG.unsafePerformIO hs_bindgen_bdddcb9c4d0d9482

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_wibble@
foreign import ccall unsafe "hs_bindgen_de2a3efbc6ed3f51" hs_bindgen_de2a3efbc6ed3f51_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_wibble@
hs_bindgen_de2a3efbc6ed3f51 :: IO (BG.Ptr (PtrConst.PtrConst M.A))
hs_bindgen_de2a3efbc6ed3f51 =
  fmap BG.fromFFIType hs_bindgen_de2a3efbc6ed3f51_base

{-# NOINLINE a_wibble #-}
{-| __C declaration:__ @a_wibble@

    __defined at:__ @edge-cases\/void_types_external.h 21:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_wibble :: BG.Ptr (PtrConst.PtrConst M.A)
a_wibble =
  BG.unsafePerformIO hs_bindgen_de2a3efbc6ed3f51

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_shme@
foreign import ccall unsafe "hs_bindgen_f1017c528be18032" hs_bindgen_f1017c528be18032_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_shme@
hs_bindgen_f1017c528be18032 :: IO (BG.Ptr (BG.Ptr B))
hs_bindgen_f1017c528be18032 =
  fmap BG.fromFFIType hs_bindgen_f1017c528be18032_base

{-# NOINLINE b_shme #-}
{-| __C declaration:__ @b_shme@

    __defined at:__ @edge-cases\/void_types_external.h 30:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_shme :: BG.Ptr (BG.Ptr B)
b_shme =
  BG.unsafePerformIO hs_bindgen_f1017c528be18032

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_wibble@
foreign import ccall unsafe "hs_bindgen_d291fecac887818c" hs_bindgen_d291fecac887818c_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_wibble@
hs_bindgen_d291fecac887818c :: IO (BG.Ptr (PtrConst.PtrConst B))
hs_bindgen_d291fecac887818c =
  fmap BG.fromFFIType hs_bindgen_d291fecac887818c_base

{-# NOINLINE b_wibble #-}
{-| __C declaration:__ @b_wibble@

    __defined at:__ @edge-cases\/void_types_external.h 32:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_wibble :: BG.Ptr (PtrConst.PtrConst B)
b_wibble =
  BG.unsafePerformIO hs_bindgen_d291fecac887818c
