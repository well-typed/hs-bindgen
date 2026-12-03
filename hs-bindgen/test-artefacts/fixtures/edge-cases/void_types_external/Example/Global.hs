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
  , "/* test_edgecasesvoid_types_external_Example_get_glob */"
  , "__attribute__ ((const))"
  , "void **hs_bindgen_4d82901969951995 (void)"
  , "{"
  , "  return &glob;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_cglob */"
  , "__attribute__ ((const))"
  , "void const **hs_bindgen_1acd4c2e4c813ce6 (void)"
  , "{"
  , "  return &cglob;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_a_glob */"
  , "__attribute__ ((const))"
  , "A **hs_bindgen_67a84216627916cf (void)"
  , "{"
  , "  return &a_glob;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_a_cglob */"
  , "__attribute__ ((const))"
  , "A const **hs_bindgen_c23c3e544149586b (void)"
  , "{"
  , "  return &a_cglob;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_b_glob */"
  , "__attribute__ ((const))"
  , "B **hs_bindgen_732d5d8dff216478 (void)"
  , "{"
  , "  return &b_glob;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_b_cglob */"
  , "__attribute__ ((const))"
  , "B const **hs_bindgen_55a5259a35ac7a1c (void)"
  , "{"
  , "  return &b_cglob;"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_glob@
foreign import ccall unsafe "hs_bindgen_4d82901969951995" hs_bindgen_4d82901969951995_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_glob@
hs_bindgen_4d82901969951995 :: IO (BG.Ptr (BG.Ptr BG.Void))
hs_bindgen_4d82901969951995 =
  fmap BG.fromFFIType hs_bindgen_4d82901969951995_base

{-# NOINLINE glob #-}
{-| __C declaration:__ @glob@

    __defined at:__ @edge-cases\/void_types_external.h 7:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
glob :: BG.Ptr (BG.Ptr BG.Void)
glob = BG.unsafePerformIO hs_bindgen_4d82901969951995

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_cglob@
foreign import ccall unsafe "hs_bindgen_1acd4c2e4c813ce6" hs_bindgen_1acd4c2e4c813ce6_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_cglob@
hs_bindgen_1acd4c2e4c813ce6 :: IO (BG.Ptr (PtrConst.PtrConst BG.Void))
hs_bindgen_1acd4c2e4c813ce6 =
  fmap BG.fromFFIType hs_bindgen_1acd4c2e4c813ce6_base

{-# NOINLINE cglob #-}
{-| __C declaration:__ @cglob@

    __defined at:__ @edge-cases\/void_types_external.h 8:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
cglob :: BG.Ptr (PtrConst.PtrConst BG.Void)
cglob =
  BG.unsafePerformIO hs_bindgen_1acd4c2e4c813ce6

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_glob@
foreign import ccall unsafe "hs_bindgen_67a84216627916cf" hs_bindgen_67a84216627916cf_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_glob@
hs_bindgen_67a84216627916cf :: IO (BG.Ptr (BG.Ptr M.A))
hs_bindgen_67a84216627916cf =
  fmap BG.fromFFIType hs_bindgen_67a84216627916cf_base

{-# NOINLINE a_glob #-}
{-| __C declaration:__ @a_glob@

    __defined at:__ @edge-cases\/void_types_external.h 16:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_glob :: BG.Ptr (BG.Ptr M.A)
a_glob =
  BG.unsafePerformIO hs_bindgen_67a84216627916cf

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_cglob@
foreign import ccall unsafe "hs_bindgen_c23c3e544149586b" hs_bindgen_c23c3e544149586b_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_cglob@
hs_bindgen_c23c3e544149586b :: IO (BG.Ptr (PtrConst.PtrConst M.A))
hs_bindgen_c23c3e544149586b =
  fmap BG.fromFFIType hs_bindgen_c23c3e544149586b_base

{-# NOINLINE a_cglob #-}
{-| __C declaration:__ @a_cglob@

    __defined at:__ @edge-cases\/void_types_external.h 17:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_cglob :: BG.Ptr (PtrConst.PtrConst M.A)
a_cglob =
  BG.unsafePerformIO hs_bindgen_c23c3e544149586b

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_glob@
foreign import ccall unsafe "hs_bindgen_732d5d8dff216478" hs_bindgen_732d5d8dff216478_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_glob@
hs_bindgen_732d5d8dff216478 :: IO (BG.Ptr (BG.Ptr B))
hs_bindgen_732d5d8dff216478 =
  fmap BG.fromFFIType hs_bindgen_732d5d8dff216478_base

{-# NOINLINE b_glob #-}
{-| __C declaration:__ @b_glob@

    __defined at:__ @edge-cases\/void_types_external.h 25:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_glob :: BG.Ptr (BG.Ptr B)
b_glob =
  BG.unsafePerformIO hs_bindgen_732d5d8dff216478

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_cglob@
foreign import ccall unsafe "hs_bindgen_55a5259a35ac7a1c" hs_bindgen_55a5259a35ac7a1c_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_cglob@
hs_bindgen_55a5259a35ac7a1c :: IO (BG.Ptr (PtrConst.PtrConst B))
hs_bindgen_55a5259a35ac7a1c =
  fmap BG.fromFFIType hs_bindgen_55a5259a35ac7a1c_base

{-# NOINLINE b_cglob #-}
{-| __C declaration:__ @b_cglob@

    __defined at:__ @edge-cases\/void_types_external.h 26:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_cglob :: BG.Ptr (PtrConst.PtrConst B)
b_cglob =
  BG.unsafePerformIO hs_bindgen_55a5259a35ac7a1c
