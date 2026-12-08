{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.foo
    , Example.FunPtr.fooA
    , Example.FunPtr.fooB
    , Example.FunPtr.fooC
    , Example.FunPtr.fooD
    , Example.FunPtr.fooE
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import qualified M
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <binding-specs/fun_arg/macro/union.h>"
  , "/* test_bindingspecsfun_argmacroun_Example_get_foo */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_cda902505d180c3d (void)) ("
  , "  union MyUnion arg1"
  , ")"
  , "{"
  , "  return &foo;"
  , "}"
  , "/* test_bindingspecsfun_argmacroun_Example_get_fooA */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_d2d25b201a07a90e (void)) ("
  , "  union MyUnion arg1"
  , ")"
  , "{"
  , "  return &fooA;"
  , "}"
  , "/* test_bindingspecsfun_argmacroun_Example_get_fooB */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_4f49b9aa9b0c125d (void)) ("
  , "  union MyUnion arg1"
  , ")"
  , "{"
  , "  return &fooB;"
  , "}"
  , "/* test_bindingspecsfun_argmacroun_Example_get_fooC */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_669f2d7e801db0d0 (void)) ("
  , "  union _X arg1"
  , ")"
  , "{"
  , "  return &fooC;"
  , "}"
  , "/* test_bindingspecsfun_argmacroun_Example_get_fooD */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_6504f8cec55c35ff (void)) ("
  , "  union _X arg1"
  , ")"
  , "{"
  , "  return &fooD;"
  , "}"
  , "/* test_bindingspecsfun_argmacroun_Example_get_fooE */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_ae8e5c504bcf0849 (void)) ("
  , "  union _X arg1"
  , ")"
  , "{"
  , "  return &fooE;"
  , "}"
  ]))

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_foo@
foreign import ccall unsafe "hs_bindgen_cda902505d180c3d" hs_bindgen_cda902505d180c3d_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_foo@
hs_bindgen_cda902505d180c3d :: IO (BG.FunPtr (MyUnion -> IO ()))
hs_bindgen_cda902505d180c3d =
  fmap BG.fromFFIType hs_bindgen_cda902505d180c3d_base

{-# NOINLINE foo #-}
{-| __C declaration:__ @foo@

    __defined at:__ @binding-specs\/fun_arg\/macro\/union.h 6:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/union.h@
-}
foo :: BG.FunPtr (MyUnion -> IO ())
foo = BG.unsafePerformIO hs_bindgen_cda902505d180c3d

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooA@
foreign import ccall unsafe "hs_bindgen_d2d25b201a07a90e" hs_bindgen_d2d25b201a07a90e_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooA@
hs_bindgen_d2d25b201a07a90e :: IO (BG.FunPtr (A -> IO ()))
hs_bindgen_d2d25b201a07a90e =
  fmap BG.fromFFIType hs_bindgen_d2d25b201a07a90e_base

{-# NOINLINE fooA #-}
{-| __C declaration:__ @fooA@

    __defined at:__ @binding-specs\/fun_arg\/macro\/union.h 12:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/union.h@
-}
fooA :: BG.FunPtr (A -> IO ())
fooA = BG.unsafePerformIO hs_bindgen_d2d25b201a07a90e

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooB@
foreign import ccall unsafe "hs_bindgen_4f49b9aa9b0c125d" hs_bindgen_4f49b9aa9b0c125d_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooB@
hs_bindgen_4f49b9aa9b0c125d :: IO (BG.FunPtr (B -> IO ()))
hs_bindgen_4f49b9aa9b0c125d =
  fmap BG.fromFFIType hs_bindgen_4f49b9aa9b0c125d_base

{-# NOINLINE fooB #-}
{-| __C declaration:__ @fooB@

    __defined at:__ @binding-specs\/fun_arg\/macro\/union.h 13:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/union.h@
-}
fooB :: BG.FunPtr (B -> IO ())
fooB = BG.unsafePerformIO hs_bindgen_4f49b9aa9b0c125d

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooC@
foreign import ccall unsafe "hs_bindgen_669f2d7e801db0d0" hs_bindgen_669f2d7e801db0d0_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooC@
hs_bindgen_669f2d7e801db0d0 :: IO (BG.FunPtr (M.C -> IO ()))
hs_bindgen_669f2d7e801db0d0 =
  fmap BG.fromFFIType hs_bindgen_669f2d7e801db0d0_base

{-# NOINLINE fooC #-}
{-| __C declaration:__ @fooC@

    __defined at:__ @binding-specs\/fun_arg\/macro\/union.h 33:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/union.h@
-}
fooC :: BG.FunPtr (M.C -> IO ())
fooC = BG.unsafePerformIO hs_bindgen_669f2d7e801db0d0

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooD@
foreign import ccall unsafe "hs_bindgen_6504f8cec55c35ff" hs_bindgen_6504f8cec55c35ff_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooD@
hs_bindgen_6504f8cec55c35ff :: IO (BG.FunPtr (M.D -> IO ()))
hs_bindgen_6504f8cec55c35ff =
  fmap BG.fromFFIType hs_bindgen_6504f8cec55c35ff_base

{-# NOINLINE fooD #-}
{-| __C declaration:__ @fooD@

    __defined at:__ @binding-specs\/fun_arg\/macro\/union.h 34:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/union.h@
-}
fooD :: BG.FunPtr (M.D -> IO ())
fooD = BG.unsafePerformIO hs_bindgen_6504f8cec55c35ff

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooE@
foreign import ccall unsafe "hs_bindgen_ae8e5c504bcf0849" hs_bindgen_ae8e5c504bcf0849_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_bindingspecsfun_argmacroun_Example_get_fooE@
hs_bindgen_ae8e5c504bcf0849 :: IO (BG.FunPtr (E -> IO ()))
hs_bindgen_ae8e5c504bcf0849 =
  fmap BG.fromFFIType hs_bindgen_ae8e5c504bcf0849_base

{-# NOINLINE fooE #-}
{-| __C declaration:__ @fooE@

    __defined at:__ @binding-specs\/fun_arg\/macro\/union.h 35:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/union.h@
-}
fooE :: BG.FunPtr (E -> IO ())
fooE = BG.unsafePerformIO hs_bindgen_ae8e5c504bcf0849
