{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.tm_res
    , Example.FunPtr.complete_res
    , Example.FunPtr.complete_arg
    )
  where

import qualified HsBindgen.Runtime.LibC
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <functions/serialized_missing_instances.h>"
  , "/* test_functionsserialized_missing_i_Example_get_tm_res */"
  , "__attribute__ ((const))"
  , "struct tm (*hs_bindgen_4ac8d71870d1a8f8 (void)) (void)"
  , "{"
  , "  return &tm_res;"
  , "}"
  , "/* test_functionsserialized_missing_i_Example_get_complete_res */"
  , "__attribute__ ((const))"
  , "struct complete (*hs_bindgen_21e17ddf7ac37623 (void)) (void)"
  , "{"
  , "  return &complete_res;"
  , "}"
  , "/* test_functionsserialized_missing_i_Example_get_complete_arg */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_e9b07d06d5ec1a88 (void)) ("
  , "  struct complete arg1"
  , ")"
  , "{"
  , "  return &complete_arg;"
  , "}"
  ]))

-- __unique:__ @test_functionsserialized_missing_i_Example_get_tm_res@
foreign import ccall unsafe "hs_bindgen_4ac8d71870d1a8f8" hs_bindgen_4ac8d71870d1a8f8_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_functionsserialized_missing_i_Example_get_tm_res@
hs_bindgen_4ac8d71870d1a8f8 :: IO (BG.FunPtr (IO HsBindgen.Runtime.LibC.CTm))
hs_bindgen_4ac8d71870d1a8f8 =
  fmap BG.fromFFIType hs_bindgen_4ac8d71870d1a8f8_base

{-# NOINLINE tm_res #-}
{-| __C declaration:__ @tm_res@

    __defined at:__ @functions\/serialized_missing_instances.h 27:11@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
tm_res :: BG.FunPtr (IO HsBindgen.Runtime.LibC.CTm)
tm_res =
  BG.unsafePerformIO hs_bindgen_4ac8d71870d1a8f8

-- __unique:__ @test_functionsserialized_missing_i_Example_get_complete_res@
foreign import ccall unsafe "hs_bindgen_21e17ddf7ac37623" hs_bindgen_21e17ddf7ac37623_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_functionsserialized_missing_i_Example_get_complete_res@
hs_bindgen_21e17ddf7ac37623 :: IO (BG.FunPtr (IO Complete))
hs_bindgen_21e17ddf7ac37623 =
  fmap BG.fromFFIType hs_bindgen_21e17ddf7ac37623_base

{-# NOINLINE complete_res #-}
{-| __C declaration:__ @complete_res@

    __defined at:__ @functions\/serialized_missing_instances.h 35:17@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
complete_res :: BG.FunPtr (IO Complete)
complete_res =
  BG.unsafePerformIO hs_bindgen_21e17ddf7ac37623

-- __unique:__ @test_functionsserialized_missing_i_Example_get_complete_arg@
foreign import ccall unsafe "hs_bindgen_e9b07d06d5ec1a88" hs_bindgen_e9b07d06d5ec1a88_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_functionsserialized_missing_i_Example_get_complete_arg@
hs_bindgen_e9b07d06d5ec1a88 :: IO (BG.FunPtr (Complete -> IO ()))
hs_bindgen_e9b07d06d5ec1a88 =
  fmap BG.fromFFIType hs_bindgen_e9b07d06d5ec1a88_base

{-# NOINLINE complete_arg #-}
{-| __C declaration:__ @complete_arg@

    __defined at:__ @functions\/serialized_missing_instances.h 36:6@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
complete_arg :: BG.FunPtr (Complete -> IO ())
complete_arg =
  BG.unsafePerformIO hs_bindgen_e9b07d06d5ec1a88
