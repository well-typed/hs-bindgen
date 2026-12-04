{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.f
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <functions/void_typedef_result.h>"
  , "/* test_functionsvoid_typedef_result_Example_get_f */"
  , "__attribute__ ((const))"
  , "V (*hs_bindgen_31ab0c21ef6cc220 (void)) (void)"
  , "{"
  , "  return &f;"
  , "}"
  ]))

-- __unique:__ @test_functionsvoid_typedef_result_Example_get_f@
foreign import ccall unsafe "hs_bindgen_31ab0c21ef6cc220" hs_bindgen_31ab0c21ef6cc220_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_functionsvoid_typedef_result_Example_get_f@
hs_bindgen_31ab0c21ef6cc220 :: IO (BG.FunPtr (IO V))
hs_bindgen_31ab0c21ef6cc220 =
  fmap BG.fromFFIType hs_bindgen_31ab0c21ef6cc220_base

{-# NOINLINE f #-}
{-| __C declaration:__ @f@

    __defined at:__ @functions\/void_typedef_result.h 5:3@

    __exported by:__ @functions\/void_typedef_result.h@
-}
f :: BG.FunPtr (IO V)
f = BG.unsafePerformIO hs_bindgen_31ab0c21ef6cc220
