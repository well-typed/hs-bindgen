{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.f
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <functions/void_typedef_result.h>"
  , "V hs_bindgen_ea411330f31410d7 (void)"
  , "{"
  , "  (f)();"
  , "}"
  ]))

-- __unique:__ @test_functionsvoid_typedef_result_Example_Unsafe_f@
foreign import ccall unsafe "hs_bindgen_ea411330f31410d7" hs_bindgen_ea411330f31410d7_base ::
     IO ()

-- __unique:__ @test_functionsvoid_typedef_result_Example_Unsafe_f@
hs_bindgen_ea411330f31410d7 :: IO V
hs_bindgen_ea411330f31410d7 =
  fmap BG.fromFFIType hs_bindgen_ea411330f31410d7_base

{-| __C declaration:__ @f@

    __defined at:__ @functions\/void_typedef_result.h 5:3@

    __exported by:__ @functions\/void_typedef_result.h@
-}
f :: IO V
f = hs_bindgen_ea411330f31410d7
