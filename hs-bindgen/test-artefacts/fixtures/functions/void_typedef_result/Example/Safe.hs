{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.f
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <functions/void_typedef_result.h>"
  , "V hs_bindgen_2932b7280cf541ba (void)"
  , "{"
  , "  (f)();"
  , "}"
  ]))

-- __unique:__ @test_functionsvoid_typedef_result_Example_Safe_f@
foreign import ccall safe "hs_bindgen_2932b7280cf541ba" hs_bindgen_2932b7280cf541ba_base ::
     IO ()

-- __unique:__ @test_functionsvoid_typedef_result_Example_Safe_f@
hs_bindgen_2932b7280cf541ba :: IO V
hs_bindgen_2932b7280cf541ba =
  fmap BG.fromFFIType hs_bindgen_2932b7280cf541ba_base

{-| __C declaration:__ @f@

    __defined at:__ @functions\/void_typedef_result.h 5:3@

    __exported by:__ @functions\/void_typedef_result.h@
-}
f :: IO V
f = hs_bindgen_2932b7280cf541ba
