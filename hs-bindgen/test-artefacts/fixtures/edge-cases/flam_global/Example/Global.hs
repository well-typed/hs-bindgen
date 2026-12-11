{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Global
    ( Example.Global.g
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/flam_global.h>"
  , "/* test_edgecasesflam_global_Example_get_g */"
  , "__attribute__ ((const))"
  , "struct S const *hs_bindgen_1d606bf25af4d81e (void)"
  , "{"
  , "  return &g;"
  , "}"
  ]))

-- __unique:__ @test_edgecasesflam_global_Example_get_g@
foreign import ccall unsafe "hs_bindgen_1d606bf25af4d81e" hs_bindgen_1d606bf25af4d81e_base ::
     IO (BG.Ptr BG.Void)

-- __unique:__ @test_edgecasesflam_global_Example_get_g@
hs_bindgen_1d606bf25af4d81e :: IO (PtrConst.PtrConst S)
hs_bindgen_1d606bf25af4d81e =
  fmap BG.fromFFIType hs_bindgen_1d606bf25af4d81e_base

{-# NOINLINE g #-}
{-| __C declaration:__ @g@

    __defined at:__ @edge-cases\/flam_global.h 7:23@

    __exported by:__ @edge-cases\/flam_global.h@
-}
g :: PtrConst.PtrConst S
g = BG.unsafePerformIO hs_bindgen_1d606bf25af4d81e
