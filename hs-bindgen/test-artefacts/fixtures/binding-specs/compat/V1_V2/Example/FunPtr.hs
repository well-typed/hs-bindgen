{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.foo
    )
  where

import qualified Example
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <binding-specs/compat/V1_V2.h>"
  , "/* test_bindingspecscompatV1_V2_Example_get_foo */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_e311541970c8a95b (void)) ("
  , "  T1 arg1,"
  , "  T2 arg2"
  , ")"
  , "{"
  , "  return &foo;"
  , "}"
  ]))

-- __unique:__ @test_bindingspecscompatV1_V2_Example_get_foo@
foreign import ccall unsafe "hs_bindgen_e311541970c8a95b" hs_bindgen_e311541970c8a95b_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_bindingspecscompatV1_V2_Example_get_foo@
hs_bindgen_e311541970c8a95b :: IO (BG.FunPtr (Example.T1 -> Example.T2 -> IO ()))
hs_bindgen_e311541970c8a95b =
  fmap BG.fromFFIType hs_bindgen_e311541970c8a95b_base

{-# NOINLINE foo #-}
{-| __C declaration:__ @foo@

    __defined at:__ @binding-specs\/compat\/V1_V2.h 4:6@

    __exported by:__ @binding-specs\/compat\/V1_V2.h@
-}
foo :: BG.FunPtr (Example.T1 -> Example.T2 -> IO ())
foo = BG.unsafePerformIO hs_bindgen_e311541970c8a95b
