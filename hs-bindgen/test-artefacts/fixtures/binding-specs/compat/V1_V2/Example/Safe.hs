{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.foo
    )
  where

import qualified Example
import qualified HsBindgen.Runtime.Support
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <binding-specs/compat/V1_V2.h>"
  , "void hs_bindgen_501fef8a376fa733 ("
  , "  T1 arg1,"
  , "  T2 arg2"
  , ")"
  , "{"
  , "  (foo)(arg1, arg2);"
  , "}"
  ]))

-- __unique:__ @test_bindingspecscompatV1_V2_Example_Safe_foo@
foreign import ccall safe "hs_bindgen_501fef8a376fa733" hs_bindgen_501fef8a376fa733_base ::
     HsBindgen.Runtime.Support.CInt
  -> HsBindgen.Runtime.Support.CUInt
  -> IO ()

-- __unique:__ @test_bindingspecscompatV1_V2_Example_Safe_foo@
hs_bindgen_501fef8a376fa733 ::
     Example.T1
  -> Example.T2
  -> IO ()
hs_bindgen_501fef8a376fa733 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_501fef8a376fa733_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @foo@

    __defined at:__ @binding-specs\/compat\/V1_V2.h 4:6@

    __exported by:__ @binding-specs\/compat\/V1_V2.h@
-}
foo ::
     Example.T1
     -- ^ __C declaration:__ @x@
  -> Example.T2
     -- ^ __C declaration:__ @y@
  -> IO ()
foo = hs_bindgen_501fef8a376fa733
