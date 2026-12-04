{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.test
    )
  where

import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/unnamed_type_multiple_typedefs.h>"
  , "void hs_bindgen_f01f9e6bbeae9e46 ("
  , "  point2a *arg1,"
  , "  point2b arg2"
  , ")"
  , "{"
  , "  (test)(*arg1, arg2);"
  , "}"
  ]))

-- __unique:__ @test_edgecasesunnamed_type_multip_Example_Safe_test@
foreign import ccall safe "hs_bindgen_f01f9e6bbeae9e46" hs_bindgen_f01f9e6bbeae9e46_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesunnamed_type_multip_Example_Safe_test@
hs_bindgen_f01f9e6bbeae9e46 ::
     BG.Ptr Point2a
  -> Point2b
  -> IO ()
hs_bindgen_f01f9e6bbeae9e46 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_f01f9e6bbeae9e46_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @test@

    __defined at:__ @edge-cases\/unnamed_type_multiple_typedefs.h 14:6@

    __exported by:__ @edge-cases\/unnamed_type_multiple_typedefs.h@
-}
test ::
     Point2a
     -- ^ __C declaration:__ @x@
  -> Point2b
     -- ^ __C declaration:__ @y@
  -> IO ()
test =
  \x0 ->
    \y1 ->
      Marshal.with x0 (\x2 ->
                         hs_bindgen_f01f9e6bbeae9e46 x2 y1)
