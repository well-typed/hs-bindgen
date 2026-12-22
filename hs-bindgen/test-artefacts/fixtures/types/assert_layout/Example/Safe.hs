{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.total
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/assert_layout.h>"
  , "signed int hs_bindgen_8bffa7d5fd4f3135 ("
  , "  struct regular *arg1"
  , ")"
  , "{"
  , "  return (total)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_typesassert_layout_Example_Safe_total@
foreign import ccall safe "hs_bindgen_8bffa7d5fd4f3135" hs_bindgen_8bffa7d5fd4f3135_base ::
     BG.Ptr ()
  -> IO BG.CInt

-- __unique:__ @test_typesassert_layout_Example_Safe_total@
hs_bindgen_8bffa7d5fd4f3135 ::
     BG.Ptr Regular
  -> IO BG.CInt
hs_bindgen_8bffa7d5fd4f3135 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_8bffa7d5fd4f3135_base (BG.toFFIType x0))

{-| __C declaration:__ @total@

    __defined at:__ @types\/assert_layout.h 66:5@

    __exported by:__ @types\/assert_layout.h@
-}
total ::
     BG.Ptr Regular
     -- ^ __C declaration:__ @r@
  -> IO BG.CInt
total = hs_bindgen_8bffa7d5fd4f3135
