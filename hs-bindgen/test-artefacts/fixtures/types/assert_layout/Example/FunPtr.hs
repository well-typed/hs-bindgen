{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.total
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/assert_layout.h>"
  , "/* test_typesassert_layout_Example_get_total */"
  , "__attribute__ ((const))"
  , "signed int (*hs_bindgen_3814148fae15922a (void)) ("
  , "  struct regular *arg1"
  , ")"
  , "{"
  , "  return &total;"
  , "}"
  ]))

-- __unique:__ @test_typesassert_layout_Example_get_total@
foreign import ccall unsafe "hs_bindgen_3814148fae15922a" hs_bindgen_3814148fae15922a_base ::
     IO (BG.FunPtr ())

-- __unique:__ @test_typesassert_layout_Example_get_total@
hs_bindgen_3814148fae15922a :: IO (BG.FunPtr (BG.Ptr Regular -> IO BG.CInt))
hs_bindgen_3814148fae15922a =
  fmap BG.fromFFIType hs_bindgen_3814148fae15922a_base

{-# NOINLINE total #-}
{-| __C declaration:__ @total@

    __defined at:__ @types\/assert_layout.h 66:5@

    __exported by:__ @types\/assert_layout.h@
-}
total :: BG.FunPtr (BG.Ptr Regular -> IO BG.CInt)
total =
  BG.unsafePerformIO hs_bindgen_3814148fae15922a
