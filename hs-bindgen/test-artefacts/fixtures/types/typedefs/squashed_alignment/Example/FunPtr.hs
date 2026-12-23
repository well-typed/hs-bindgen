{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.use_same_name
    , Example.FunPtr.use_lowered_same_name
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/typedefs/squashed_alignment.h>"
  , "/* test_typestypedefssquashed_alignm_Example_get_use_same_name */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_c88aa2bbd55b94ea (void)) ("
  , "  struct same_name *arg1"
  , ")"
  , "{"
  , "  return &use_same_name;"
  , "}"
  , "/* test_typestypedefssquashed_alignm_Example_get_use_lowered_same_name */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_a1ef67fc66a0bcf7 (void)) ("
  , "  struct lowered_same_name *arg1"
  , ")"
  , "{"
  , "  return &use_lowered_same_name;"
  , "}"
  ]))

-- __unique:__ @test_typestypedefssquashed_alignm_Example_get_use_same_name@
foreign import ccall unsafe "hs_bindgen_c88aa2bbd55b94ea" hs_bindgen_c88aa2bbd55b94ea_base ::
     IO (BG.FunPtr ())

-- __unique:__ @test_typestypedefssquashed_alignm_Example_get_use_same_name@
hs_bindgen_c88aa2bbd55b94ea :: IO (BG.FunPtr (BG.Ptr Same_name -> IO ()))
hs_bindgen_c88aa2bbd55b94ea =
  fmap BG.fromFFIType hs_bindgen_c88aa2bbd55b94ea_base

{-# NOINLINE use_same_name #-}
{-| __C declaration:__ @use_same_name@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 13:6@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
use_same_name :: BG.FunPtr (BG.Ptr Same_name -> IO ())
use_same_name =
  BG.unsafePerformIO hs_bindgen_c88aa2bbd55b94ea

-- __unique:__ @test_typestypedefssquashed_alignm_Example_get_use_lowered_same_name@
foreign import ccall unsafe "hs_bindgen_a1ef67fc66a0bcf7" hs_bindgen_a1ef67fc66a0bcf7_base ::
     IO (BG.FunPtr ())

-- __unique:__ @test_typestypedefssquashed_alignm_Example_get_use_lowered_same_name@
hs_bindgen_a1ef67fc66a0bcf7 :: IO (BG.FunPtr (BG.Ptr Lowered_same_name -> IO ()))
hs_bindgen_a1ef67fc66a0bcf7 =
  fmap BG.fromFFIType hs_bindgen_a1ef67fc66a0bcf7_base

{-# NOINLINE use_lowered_same_name #-}
{-| __C declaration:__ @use_lowered_same_name@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 29:6@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
use_lowered_same_name :: BG.FunPtr (BG.Ptr Lowered_same_name -> IO ())
use_lowered_same_name =
  BG.unsafePerformIO hs_bindgen_a1ef67fc66a0bcf7
