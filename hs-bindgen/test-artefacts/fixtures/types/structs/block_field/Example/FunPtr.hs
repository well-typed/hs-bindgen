{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.f
    , Example.FunPtr.g
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/structs/block_field.h>"
  , "/* test_typesstructsblock_field_Example_get_f */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_93b7af1dda738c1e (void)) ("
  , "  struct S arg1"
  , ")"
  , "{"
  , "  return &f;"
  , "}"
  , "/* test_typesstructsblock_field_Example_get_g */"
  , "__attribute__ ((const))"
  , "struct T (*hs_bindgen_25fc1bdf542b1847 (void)) (void)"
  , "{"
  , "  return &g;"
  , "}"
  ]))

-- __unique:__ @test_typesstructsblock_field_Example_get_f@
foreign import ccall unsafe "hs_bindgen_93b7af1dda738c1e" hs_bindgen_93b7af1dda738c1e_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_typesstructsblock_field_Example_get_f@
hs_bindgen_93b7af1dda738c1e :: IO (BG.FunPtr (S -> IO ()))
hs_bindgen_93b7af1dda738c1e =
  fmap BG.fromFFIType hs_bindgen_93b7af1dda738c1e_base

{-# NOINLINE f #-}
{-| __C declaration:__ @f@

    __defined at:__ @types\/structs\/block_field.h 16:6@

    __exported by:__ @types\/structs\/block_field.h@
-}
f :: BG.FunPtr (S -> IO ())
f = BG.unsafePerformIO hs_bindgen_93b7af1dda738c1e

-- __unique:__ @test_typesstructsblock_field_Example_get_g@
foreign import ccall unsafe "hs_bindgen_25fc1bdf542b1847" hs_bindgen_25fc1bdf542b1847_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_typesstructsblock_field_Example_get_g@
hs_bindgen_25fc1bdf542b1847 :: IO (BG.FunPtr (IO T))
hs_bindgen_25fc1bdf542b1847 =
  fmap BG.fromFFIType hs_bindgen_25fc1bdf542b1847_base

{-# NOINLINE g #-}
{-| __C declaration:__ @g@

    __defined at:__ @types\/structs\/block_field.h 17:10@

    __exported by:__ @types\/structs\/block_field.h@
-}
g :: BG.FunPtr (IO T)
g = BG.unsafePerformIO hs_bindgen_25fc1bdf542b1847
