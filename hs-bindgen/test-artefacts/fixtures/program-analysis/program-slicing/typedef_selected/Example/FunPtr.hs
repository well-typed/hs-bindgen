{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.foo
    , Example.FunPtr.bar
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <program-analysis/program-slicing/typedef_selected.h>"
  , "/* test_programanalysisprogramslici_Example_get_foo */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_7fa7d51da57eb497 (void)) ("
  , "  T arg1"
  , ")"
  , "{"
  , "  return &foo;"
  , "}"
  , "/* test_programanalysisprogramslici_Example_get_bar */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_e57577b970e09cca (void)) ("
  , "  signed int arg1"
  , ")"
  , "{"
  , "  return &bar;"
  , "}"
  ]))

-- __unique:__ @test_programanalysisprogramslici_Example_get_foo@
foreign import ccall unsafe "hs_bindgen_7fa7d51da57eb497" hs_bindgen_7fa7d51da57eb497_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_programanalysisprogramslici_Example_get_foo@
hs_bindgen_7fa7d51da57eb497 :: IO (BG.FunPtr (T -> IO ()))
hs_bindgen_7fa7d51da57eb497 =
  fmap BG.fromFFIType hs_bindgen_7fa7d51da57eb497_base

{-# NOINLINE foo #-}
{-| __C declaration:__ @foo@

    __defined at:__ @program-analysis\/program-slicing\/typedef_selected.h 5:6@

    __exported by:__ @program-analysis\/program-slicing\/typedef_selected.h@
-}
foo :: BG.FunPtr (T -> IO ())
foo = BG.unsafePerformIO hs_bindgen_7fa7d51da57eb497

-- __unique:__ @test_programanalysisprogramslici_Example_get_bar@
foreign import ccall unsafe "hs_bindgen_e57577b970e09cca" hs_bindgen_e57577b970e09cca_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_programanalysisprogramslici_Example_get_bar@
hs_bindgen_e57577b970e09cca :: IO (BG.FunPtr (U -> IO ()))
hs_bindgen_e57577b970e09cca =
  fmap BG.fromFFIType hs_bindgen_e57577b970e09cca_base

{-# NOINLINE bar #-}
{-| __C declaration:__ @bar@

    __defined at:__ @program-analysis\/program-slicing\/typedef_selected.h 10:6@

    __exported by:__ @program-analysis\/program-slicing\/typedef_selected.h@
-}
bar :: BG.FunPtr (U -> IO ())
bar = BG.unsafePerformIO hs_bindgen_e57577b970e09cca
