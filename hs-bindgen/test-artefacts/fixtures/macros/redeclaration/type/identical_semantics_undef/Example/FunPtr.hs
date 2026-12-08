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
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <macros/redeclaration/type/identical_semantics_undef.h>"
  , "/* test_macrosredeclarationtypeiden_Example_get_foo */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_fc7124f8eebd4f71 (void)) ("
  , "  signed int arg1"
  , ")"
  , "{"
  , "  return &foo;"
  , "}"
  , "/* test_macrosredeclarationtypeiden_Example_get_bar */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_db2438acd02d3aa3 (void)) ("
  , "  signed int arg1"
  , ")"
  , "{"
  , "  return &bar;"
  , "}"
  ]))

-- __unique:__ @test_macrosredeclarationtypeiden_Example_get_foo@
foreign import ccall unsafe "hs_bindgen_fc7124f8eebd4f71" hs_bindgen_fc7124f8eebd4f71_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_macrosredeclarationtypeiden_Example_get_foo@
hs_bindgen_fc7124f8eebd4f71 :: IO (BG.FunPtr (BG.CInt -> IO ()))
hs_bindgen_fc7124f8eebd4f71 =
  fmap BG.fromFFIType hs_bindgen_fc7124f8eebd4f71_base

{-# NOINLINE foo #-}
{-| __C declaration:__ @foo@

    __defined at:__ @macros\/redeclaration\/type\/identical_semantics_undef.h 4:6@

    __exported by:__ @macros\/redeclaration\/type\/identical_semantics_undef.h@
-}
foo :: BG.FunPtr (BG.CInt -> IO ())
foo = BG.unsafePerformIO hs_bindgen_fc7124f8eebd4f71

-- __unique:__ @test_macrosredeclarationtypeiden_Example_get_bar@
foreign import ccall unsafe "hs_bindgen_db2438acd02d3aa3" hs_bindgen_db2438acd02d3aa3_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_macrosredeclarationtypeiden_Example_get_bar@
hs_bindgen_db2438acd02d3aa3 :: IO (BG.FunPtr (BG.CInt -> IO ()))
hs_bindgen_db2438acd02d3aa3 =
  fmap BG.fromFFIType hs_bindgen_db2438acd02d3aa3_base

{-# NOINLINE bar #-}
{-| __C declaration:__ @bar@

    __defined at:__ @macros\/redeclaration\/type\/identical_semantics_undef.h 7:6@

    __exported by:__ @macros\/redeclaration\/type\/identical_semantics_undef.h@
-}
bar :: BG.FunPtr (BG.CInt -> IO ())
bar = BG.unsafePerformIO hs_bindgen_db2438acd02d3aa3
