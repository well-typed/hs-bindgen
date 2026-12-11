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
  [ "#include <macros/redeclaration/type/different_undef.h>"
  , "/* test_macrosredeclarationtypediff_Example_get_foo */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_a976d5d6638290db (void)) ("
  , "  signed int arg1"
  , ")"
  , "{"
  , "  return &foo;"
  , "}"
  , "/* test_macrosredeclarationtypediff_Example_get_bar */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_daae2c5cfe1f98ac (void)) ("
  , "  char arg1"
  , ")"
  , "{"
  , "  return &bar;"
  , "}"
  ]))

-- __unique:__ @test_macrosredeclarationtypediff_Example_get_foo@
foreign import ccall unsafe "hs_bindgen_a976d5d6638290db" hs_bindgen_a976d5d6638290db_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_macrosredeclarationtypediff_Example_get_foo@
hs_bindgen_a976d5d6638290db :: IO (BG.FunPtr (BG.CInt -> IO ()))
hs_bindgen_a976d5d6638290db =
  fmap BG.fromFFIType hs_bindgen_a976d5d6638290db_base

{-# NOINLINE foo #-}
{-| __C declaration:__ @foo@

    __defined at:__ @macros\/redeclaration\/type\/different_undef.h 4:6@

    __exported by:__ @macros\/redeclaration\/type\/different_undef.h@
-}
foo :: BG.FunPtr (BG.CInt -> IO ())
foo = BG.unsafePerformIO hs_bindgen_a976d5d6638290db

-- __unique:__ @test_macrosredeclarationtypediff_Example_get_bar@
foreign import ccall unsafe "hs_bindgen_daae2c5cfe1f98ac" hs_bindgen_daae2c5cfe1f98ac_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_macrosredeclarationtypediff_Example_get_bar@
hs_bindgen_daae2c5cfe1f98ac :: IO (BG.FunPtr (BG.CChar -> IO ()))
hs_bindgen_daae2c5cfe1f98ac =
  fmap BG.fromFFIType hs_bindgen_daae2c5cfe1f98ac_base

{-# NOINLINE bar #-}
{-| __C declaration:__ @bar@

    __defined at:__ @macros\/redeclaration\/type\/different_undef.h 7:6@

    __exported by:__ @macros\/redeclaration\/type\/different_undef.h@
-}
bar :: BG.FunPtr (BG.CChar -> IO ())
bar = BG.unsafePerformIO hs_bindgen_daae2c5cfe1f98ac
