{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.foo
    , Example.Unsafe.bar
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <macros/redeclaration/type/different_undef.h>"
  , "void hs_bindgen_c8af374a11669061 ("
  , "  signed int arg1"
  , ")"
  , "{"
  , "  (foo)(arg1);"
  , "}"
  , "void hs_bindgen_16d1916b19aff123 ("
  , "  char arg1"
  , ")"
  , "{"
  , "  (bar)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_macrosredeclarationtypediff_Example_Unsafe_foo@
foreign import ccall unsafe "hs_bindgen_c8af374a11669061" hs_bindgen_c8af374a11669061_base ::
     BG.CInt
  -> IO ()

-- __unique:__ @test_macrosredeclarationtypediff_Example_Unsafe_foo@
hs_bindgen_c8af374a11669061 ::
     BG.CInt
  -> IO ()
hs_bindgen_c8af374a11669061 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_c8af374a11669061_base (BG.toFFIType x0))

{-| __C declaration:__ @foo@

    __defined at:__ @macros\/redeclaration\/type\/different_undef.h 4:6@

    __exported by:__ @macros\/redeclaration\/type\/different_undef.h@
-}
foo ::
     BG.CInt
     -- ^ __C declaration:__ @x@
  -> IO ()
foo = hs_bindgen_c8af374a11669061

-- __unique:__ @test_macrosredeclarationtypediff_Example_Unsafe_bar@
foreign import ccall unsafe "hs_bindgen_16d1916b19aff123" hs_bindgen_16d1916b19aff123_base ::
     BG.CChar
  -> IO ()

-- __unique:__ @test_macrosredeclarationtypediff_Example_Unsafe_bar@
hs_bindgen_16d1916b19aff123 ::
     BG.CChar
  -> IO ()
hs_bindgen_16d1916b19aff123 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_16d1916b19aff123_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @macros\/redeclaration\/type\/different_undef.h 7:6@

    __exported by:__ @macros\/redeclaration\/type\/different_undef.h@
-}
bar ::
     BG.CChar
     -- ^ __C declaration:__ @x@
  -> IO ()
bar = hs_bindgen_16d1916b19aff123
