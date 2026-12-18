{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.foo
    , Example.Safe.bar
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <macros/redeclaration/type/different_undef.h>"
  , "void hs_bindgen_9e6b4e8abee970b4 ("
  , "  signed int arg1"
  , ")"
  , "{"
  , "  (foo)(arg1);"
  , "}"
  , "void hs_bindgen_b22732ea9f910754 ("
  , "  char arg1"
  , ")"
  , "{"
  , "  (bar)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_macrosredeclarationtypediff_Example_Safe_foo@
foreign import ccall safe "hs_bindgen_9e6b4e8abee970b4" hs_bindgen_9e6b4e8abee970b4_base ::
     BG.CInt
  -> IO ()

-- __unique:__ @test_macrosredeclarationtypediff_Example_Safe_foo@
hs_bindgen_9e6b4e8abee970b4 ::
     BG.CInt
  -> IO ()
hs_bindgen_9e6b4e8abee970b4 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_9e6b4e8abee970b4_base (BG.toFFIType x0))

{-| __C declaration:__ @foo@

    __defined at:__ @macros\/redeclaration\/type\/different_undef.h 4:6@

    __exported by:__ @macros\/redeclaration\/type\/different_undef.h@
-}
foo ::
     BG.CInt
     -- ^ __C declaration:__ @x@
  -> IO ()
foo = hs_bindgen_9e6b4e8abee970b4

-- __unique:__ @test_macrosredeclarationtypediff_Example_Safe_bar@
foreign import ccall safe "hs_bindgen_b22732ea9f910754" hs_bindgen_b22732ea9f910754_base ::
     BG.CChar
  -> IO ()

-- __unique:__ @test_macrosredeclarationtypediff_Example_Safe_bar@
hs_bindgen_b22732ea9f910754 ::
     BG.CChar
  -> IO ()
hs_bindgen_b22732ea9f910754 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_b22732ea9f910754_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @macros\/redeclaration\/type\/different_undef.h 7:6@

    __exported by:__ @macros\/redeclaration\/type\/different_undef.h@
-}
bar ::
     BG.CChar
     -- ^ __C declaration:__ @x@
  -> IO ()
bar = hs_bindgen_b22732ea9f910754
