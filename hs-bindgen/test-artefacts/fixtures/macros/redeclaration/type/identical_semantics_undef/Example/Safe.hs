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
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <macros/redeclaration/type/identical_semantics_undef.h>"
  , "void hs_bindgen_17c8d5a76723653e ("
  , "  T arg1"
  , ")"
  , "{"
  , "  (foo)(arg1);"
  , "}"
  , "void hs_bindgen_17351829622ead8c ("
  , "  T arg1"
  , ")"
  , "{"
  , "  (bar)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_macrosredeclarationtypeiden_Example_Safe_foo@
foreign import ccall safe "hs_bindgen_17c8d5a76723653e" hs_bindgen_17c8d5a76723653e_base ::
     BG.CInt
  -> IO ()

-- __unique:__ @test_macrosredeclarationtypeiden_Example_Safe_foo@
hs_bindgen_17c8d5a76723653e ::
     T
  -> IO ()
hs_bindgen_17c8d5a76723653e =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_17c8d5a76723653e_base (BG.toFFIType x0))

{-| __C declaration:__ @foo@

    __defined at:__ @macros\/redeclaration\/type\/identical_semantics_undef.h 4:6@

    __exported by:__ @macros\/redeclaration\/type\/identical_semantics_undef.h@
-}
foo ::
     T
     -- ^ __C declaration:__ @x@
  -> IO ()
foo = hs_bindgen_17c8d5a76723653e

-- __unique:__ @test_macrosredeclarationtypeiden_Example_Safe_bar@
foreign import ccall safe "hs_bindgen_17351829622ead8c" hs_bindgen_17351829622ead8c_base ::
     BG.CInt
  -> IO ()

-- __unique:__ @test_macrosredeclarationtypeiden_Example_Safe_bar@
hs_bindgen_17351829622ead8c ::
     T
  -> IO ()
hs_bindgen_17351829622ead8c =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_17351829622ead8c_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @macros\/redeclaration\/type\/identical_semantics_undef.h 7:6@

    __exported by:__ @macros\/redeclaration\/type\/identical_semantics_undef.h@
-}
bar ::
     T
     -- ^ __C declaration:__ @x@
  -> IO ()
bar = hs_bindgen_17351829622ead8c
