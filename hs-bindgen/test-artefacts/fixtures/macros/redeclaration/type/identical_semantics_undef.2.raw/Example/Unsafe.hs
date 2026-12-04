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
  [ "#include <macros/redeclaration/type/identical_semantics_undef.h>"
  , "void hs_bindgen_8d198a075620a90c ("
  , "  signed int arg1"
  , ")"
  , "{"
  , "  (foo)(arg1);"
  , "}"
  , "void hs_bindgen_2632531a6cf7b27b ("
  , "  signed int arg1"
  , ")"
  , "{"
  , "  (bar)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_macrosredeclarationtypeiden_Example_Unsafe_foo@
foreign import ccall unsafe "hs_bindgen_8d198a075620a90c" hs_bindgen_8d198a075620a90c_base ::
     BG.CInt
  -> IO ()

-- __unique:__ @test_macrosredeclarationtypeiden_Example_Unsafe_foo@
hs_bindgen_8d198a075620a90c ::
     BG.CInt
  -> IO ()
hs_bindgen_8d198a075620a90c =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_8d198a075620a90c_base (BG.toFFIType x0))

{-| __C declaration:__ @foo@

    __defined at:__ @macros\/redeclaration\/type\/identical_semantics_undef.h 4:6@

    __exported by:__ @macros\/redeclaration\/type\/identical_semantics_undef.h@
-}
foo ::
     BG.CInt
     -- ^ __C declaration:__ @x@
  -> IO ()
foo = hs_bindgen_8d198a075620a90c

-- __unique:__ @test_macrosredeclarationtypeiden_Example_Unsafe_bar@
foreign import ccall unsafe "hs_bindgen_2632531a6cf7b27b" hs_bindgen_2632531a6cf7b27b_base ::
     BG.CInt
  -> IO ()

-- __unique:__ @test_macrosredeclarationtypeiden_Example_Unsafe_bar@
hs_bindgen_2632531a6cf7b27b ::
     BG.CInt
  -> IO ()
hs_bindgen_2632531a6cf7b27b =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_2632531a6cf7b27b_base (BG.toFFIType x0))

{-| __C declaration:__ @bar@

    __defined at:__ @macros\/redeclaration\/type\/identical_semantics_undef.h 7:6@

    __exported by:__ @macros\/redeclaration\/type\/identical_semantics_undef.h@
-}
bar ::
     BG.CInt
     -- ^ __C declaration:__ @x@
  -> IO ()
bar = hs_bindgen_2632531a6cf7b27b
