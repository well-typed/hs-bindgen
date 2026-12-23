{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.f_field
    , Example.Unsafe.f_anon
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <declarations/unnamed_in_tagged.h>"
  , "void hs_bindgen_a97d9b8c032ef2db ("
  , "  struct fun_field *arg1"
  , ")"
  , "{"
  , "  *arg1 = (f_field)();"
  , "}"
  , "void hs_bindgen_f3e697971deada64 ("
  , "  signed int arg1,"
  , "  struct fun_anon *arg2"
  , ")"
  , "{"
  , "  *arg2 = (f_anon)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_Unsafe_f_field@
foreign import ccall unsafe "hs_bindgen_a97d9b8c032ef2db" hs_bindgen_a97d9b8c032ef2db_base ::
     BG.Ptr ()
  -> IO ()

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_Unsafe_f_field@
hs_bindgen_a97d9b8c032ef2db ::
     BG.Ptr Fun_field
  -> IO ()
hs_bindgen_a97d9b8c032ef2db =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_a97d9b8c032ef2db_base (BG.toFFIType x0))

{-| __C declaration:__ @f_field@

    __defined at:__ @declarations\/unnamed_in_tagged.h 7:44@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
f_field :: IO Fun_field
f_field =
  BG.allocaAndReadRaw (\res0 ->
                         hs_bindgen_a97d9b8c032ef2db res0)

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_Unsafe_f_anon@
foreign import ccall unsafe "hs_bindgen_f3e697971deada64" hs_bindgen_f3e697971deada64_base ::
     BG.CInt
  -> BG.Ptr ()
  -> IO ()

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_Unsafe_f_anon@
hs_bindgen_f3e697971deada64 ::
     BG.CInt
  -> BG.Ptr Fun_anon
  -> IO ()
hs_bindgen_f3e697971deada64 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_f3e697971deada64_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @f_anon@

    __defined at:__ @declarations\/unnamed_in_tagged.h 8:47@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
f_anon ::
     BG.CInt
     -- ^ __C declaration:__ @x@
  -> IO Fun_anon
f_anon =
  \x0 ->
    BG.allocaAndReadRaw (\res1 ->
                           hs_bindgen_f3e697971deada64 x0 res1)
