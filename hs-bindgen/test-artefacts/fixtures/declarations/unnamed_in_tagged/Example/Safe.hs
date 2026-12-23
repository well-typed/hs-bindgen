{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.f_field
    , Example.Safe.f_anon
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <declarations/unnamed_in_tagged.h>"
  , "void hs_bindgen_68f706ae2bec4d9f ("
  , "  struct fun_field *arg1"
  , ")"
  , "{"
  , "  *arg1 = (f_field)();"
  , "}"
  , "void hs_bindgen_de73c7008780059d ("
  , "  signed int arg1,"
  , "  struct fun_anon *arg2"
  , ")"
  , "{"
  , "  *arg2 = (f_anon)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_Safe_f_field@
foreign import ccall safe "hs_bindgen_68f706ae2bec4d9f" hs_bindgen_68f706ae2bec4d9f_base ::
     BG.Ptr ()
  -> IO ()

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_Safe_f_field@
hs_bindgen_68f706ae2bec4d9f ::
     BG.Ptr Fun_field
  -> IO ()
hs_bindgen_68f706ae2bec4d9f =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_68f706ae2bec4d9f_base (BG.toFFIType x0))

{-| __C declaration:__ @f_field@

    __defined at:__ @declarations\/unnamed_in_tagged.h 7:44@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
f_field :: IO Fun_field
f_field =
  BG.allocaAndReadRaw (\res0 ->
                         hs_bindgen_68f706ae2bec4d9f res0)

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_Safe_f_anon@
foreign import ccall safe "hs_bindgen_de73c7008780059d" hs_bindgen_de73c7008780059d_base ::
     BG.CInt
  -> BG.Ptr ()
  -> IO ()

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_Safe_f_anon@
hs_bindgen_de73c7008780059d ::
     BG.CInt
  -> BG.Ptr Fun_anon
  -> IO ()
hs_bindgen_de73c7008780059d =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_de73c7008780059d_base (BG.toFFIType x0) (BG.toFFIType x1))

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
                           hs_bindgen_de73c7008780059d x0 res1)
