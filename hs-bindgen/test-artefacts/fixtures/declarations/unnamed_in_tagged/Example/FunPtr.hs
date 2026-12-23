{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.f_field
    , Example.FunPtr.f_anon
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <declarations/unnamed_in_tagged.h>"
  , "/* test_declarationsunnamed_in_tagged_Example_get_f_field */"
  , "__attribute__ ((const))"
  , "struct fun_field (*hs_bindgen_0a95a429d7e22371 (void)) (void)"
  , "{"
  , "  return &f_field;"
  , "}"
  , "/* test_declarationsunnamed_in_tagged_Example_get_f_anon */"
  , "__attribute__ ((const))"
  , "struct fun_anon (*hs_bindgen_28d773145e5b123b (void)) ("
  , "  signed int arg1"
  , ")"
  , "{"
  , "  return &f_anon;"
  , "}"
  ]))

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_get_f_field@
foreign import ccall unsafe "hs_bindgen_0a95a429d7e22371" hs_bindgen_0a95a429d7e22371_base ::
     IO (BG.FunPtr ())

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_get_f_field@
hs_bindgen_0a95a429d7e22371 :: IO (BG.FunPtr (IO Fun_field))
hs_bindgen_0a95a429d7e22371 =
  fmap BG.fromFFIType hs_bindgen_0a95a429d7e22371_base

{-# NOINLINE f_field #-}
{-| __C declaration:__ @f_field@

    __defined at:__ @declarations\/unnamed_in_tagged.h 7:44@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
f_field :: BG.FunPtr (IO Fun_field)
f_field =
  BG.unsafePerformIO hs_bindgen_0a95a429d7e22371

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_get_f_anon@
foreign import ccall unsafe "hs_bindgen_28d773145e5b123b" hs_bindgen_28d773145e5b123b_base ::
     IO (BG.FunPtr ())

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_get_f_anon@
hs_bindgen_28d773145e5b123b :: IO (BG.FunPtr (BG.CInt -> IO Fun_anon))
hs_bindgen_28d773145e5b123b =
  fmap BG.fromFFIType hs_bindgen_28d773145e5b123b_base

{-# NOINLINE f_anon #-}
{-| __C declaration:__ @f_anon@

    __defined at:__ @declarations\/unnamed_in_tagged.h 8:47@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
f_anon :: BG.FunPtr (BG.CInt -> IO Fun_anon)
f_anon =
  BG.unsafePerformIO hs_bindgen_28d773145e5b123b
