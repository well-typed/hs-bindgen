{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Global
    ( Example.Global.v_field
    , Example.Global.v_anon
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <declarations/unnamed_in_tagged.h>"
  , "/* test_declarationsunnamed_in_tagged_Example_get_v_field */"
  , "__attribute__ ((const))"
  , "struct var_field *hs_bindgen_17e463b9dcd11c5b (void)"
  , "{"
  , "  return &v_field;"
  , "}"
  , "/* test_declarationsunnamed_in_tagged_Example_get_v_anon */"
  , "__attribute__ ((const))"
  , "struct var_anon *hs_bindgen_889d0488211c817b (void)"
  , "{"
  , "  return &v_anon;"
  , "}"
  ]))

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_get_v_field@
foreign import ccall unsafe "hs_bindgen_17e463b9dcd11c5b" hs_bindgen_17e463b9dcd11c5b_base ::
     IO (BG.Ptr ())

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_get_v_field@
hs_bindgen_17e463b9dcd11c5b :: IO (BG.Ptr Var_field)
hs_bindgen_17e463b9dcd11c5b =
  fmap BG.fromFFIType hs_bindgen_17e463b9dcd11c5b_base

{-# NOINLINE v_field #-}
{-| __C declaration:__ @v_field@

    __defined at:__ @declarations\/unnamed_in_tagged.h 5:51@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
v_field :: BG.Ptr Var_field
v_field =
  BG.unsafePerformIO hs_bindgen_17e463b9dcd11c5b

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_get_v_anon@
foreign import ccall unsafe "hs_bindgen_889d0488211c817b" hs_bindgen_889d0488211c817b_base ::
     IO (BG.Ptr ())

-- __unique:__ @test_declarationsunnamed_in_tagged_Example_get_v_anon@
hs_bindgen_889d0488211c817b :: IO (BG.Ptr Var_anon)
hs_bindgen_889d0488211c817b =
  fmap BG.fromFFIType hs_bindgen_889d0488211c817b_base

{-# NOINLINE v_anon #-}
{-| __C declaration:__ @v_anon@

    __defined at:__ @declarations\/unnamed_in_tagged.h 6:55@

    __exported by:__ @declarations\/unnamed_in_tagged.h@
-}
v_anon :: BG.Ptr Var_anon
v_anon =
  BG.unsafePerformIO hs_bindgen_889d0488211c817b
