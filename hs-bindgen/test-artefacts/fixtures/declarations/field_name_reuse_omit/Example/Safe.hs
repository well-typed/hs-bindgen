{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoFieldSelectors #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.bar
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <declarations/field_name_reuse_omit.h>"
  , "void hs_bindgen_1a3fb33e9aadacd9 (void)"
  , "{"
  , "  (bar)();"
  , "}"
  ]))

-- __unique:__ @test_declarationsfield_name_reuse__Example_Safe_bar@
foreign import ccall safe "hs_bindgen_1a3fb33e9aadacd9" hs_bindgen_1a3fb33e9aadacd9_base ::
     IO ()

-- __unique:__ @test_declarationsfield_name_reuse__Example_Safe_bar@
hs_bindgen_1a3fb33e9aadacd9 :: IO ()
hs_bindgen_1a3fb33e9aadacd9 =
  fmap BG.fromFFIType hs_bindgen_1a3fb33e9aadacd9_base

{-| __C declaration:__ @bar@

    __defined at:__ @declarations\/field_name_reuse_omit.h 28:6@

    __exported by:__ @declarations\/field_name_reuse_omit.h@
-}
bar :: IO ()
bar = hs_bindgen_1a3fb33e9aadacd9
