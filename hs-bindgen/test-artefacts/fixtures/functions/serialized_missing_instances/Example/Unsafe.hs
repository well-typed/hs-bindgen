{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.tm_res
    , Example.Unsafe.complete_res
    , Example.Unsafe.complete_arg
    )
  where

import qualified HsBindgen.Runtime.LibC
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <functions/serialized_missing_instances.h>"
  , "void hs_bindgen_a692c3196b8e5437 ("
  , "  struct tm *arg1"
  , ")"
  , "{"
  , "  *arg1 = (tm_res)();"
  , "}"
  , "void hs_bindgen_b74ad9d752f679b2 ("
  , "  struct complete *arg1"
  , ")"
  , "{"
  , "  *arg1 = (complete_res)();"
  , "}"
  , "void hs_bindgen_344e761d4a69a9bb ("
  , "  struct complete *arg1"
  , ")"
  , "{"
  , "  (complete_arg)(*arg1);"
  , "}"
  ]))

-- __unique:__ @test_functionsserialized_missing_i_Example_Unsafe_tm_res@
foreign import ccall unsafe "hs_bindgen_a692c3196b8e5437" hs_bindgen_a692c3196b8e5437_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_functionsserialized_missing_i_Example_Unsafe_tm_res@
hs_bindgen_a692c3196b8e5437 ::
     BG.Ptr HsBindgen.Runtime.LibC.CTm
  -> IO ()
hs_bindgen_a692c3196b8e5437 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_a692c3196b8e5437_base (BG.toFFIType x0))

{-| __C declaration:__ @tm_res@

    __defined at:__ @functions\/serialized_missing_instances.h 27:11@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
tm_res :: IO HsBindgen.Runtime.LibC.CTm
tm_res =
  BG.allocaAndReadRaw (\res0 ->
                         hs_bindgen_a692c3196b8e5437 res0)

-- __unique:__ @test_functionsserialized_missing_i_Example_Unsafe_complete_res@
foreign import ccall unsafe "hs_bindgen_b74ad9d752f679b2" hs_bindgen_b74ad9d752f679b2_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_functionsserialized_missing_i_Example_Unsafe_complete_res@
hs_bindgen_b74ad9d752f679b2 ::
     BG.Ptr Complete
  -> IO ()
hs_bindgen_b74ad9d752f679b2 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_b74ad9d752f679b2_base (BG.toFFIType x0))

{-| __C declaration:__ @complete_res@

    __defined at:__ @functions\/serialized_missing_instances.h 35:17@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
complete_res :: IO Complete
complete_res =
  BG.allocaAndReadRaw (\res0 ->
                         hs_bindgen_b74ad9d752f679b2 res0)

-- __unique:__ @test_functionsserialized_missing_i_Example_Unsafe_complete_arg@
foreign import ccall unsafe "hs_bindgen_344e761d4a69a9bb" hs_bindgen_344e761d4a69a9bb_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_functionsserialized_missing_i_Example_Unsafe_complete_arg@
hs_bindgen_344e761d4a69a9bb ::
     BG.Ptr Complete
  -> IO ()
hs_bindgen_344e761d4a69a9bb =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_344e761d4a69a9bb_base (BG.toFFIType x0))

{-| __C declaration:__ @complete_arg@

    __defined at:__ @functions\/serialized_missing_instances.h 36:6@

    __exported by:__ @functions\/serialized_missing_instances.h@
-}
complete_arg ::
     Complete
     -- ^ __C declaration:__ @x@
  -> IO ()
complete_arg =
  \x0 ->
    Marshal.with x0 (\x1 ->
                       hs_bindgen_344e761d4a69a9bb x1)
