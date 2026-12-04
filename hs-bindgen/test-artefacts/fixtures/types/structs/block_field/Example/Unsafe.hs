{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.f
    , Example.Unsafe.g
    )
  where

import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/structs/block_field.h>"
  , "void hs_bindgen_07befec05d3e59de ("
  , "  struct S *arg1"
  , ")"
  , "{"
  , "  (f)(*arg1);"
  , "}"
  , "void hs_bindgen_aa787416b5571adf ("
  , "  struct T *arg1"
  , ")"
  , "{"
  , "  *arg1 = (g)();"
  , "}"
  ]))

-- __unique:__ @test_typesstructsblock_field_Example_Unsafe_f@
foreign import ccall unsafe "hs_bindgen_07befec05d3e59de" hs_bindgen_07befec05d3e59de_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_typesstructsblock_field_Example_Unsafe_f@
hs_bindgen_07befec05d3e59de ::
     BG.Ptr S
  -> IO ()
hs_bindgen_07befec05d3e59de =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_07befec05d3e59de_base (BG.toFFIType x0))

{-| __C declaration:__ @f@

    __defined at:__ @types\/structs\/block_field.h 16:6@

    __exported by:__ @types\/structs\/block_field.h@
-}
f ::
     S
     -- ^ __C declaration:__ @s@
  -> IO ()
f =
  \s0 ->
    Marshal.with s0 (\s1 ->
                       hs_bindgen_07befec05d3e59de s1)

-- __unique:__ @test_typesstructsblock_field_Example_Unsafe_g@
foreign import ccall unsafe "hs_bindgen_aa787416b5571adf" hs_bindgen_aa787416b5571adf_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_typesstructsblock_field_Example_Unsafe_g@
hs_bindgen_aa787416b5571adf ::
     BG.Ptr T
  -> IO ()
hs_bindgen_aa787416b5571adf =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_aa787416b5571adf_base (BG.toFFIType x0))

{-| __C declaration:__ @g@

    __defined at:__ @types\/structs\/block_field.h 17:10@

    __exported by:__ @types\/structs\/block_field.h@
-}
g :: IO T
g =
  BG.allocaAndReadRaw (\res0 ->
                         hs_bindgen_aa787416b5571adf res0)
