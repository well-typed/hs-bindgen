{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.resample
    )
  where

import qualified HsBindgen.Runtime.ConstantArray as CA
import qualified HsBindgen.Runtime.IsArray as IsA
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/spec_examples.h>"
  , "void hs_bindgen_2311fa9c0d0d6d06 ("
  , "  int32_T *arg1,"
  , "  cint16_T arg2[30720000],"
  , "  int64_T arg3,"
  , "  int64_T arg4,"
  , "  cint16_T arg5[30720000]"
  , ")"
  , "{"
  , "  (resample)(arg1, arg2, arg3, arg4, arg5);"
  , "}"
  ]))

-- __unique:__ @test_edgecasesspec_examples_Example_Unsafe_resample@
foreign import ccall unsafe "hs_bindgen_2311fa9c0d0d6d06" hs_bindgen_2311fa9c0d0d6d06_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> BG.CLLong
  -> BG.CLLong
  -> BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_edgecasesspec_examples_Example_Unsafe_resample@
hs_bindgen_2311fa9c0d0d6d06 ::
     BG.Ptr Int32_T
  -> BG.Ptr (IsA.Elem (CA.ConstantArray 30720000 Cint16_T))
  -> Int64_T
  -> Int64_T
  -> BG.Ptr (IsA.Elem (CA.ConstantArray 30720000 Cint16_T))
  -> IO ()
hs_bindgen_2311fa9c0d0d6d06 =
  \x0 ->
    \x1 ->
      \x2 ->
        \x3 ->
          \x4 ->
            fmap BG.fromFFIType (hs_bindgen_2311fa9c0d0d6d06_base (BG.toFFIType x0) (BG.toFFIType x1) (BG.toFFIType x2) (BG.toFFIType x3) (BG.toFFIType x4))

{-| __C declaration:__ @resample@

    __defined at:__ @edge-cases\/spec_examples.h 31:6@

    __exported by:__ @edge-cases\/spec_examples.h@
-}
resample ::
     BG.Ptr Int32_T
     -- ^ __C declaration:__ @res_m_num_valid_samples@
  -> BG.Ptr (IsA.Elem (CA.ConstantArray 30720000 Cint16_T))
     -- ^ __C declaration:__ @res_m_iq_int@
  -> Int64_T
     -- ^ __C declaration:__ @res_m_old_rate@
  -> Int64_T
     -- ^ __C declaration:__ @res_m_new_rate@
  -> BG.Ptr (IsA.Elem (CA.ConstantArray 30720000 Cint16_T))
     -- ^ __C declaration:__ @res_m_iq_resampled_int@
  -> IO ()
resample = hs_bindgen_2311fa9c0d0d6d06
