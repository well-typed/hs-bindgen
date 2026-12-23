{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Unsafe
    ( Example.Unsafe.use_same_name
    , Example.Unsafe.use_lowered_same_name
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/typedefs/squashed_alignment.h>"
  , "void hs_bindgen_e4a505635a9f293a ("
  , "  struct same_name *arg1"
  , ")"
  , "{"
  , "  (use_same_name)(arg1);"
  , "}"
  , "void hs_bindgen_d4ee3e9d485de044 ("
  , "  struct lowered_same_name *arg1"
  , ")"
  , "{"
  , "  (use_lowered_same_name)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_typestypedefssquashed_alignm_Example_Unsafe_use_same_name@
foreign import ccall unsafe "hs_bindgen_e4a505635a9f293a" hs_bindgen_e4a505635a9f293a_base ::
     BG.Ptr ()
  -> IO ()

-- __unique:__ @test_typestypedefssquashed_alignm_Example_Unsafe_use_same_name@
hs_bindgen_e4a505635a9f293a ::
     BG.Ptr Same_name
  -> IO ()
hs_bindgen_e4a505635a9f293a =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_e4a505635a9f293a_base (BG.toFFIType x0))

{-| __C declaration:__ @use_same_name@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 13:6@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
use_same_name ::
     BG.Ptr Same_name
     -- ^ __C declaration:__ @x@
  -> IO ()
use_same_name = hs_bindgen_e4a505635a9f293a

-- __unique:__ @test_typestypedefssquashed_alignm_Example_Unsafe_use_lowered_same_name@
foreign import ccall unsafe "hs_bindgen_d4ee3e9d485de044" hs_bindgen_d4ee3e9d485de044_base ::
     BG.Ptr ()
  -> IO ()

-- __unique:__ @test_typestypedefssquashed_alignm_Example_Unsafe_use_lowered_same_name@
hs_bindgen_d4ee3e9d485de044 ::
     BG.Ptr Lowered_same_name
  -> IO ()
hs_bindgen_d4ee3e9d485de044 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_d4ee3e9d485de044_base (BG.toFFIType x0))

{-| __C declaration:__ @use_lowered_same_name@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 29:6@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
use_lowered_same_name ::
     BG.Ptr Lowered_same_name
     -- ^ __C declaration:__ @x@
  -> IO ()
use_lowered_same_name = hs_bindgen_d4ee3e9d485de044
