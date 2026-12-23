{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.use_same_name
    , Example.Safe.use_lowered_same_name
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/typedefs/squashed_alignment.h>"
  , "void hs_bindgen_ea8174f76515e97f ("
  , "  struct same_name *arg1"
  , ")"
  , "{"
  , "  (use_same_name)(arg1);"
  , "}"
  , "void hs_bindgen_5ff400a46d13b1a7 ("
  , "  struct lowered_same_name *arg1"
  , ")"
  , "{"
  , "  (use_lowered_same_name)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_typestypedefssquashed_alignm_Example_Safe_use_same_name@
foreign import ccall safe "hs_bindgen_ea8174f76515e97f" hs_bindgen_ea8174f76515e97f_base ::
     BG.Ptr ()
  -> IO ()

-- __unique:__ @test_typestypedefssquashed_alignm_Example_Safe_use_same_name@
hs_bindgen_ea8174f76515e97f ::
     BG.Ptr Same_name
  -> IO ()
hs_bindgen_ea8174f76515e97f =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_ea8174f76515e97f_base (BG.toFFIType x0))

{-| __C declaration:__ @use_same_name@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 13:6@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
use_same_name ::
     BG.Ptr Same_name
     -- ^ __C declaration:__ @x@
  -> IO ()
use_same_name = hs_bindgen_ea8174f76515e97f

-- __unique:__ @test_typestypedefssquashed_alignm_Example_Safe_use_lowered_same_name@
foreign import ccall safe "hs_bindgen_5ff400a46d13b1a7" hs_bindgen_5ff400a46d13b1a7_base ::
     BG.Ptr ()
  -> IO ()

-- __unique:__ @test_typestypedefssquashed_alignm_Example_Safe_use_lowered_same_name@
hs_bindgen_5ff400a46d13b1a7 ::
     BG.Ptr Lowered_same_name
  -> IO ()
hs_bindgen_5ff400a46d13b1a7 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_5ff400a46d13b1a7_base (BG.toFFIType x0))

{-| __C declaration:__ @use_lowered_same_name@

    __defined at:__ @types\/typedefs\/squashed_alignment.h 29:6@

    __exported by:__ @types\/typedefs\/squashed_alignment.h@
-}
use_lowered_same_name ::
     BG.Ptr Lowered_same_name
     -- ^ __C declaration:__ @x@
  -> IO ()
use_lowered_same_name = hs_bindgen_5ff400a46d13b1a7
