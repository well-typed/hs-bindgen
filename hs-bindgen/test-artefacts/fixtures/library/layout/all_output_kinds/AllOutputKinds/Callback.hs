{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}

module AllOutputKinds.Callback where

import qualified AllOutputKinds.Cycle_b
import qualified HsBindgen.Runtime.Support as BG
import Prelude (IO, fmap)

-- __unique:__ @instance ToFunPtr (BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ())@
foreign import ccall safe "wrapper" hs_bindgen_78a3b90b4e92e9c9_base ::
     (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ())
  -> IO (BG.FunPtr (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ()))

-- __unique:__ @instance ToFunPtr (BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ())@
hs_bindgen_78a3b90b4e92e9c9 ::
     (BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ())
  -> IO (BG.FunPtr (BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ()))
hs_bindgen_78a3b90b4e92e9c9 =
  \fun0 ->
    fmap BG.castFunPtr (hs_bindgen_78a3b90b4e92e9c9_base (\x1 ->
                                                            \x2 ->
                                                              fmap BG.toFFIType (fun0 (BG.fromFFIType x1) (BG.fromFFIType x2))))

-- __unique:__ @instance FromFunPtr (BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ())@
foreign import ccall safe "dynamic" hs_bindgen_14c5177d93daed17_base ::
     BG.FunPtr (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ())
  -> BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ()

-- __unique:__ @instance FromFunPtr (BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ())@
hs_bindgen_14c5177d93daed17 ::
     BG.FunPtr (BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ())
  -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ()
hs_bindgen_14c5177d93daed17 =
  \funPtr0 ->
    \x1 ->
      \x2 ->
        fmap BG.fromFFIType (hs_bindgen_14c5177d93daed17_base (BG.castFunPtr funPtr0) (BG.toFFIType x1) (BG.toFFIType x2))

instance BG.ToFunPtr (BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ()) where

  toFunPtr = hs_bindgen_78a3b90b4e92e9c9

instance BG.FromFunPtr (BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> BG.Ptr AllOutputKinds.Cycle_b.Cycle_b -> IO ()) where

  fromFunPtr = hs_bindgen_14c5177d93daed17
