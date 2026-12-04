{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}

module TypedefAndRawCallbacks.Callback where

import qualified HsBindgen.Runtime.Support as BG
import qualified TypedefAndRawCallbacks.Raw_callbacks
import Prelude (IO, fmap)

-- __unique:__ @instance ToFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ())@
foreign import ccall safe "wrapper" hs_bindgen_fd8d2d55a19ca20c_base ::
     (BG.Ptr BG.Void -> IO ())
  -> IO (BG.FunPtr (BG.Ptr BG.Void -> IO ()))

-- __unique:__ @instance ToFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ())@
hs_bindgen_fd8d2d55a19ca20c ::
     (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ())
  -> IO (BG.FunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ()))
hs_bindgen_fd8d2d55a19ca20c =
  \fun0 ->
    fmap BG.castFunPtr (hs_bindgen_fd8d2d55a19ca20c_base (\x1 ->
                                                            fmap BG.toFFIType (fun0 (BG.fromFFIType x1))))

-- __unique:__ @instance FromFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ())@
foreign import ccall safe "dynamic" hs_bindgen_04d461784ab83850_base ::
     BG.FunPtr (BG.Ptr BG.Void -> IO ())
  -> BG.Ptr BG.Void -> IO ()

-- __unique:__ @instance FromFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ())@
hs_bindgen_04d461784ab83850 ::
     BG.FunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ())
  -> BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ()
hs_bindgen_04d461784ab83850 =
  \funPtr0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_04d461784ab83850_base (BG.castFunPtr funPtr0) (BG.toFFIType x1))

instance BG.ToFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ()) where

  toFunPtr = hs_bindgen_fd8d2d55a19ca20c

instance BG.FromFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> IO ()) where

  fromFunPtr = hs_bindgen_04d461784ab83850

-- __unique:__ @instance ToFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ())@
foreign import ccall safe "wrapper" hs_bindgen_0ca8c047b5b7c8af_base ::
     (BG.Ptr BG.Void -> BG.CInt -> IO ())
  -> IO (BG.FunPtr (BG.Ptr BG.Void -> BG.CInt -> IO ()))

-- __unique:__ @instance ToFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ())@
hs_bindgen_0ca8c047b5b7c8af ::
     (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ())
  -> IO (BG.FunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ()))
hs_bindgen_0ca8c047b5b7c8af =
  \fun0 ->
    fmap BG.castFunPtr (hs_bindgen_0ca8c047b5b7c8af_base (\x1 ->
                                                            \x2 ->
                                                              fmap BG.toFFIType (fun0 (BG.fromFFIType x1) (BG.fromFFIType x2))))

-- __unique:__ @instance FromFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ())@
foreign import ccall safe "dynamic" hs_bindgen_fa15f17bed42a445_base ::
     BG.FunPtr (BG.Ptr BG.Void -> BG.CInt -> IO ())
  -> BG.Ptr BG.Void -> BG.CInt -> IO ()

-- __unique:__ @instance FromFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ())@
hs_bindgen_fa15f17bed42a445 ::
     BG.FunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ())
  -> BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ()
hs_bindgen_fa15f17bed42a445 =
  \funPtr0 ->
    \x1 ->
      \x2 ->
        fmap BG.fromFFIType (hs_bindgen_fa15f17bed42a445_base (BG.castFunPtr funPtr0) (BG.toFFIType x1) (BG.toFFIType x2))

instance BG.ToFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ()) where

  toFunPtr = hs_bindgen_0ca8c047b5b7c8af

instance BG.FromFunPtr (BG.Ptr TypedefAndRawCallbacks.Raw_callbacks.Loop -> BG.CInt -> IO ()) where

  fromFunPtr = hs_bindgen_fa15f17bed42a445
