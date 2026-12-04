{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}

module ExternalCallbacks.Callback where

import qualified ExternalCallbacks.Handlers
import qualified GeneratedSpecs.Same_header
import qualified HsBindgen.Runtime.Support as BG
import Prelude (IO, fmap)

-- __unique:__ @instance ToFunPtr (BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ())@
foreign import ccall safe "wrapper" hs_bindgen_3854dd8c57873539_base ::
     (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ())
  -> IO (BG.FunPtr (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ()))

-- __unique:__ @instance ToFunPtr (BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ())@
hs_bindgen_3854dd8c57873539 ::
     (BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ())
  -> IO (BG.FunPtr (BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ()))
hs_bindgen_3854dd8c57873539 =
  \fun0 ->
    fmap BG.castFunPtr (hs_bindgen_3854dd8c57873539_base (\x1 ->
                                                            \x2 ->
                                                              fmap BG.toFFIType (fun0 (BG.fromFFIType x1) (BG.fromFFIType x2))))

-- __unique:__ @instance FromFunPtr (BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ())@
foreign import ccall safe "dynamic" hs_bindgen_60917db5d1d671af_base ::
     BG.FunPtr (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ())
  -> BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ()

-- __unique:__ @instance FromFunPtr (BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ())@
hs_bindgen_60917db5d1d671af ::
     BG.FunPtr (BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ())
  -> BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ()
hs_bindgen_60917db5d1d671af =
  \funPtr0 ->
    \x1 ->
      \x2 ->
        fmap BG.fromFFIType (hs_bindgen_60917db5d1d671af_base (BG.castFunPtr funPtr0) (BG.toFFIType x1) (BG.toFFIType x2))

instance BG.ToFunPtr (BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ()) where

  toFunPtr = hs_bindgen_3854dd8c57873539

instance BG.FromFunPtr (BG.Ptr ExternalCallbacks.Handlers.Handlers -> BG.Ptr GeneratedSpecs.Same_header.Same_header -> IO ()) where

  fromFunPtr = hs_bindgen_60917db5d1d671af
