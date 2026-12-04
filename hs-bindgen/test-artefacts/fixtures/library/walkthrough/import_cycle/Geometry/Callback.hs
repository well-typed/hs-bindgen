{-# OPTIONS_GHC -Wno-orphans #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}

module Geometry.Callback where

import qualified Geometry.Point
import qualified HsBindgen.Runtime.Support as BG
import Prelude (IO, fmap)

-- __unique:__ @instance ToFunPtr (BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ())@
foreign import ccall safe "wrapper" hs_bindgen_8a16639c3f80210d_base ::
     (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ())
  -> IO (BG.FunPtr (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ()))

-- __unique:__ @instance ToFunPtr (BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ())@
hs_bindgen_8a16639c3f80210d ::
     (BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ())
  -> IO (BG.FunPtr (BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ()))
hs_bindgen_8a16639c3f80210d =
  \fun0 ->
    fmap BG.castFunPtr (hs_bindgen_8a16639c3f80210d_base (\x1 ->
                                                            \x2 ->
                                                              fmap BG.toFFIType (fun0 (BG.fromFFIType x1) (BG.fromFFIType x2))))

-- __unique:__ @instance FromFunPtr (BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ())@
foreign import ccall safe "dynamic" hs_bindgen_af2f31bd19080456_base ::
     BG.FunPtr (BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ())
  -> BG.Ptr BG.Void -> BG.Ptr BG.Void -> IO ()

-- __unique:__ @instance FromFunPtr (BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ())@
hs_bindgen_af2f31bd19080456 ::
     BG.FunPtr (BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ())
  -> BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ()
hs_bindgen_af2f31bd19080456 =
  \funPtr0 ->
    \x1 ->
      \x2 ->
        fmap BG.fromFFIType (hs_bindgen_af2f31bd19080456_base (BG.castFunPtr funPtr0) (BG.toFFIType x1) (BG.toFFIType x2))

instance BG.ToFunPtr (BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ()) where

  toFunPtr = hs_bindgen_8a16639c3f80210d

instance BG.FromFunPtr (BG.Ptr Geometry.Point.Point -> BG.Ptr () -> IO ()) where

  fromFunPtr = hs_bindgen_af2f31bd19080456
