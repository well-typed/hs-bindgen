{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Geometry.Canvas.Unsafe
    ( Geometry.Canvas.Unsafe.canvas_draw
    )
  where

import qualified Geometry.Shape
import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Geometry.Canvas
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <uses_without_including.h>"
  , "void hs_bindgen_af1dc14b542820d1 ("
  , "  struct canvas *arg1,"
  , "  struct shape const *arg2"
  , ")"
  , "{"
  , "  (canvas_draw)(arg1, arg2);"
  , "}"
  ]))

-- __unique:__ @test_librarywalkthroughuses_witho_Geometry.Canvas_Unsafe_canvas_draw@
foreign import ccall unsafe "hs_bindgen_af1dc14b542820d1" hs_bindgen_af1dc14b542820d1_base ::
     BG.Ptr BG.Void
  -> BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_librarywalkthroughuses_witho_Geometry.Canvas_Unsafe_canvas_draw@
hs_bindgen_af1dc14b542820d1 ::
     BG.Ptr Canvas
  -> PtrConst.PtrConst Geometry.Shape.Shape
  -> IO ()
hs_bindgen_af1dc14b542820d1 =
  \x0 ->
    \x1 ->
      fmap BG.fromFFIType (hs_bindgen_af1dc14b542820d1_base (BG.toFFIType x0) (BG.toFFIType x1))

{-| __C declaration:__ @canvas_draw@

    __defined at:__ @geometry\/canvas.h 15:6@

    __exported by:__ @uses_without_including.h@
-}
canvas_draw ::
     BG.Ptr Canvas
     -- ^ __C declaration:__ @canvas@
  -> PtrConst.PtrConst Geometry.Shape.Shape
     -- ^ __C declaration:__ @shape@
  -> IO ()
canvas_draw = hs_bindgen_af1dc14b542820d1
