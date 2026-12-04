{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.f
    , Example.Safe.g
    )
  where

import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <types/structs/block_field.h>"
  , "void hs_bindgen_2ee1fe0358f8da7d ("
  , "  struct S *arg1"
  , ")"
  , "{"
  , "  (f)(*arg1);"
  , "}"
  , "void hs_bindgen_6534033203a30ddd ("
  , "  struct T *arg1"
  , ")"
  , "{"
  , "  *arg1 = (g)();"
  , "}"
  ]))

-- __unique:__ @test_typesstructsblock_field_Example_Safe_f@
foreign import ccall safe "hs_bindgen_2ee1fe0358f8da7d" hs_bindgen_2ee1fe0358f8da7d_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_typesstructsblock_field_Example_Safe_f@
hs_bindgen_2ee1fe0358f8da7d ::
     BG.Ptr S
  -> IO ()
hs_bindgen_2ee1fe0358f8da7d =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_2ee1fe0358f8da7d_base (BG.toFFIType x0))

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
                       hs_bindgen_2ee1fe0358f8da7d s1)

-- __unique:__ @test_typesstructsblock_field_Example_Safe_g@
foreign import ccall safe "hs_bindgen_6534033203a30ddd" hs_bindgen_6534033203a30ddd_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_typesstructsblock_field_Example_Safe_g@
hs_bindgen_6534033203a30ddd ::
     BG.Ptr T
  -> IO ()
hs_bindgen_6534033203a30ddd =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_6534033203a30ddd_base (BG.toFFIType x0))

{-| __C declaration:__ @g@

    __defined at:__ @types\/structs\/block_field.h 17:10@

    __exported by:__ @types\/structs\/block_field.h@
-}
g :: IO T
g =
  BG.allocaAndReadRaw (\res0 ->
                         hs_bindgen_6534033203a30ddd res0)
