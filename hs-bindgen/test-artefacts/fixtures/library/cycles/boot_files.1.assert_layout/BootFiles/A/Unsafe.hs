{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module BootFiles.A.Unsafe
    ( BootFiles.A.Unsafe.a_new
    )
  where

import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import BootFiles.A
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <boot_files.h>"
  , "struct a *hs_bindgen_5dc15d79a807ded3 ("
  , "  enum a_enum arg1"
  , ")"
  , "{"
  , "  return (a_new)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_librarycyclesboot_files_1_as_BootFiles.A_Unsafe_a_new@
foreign import ccall unsafe "hs_bindgen_5dc15d79a807ded3" hs_bindgen_5dc15d79a807ded3_base ::
     BG.CUInt
  -> IO (BG.Ptr ())

-- __unique:__ @test_librarycyclesboot_files_1_as_BootFiles.A_Unsafe_a_new@
hs_bindgen_5dc15d79a807ded3 ::
     A_enum
  -> IO (BG.Ptr A)
hs_bindgen_5dc15d79a807ded3 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_5dc15d79a807ded3_base (BG.toFFIType x0))

{-| __C declaration:__ @a_new@

    __defined at:__ @a.h 19:11@

    __exported by:__ @boot_files.h@
-}
a_new ::
     A_enum
     -- ^ __C declaration:__ @e@
  -> IO (BG.Ptr A)
a_new = hs_bindgen_5dc15d79a807ded3
