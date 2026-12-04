{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.Safe
    ( Example.Safe.foo
    , Example.Safe.fooA
    , Example.Safe.fooB
    , Example.Safe.fooC
    , Example.Safe.fooD
    , Example.Safe.fooE
    )
  where

import qualified HsBindgen.Runtime.IsArray as IsA
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import qualified M
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <binding-specs/fun_arg/macro/array_known_size.h>"
  , "void hs_bindgen_2a6ef3a515232132 ("
  , "  MyArray arg1"
  , ")"
  , "{"
  , "  (foo)(arg1);"
  , "}"
  , "void hs_bindgen_4449a68917cbc499 ("
  , "  A arg1"
  , ")"
  , "{"
  , "  (fooA)(arg1);"
  , "}"
  , "void hs_bindgen_05766199d1b077bb ("
  , "  B arg1"
  , ")"
  , "{"
  , "  (fooB)(arg1);"
  , "}"
  , "void hs_bindgen_adeb3a183d6676ee ("
  , "  C arg1"
  , ")"
  , "{"
  , "  (fooC)(arg1);"
  , "}"
  , "void hs_bindgen_e9321a5f27f4381e ("
  , "  D arg1"
  , ")"
  , "{"
  , "  (fooD)(arg1);"
  , "}"
  , "void hs_bindgen_257d56ad8cb31970 ("
  , "  E arg1"
  , ")"
  , "{"
  , "  (fooE)(arg1);"
  , "}"
  ]))

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_foo@
foreign import ccall safe "hs_bindgen_2a6ef3a515232132" hs_bindgen_2a6ef3a515232132_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_foo@
hs_bindgen_2a6ef3a515232132 ::
     BG.Ptr (IsA.Elem MyArray)
  -> IO ()
hs_bindgen_2a6ef3a515232132 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_2a6ef3a515232132_base (BG.toFFIType x0))

{-| __C declaration:__ @foo@

    __defined at:__ @binding-specs\/fun_arg\/macro\/array_known_size.h 6:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/array_known_size.h@
-}
foo ::
     BG.Ptr (IsA.Elem MyArray)
     -- ^ __C declaration:__ @x@
  -> IO ()
foo = hs_bindgen_2a6ef3a515232132

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooA@
foreign import ccall safe "hs_bindgen_4449a68917cbc499" hs_bindgen_4449a68917cbc499_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooA@
hs_bindgen_4449a68917cbc499 ::
     BG.Ptr (IsA.Elem A)
  -> IO ()
hs_bindgen_4449a68917cbc499 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_4449a68917cbc499_base (BG.toFFIType x0))

{-| __C declaration:__ @fooA@

    __defined at:__ @binding-specs\/fun_arg\/macro\/array_known_size.h 12:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/array_known_size.h@
-}
fooA ::
     BG.Ptr (IsA.Elem A)
     -- ^ __C declaration:__ @x@
  -> IO ()
fooA = hs_bindgen_4449a68917cbc499

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooB@
foreign import ccall safe "hs_bindgen_05766199d1b077bb" hs_bindgen_05766199d1b077bb_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooB@
hs_bindgen_05766199d1b077bb ::
     BG.Ptr (IsA.Elem B)
  -> IO ()
hs_bindgen_05766199d1b077bb =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_05766199d1b077bb_base (BG.toFFIType x0))

{-| __C declaration:__ @fooB@

    __defined at:__ @binding-specs\/fun_arg\/macro\/array_known_size.h 13:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/array_known_size.h@
-}
fooB ::
     BG.Ptr (IsA.Elem B)
     -- ^ __C declaration:__ @x@
  -> IO ()
fooB = hs_bindgen_05766199d1b077bb

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooC@
foreign import ccall safe "hs_bindgen_adeb3a183d6676ee" hs_bindgen_adeb3a183d6676ee_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooC@
hs_bindgen_adeb3a183d6676ee ::
     BG.Ptr (IsA.Elem M.C)
  -> IO ()
hs_bindgen_adeb3a183d6676ee =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_adeb3a183d6676ee_base (BG.toFFIType x0))

{-| __C declaration:__ @fooC@

    __defined at:__ @binding-specs\/fun_arg\/macro\/array_known_size.h 33:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/array_known_size.h@
-}
fooC ::
     BG.Ptr (IsA.Elem M.C)
     -- ^ __C declaration:__ @x@
  -> IO ()
fooC = hs_bindgen_adeb3a183d6676ee

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooD@
foreign import ccall safe "hs_bindgen_e9321a5f27f4381e" hs_bindgen_e9321a5f27f4381e_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooD@
hs_bindgen_e9321a5f27f4381e ::
     BG.Ptr (IsA.Elem M.D)
  -> IO ()
hs_bindgen_e9321a5f27f4381e =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_e9321a5f27f4381e_base (BG.toFFIType x0))

{-| __C declaration:__ @fooD@

    __defined at:__ @binding-specs\/fun_arg\/macro\/array_known_size.h 34:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/array_known_size.h@
-}
fooD ::
     BG.Ptr (IsA.Elem M.D)
     -- ^ __C declaration:__ @x@
  -> IO ()
fooD = hs_bindgen_e9321a5f27f4381e

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooE@
foreign import ccall safe "hs_bindgen_257d56ad8cb31970" hs_bindgen_257d56ad8cb31970_base ::
     BG.Ptr BG.Void
  -> IO ()

-- __unique:__ @test_bindingspecsfun_argmacroar_Example_Safe_fooE@
hs_bindgen_257d56ad8cb31970 ::
     BG.Ptr (IsA.Elem E)
  -> IO ()
hs_bindgen_257d56ad8cb31970 =
  \x0 ->
    fmap BG.fromFFIType (hs_bindgen_257d56ad8cb31970_base (BG.toFFIType x0))

{-| __C declaration:__ @fooE@

    __defined at:__ @binding-specs\/fun_arg\/macro\/array_known_size.h 35:6@

    __exported by:__ @binding-specs\/fun_arg\/macro\/array_known_size.h@
-}
fooE ::
     BG.Ptr (IsA.Elem E)
     -- ^ __C declaration:__ @x@
  -> IO ()
fooE = hs_bindgen_257d56ad8cb31970
