{-# LANGUAGE ForeignFunctionInterface #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_HADDOCK prune #-}

module Example.FunPtr
    ( Example.FunPtr.foo
    , Example.FunPtr.bar
    , Example.FunPtr.baz
    , Example.FunPtr.quux
    , Example.FunPtr.a_foo
    , Example.FunPtr.a_bar
    , Example.FunPtr.a_baz
    , Example.FunPtr.a_quux
    , Example.FunPtr.b_foo
    , Example.FunPtr.b_bar
    , Example.FunPtr.b_baz
    , Example.FunPtr.b_quux
    )
  where

import qualified HsBindgen.Runtime.PtrConst as PtrConst
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CAPI
import qualified M
import Example
import Prelude (IO, fmap)

$(HsBindgen.Runtime.Support.CAPI.addCSource (HsBindgen.Runtime.Support.CAPI.unlines
  [ "#include <edge-cases/void_types_external.h>"
  , "/* test_edgecasesvoid_types_external_Example_get_foo */"
  , "__attribute__ ((const))"
  , "void (*hs_bindgen_377e1cab65eeb4b1 (void)) ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return &foo;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_bar */"
  , "__attribute__ ((const))"
  , "void *(*hs_bindgen_ffd866f66683edb0 (void)) ("
  , "  void *arg1"
  , ")"
  , "{"
  , "  return &bar;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_baz */"
  , "__attribute__ ((const))"
  , "void const (*hs_bindgen_e229918f8cf28403 (void)) ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return &baz;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_quux */"
  , "__attribute__ ((const))"
  , "void const *(*hs_bindgen_3304a0cb6a449c68 (void)) ("
  , "  void const *arg1"
  , ")"
  , "{"
  , "  return &quux;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_a_foo */"
  , "__attribute__ ((const))"
  , "A (*hs_bindgen_84e86d5b2e2394a1 (void)) ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return &a_foo;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_a_bar */"
  , "__attribute__ ((const))"
  , "A *(*hs_bindgen_95a0825dc73d90d4 (void)) ("
  , "  A *arg1"
  , ")"
  , "{"
  , "  return &a_bar;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_a_baz */"
  , "__attribute__ ((const))"
  , "A const (*hs_bindgen_c26af37c08b014ed (void)) ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return &a_baz;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_a_quux */"
  , "__attribute__ ((const))"
  , "A const *(*hs_bindgen_93f0accebc2a1f6f (void)) ("
  , "  A const *arg1"
  , ")"
  , "{"
  , "  return &a_quux;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_b_foo */"
  , "__attribute__ ((const))"
  , "B (*hs_bindgen_249e436549d3d7ab (void)) ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return &b_foo;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_b_bar */"
  , "__attribute__ ((const))"
  , "B *(*hs_bindgen_2be723eeb9e42c1e (void)) ("
  , "  B *arg1"
  , ")"
  , "{"
  , "  return &b_bar;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_b_baz */"
  , "__attribute__ ((const))"
  , "B const (*hs_bindgen_97aee26719ca0e75 (void)) ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  return &b_baz;"
  , "}"
  , "/* test_edgecasesvoid_types_external_Example_get_b_quux */"
  , "__attribute__ ((const))"
  , "B const *(*hs_bindgen_6e079437ddad4702 (void)) ("
  , "  B const *arg1"
  , ")"
  , "{"
  , "  return &b_quux;"
  , "}"
  ]))

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_foo@
foreign import ccall unsafe "hs_bindgen_377e1cab65eeb4b1" hs_bindgen_377e1cab65eeb4b1_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_foo@
hs_bindgen_377e1cab65eeb4b1 :: IO (BG.FunPtr (BG.Ptr () -> IO ()))
hs_bindgen_377e1cab65eeb4b1 =
  fmap BG.fromFFIType hs_bindgen_377e1cab65eeb4b1_base

{-# NOINLINE foo #-}
{-| __C declaration:__ @foo@

    __defined at:__ @edge-cases\/void_types_external.h 3:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
foo :: BG.FunPtr (BG.Ptr () -> IO ())
foo = BG.unsafePerformIO hs_bindgen_377e1cab65eeb4b1

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_bar@
foreign import ccall unsafe "hs_bindgen_ffd866f66683edb0" hs_bindgen_ffd866f66683edb0_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_bar@
hs_bindgen_ffd866f66683edb0 :: IO (BG.FunPtr (BG.Ptr () -> IO (BG.Ptr ())))
hs_bindgen_ffd866f66683edb0 =
  fmap BG.fromFFIType hs_bindgen_ffd866f66683edb0_base

{-# NOINLINE bar #-}
{-| __C declaration:__ @bar@

    __defined at:__ @edge-cases\/void_types_external.h 4:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
bar :: BG.FunPtr (BG.Ptr () -> IO (BG.Ptr ()))
bar = BG.unsafePerformIO hs_bindgen_ffd866f66683edb0

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_baz@
foreign import ccall unsafe "hs_bindgen_e229918f8cf28403" hs_bindgen_e229918f8cf28403_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_baz@
hs_bindgen_e229918f8cf28403 :: IO (BG.FunPtr (PtrConst.PtrConst () -> IO ()))
hs_bindgen_e229918f8cf28403 =
  fmap BG.fromFFIType hs_bindgen_e229918f8cf28403_base

{-# NOINLINE baz #-}
{-| __C declaration:__ @baz@

    __defined at:__ @edge-cases\/void_types_external.h 5:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
baz :: BG.FunPtr (PtrConst.PtrConst () -> IO ())
baz = BG.unsafePerformIO hs_bindgen_e229918f8cf28403

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_quux@
foreign import ccall unsafe "hs_bindgen_3304a0cb6a449c68" hs_bindgen_3304a0cb6a449c68_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_quux@
hs_bindgen_3304a0cb6a449c68 :: IO (BG.FunPtr (PtrConst.PtrConst () -> IO (PtrConst.PtrConst ())))
hs_bindgen_3304a0cb6a449c68 =
  fmap BG.fromFFIType hs_bindgen_3304a0cb6a449c68_base

{-# NOINLINE quux #-}
{-| __C declaration:__ @quux@

    __defined at:__ @edge-cases\/void_types_external.h 6:21@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
quux :: BG.FunPtr (PtrConst.PtrConst () -> IO (PtrConst.PtrConst ()))
quux = BG.unsafePerformIO hs_bindgen_3304a0cb6a449c68

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_foo@
foreign import ccall unsafe "hs_bindgen_84e86d5b2e2394a1" hs_bindgen_84e86d5b2e2394a1_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_foo@
hs_bindgen_84e86d5b2e2394a1 :: IO (BG.FunPtr (BG.Ptr M.A -> IO M.A))
hs_bindgen_84e86d5b2e2394a1 =
  fmap BG.fromFFIType hs_bindgen_84e86d5b2e2394a1_base

{-# NOINLINE a_foo #-}
{-| __C declaration:__ @a_foo@

    __defined at:__ @edge-cases\/void_types_external.h 12:17@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_foo :: BG.FunPtr (BG.Ptr M.A -> IO M.A)
a_foo =
  BG.unsafePerformIO hs_bindgen_84e86d5b2e2394a1

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_bar@
foreign import ccall unsafe "hs_bindgen_95a0825dc73d90d4" hs_bindgen_95a0825dc73d90d4_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_bar@
hs_bindgen_95a0825dc73d90d4 :: IO (BG.FunPtr (BG.Ptr M.A -> IO (BG.Ptr M.A)))
hs_bindgen_95a0825dc73d90d4 =
  fmap BG.fromFFIType hs_bindgen_95a0825dc73d90d4_base

{-# NOINLINE a_bar #-}
{-| __C declaration:__ @a_bar@

    __defined at:__ @edge-cases\/void_types_external.h 13:17@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_bar :: BG.FunPtr (BG.Ptr M.A -> IO (BG.Ptr M.A))
a_bar =
  BG.unsafePerformIO hs_bindgen_95a0825dc73d90d4

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_baz@
foreign import ccall unsafe "hs_bindgen_c26af37c08b014ed" hs_bindgen_c26af37c08b014ed_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_baz@
hs_bindgen_c26af37c08b014ed :: IO (BG.FunPtr (PtrConst.PtrConst M.A -> IO M.A))
hs_bindgen_c26af37c08b014ed =
  fmap BG.fromFFIType hs_bindgen_c26af37c08b014ed_base

{-# NOINLINE a_baz #-}
{-| __C declaration:__ @a_baz@

    __defined at:__ @edge-cases\/void_types_external.h 14:17@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_baz :: BG.FunPtr (PtrConst.PtrConst M.A -> IO M.A)
a_baz =
  BG.unsafePerformIO hs_bindgen_c26af37c08b014ed

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_quux@
foreign import ccall unsafe "hs_bindgen_93f0accebc2a1f6f" hs_bindgen_93f0accebc2a1f6f_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_a_quux@
hs_bindgen_93f0accebc2a1f6f :: IO (BG.FunPtr (PtrConst.PtrConst M.A -> IO (PtrConst.PtrConst M.A)))
hs_bindgen_93f0accebc2a1f6f =
  fmap BG.fromFFIType hs_bindgen_93f0accebc2a1f6f_base

{-# NOINLINE a_quux #-}
{-| __C declaration:__ @a_quux@

    __defined at:__ @edge-cases\/void_types_external.h 15:17@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
a_quux :: BG.FunPtr (PtrConst.PtrConst M.A -> IO (PtrConst.PtrConst M.A))
a_quux =
  BG.unsafePerformIO hs_bindgen_93f0accebc2a1f6f

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_foo@
foreign import ccall unsafe "hs_bindgen_249e436549d3d7ab" hs_bindgen_249e436549d3d7ab_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_foo@
hs_bindgen_249e436549d3d7ab :: IO (BG.FunPtr (BG.Ptr B -> IO B))
hs_bindgen_249e436549d3d7ab =
  fmap BG.fromFFIType hs_bindgen_249e436549d3d7ab_base

{-# NOINLINE b_foo #-}
{-| __C declaration:__ @b_foo@

    __defined at:__ @edge-cases\/void_types_external.h 21:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_foo :: BG.FunPtr (BG.Ptr B -> IO B)
b_foo =
  BG.unsafePerformIO hs_bindgen_249e436549d3d7ab

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_bar@
foreign import ccall unsafe "hs_bindgen_2be723eeb9e42c1e" hs_bindgen_2be723eeb9e42c1e_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_bar@
hs_bindgen_2be723eeb9e42c1e :: IO (BG.FunPtr (BG.Ptr B -> IO (BG.Ptr B)))
hs_bindgen_2be723eeb9e42c1e =
  fmap BG.fromFFIType hs_bindgen_2be723eeb9e42c1e_base

{-# NOINLINE b_bar #-}
{-| __C declaration:__ @b_bar@

    __defined at:__ @edge-cases\/void_types_external.h 22:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_bar :: BG.FunPtr (BG.Ptr B -> IO (BG.Ptr B))
b_bar =
  BG.unsafePerformIO hs_bindgen_2be723eeb9e42c1e

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_baz@
foreign import ccall unsafe "hs_bindgen_97aee26719ca0e75" hs_bindgen_97aee26719ca0e75_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_baz@
hs_bindgen_97aee26719ca0e75 :: IO (BG.FunPtr (PtrConst.PtrConst B -> IO B))
hs_bindgen_97aee26719ca0e75 =
  fmap BG.fromFFIType hs_bindgen_97aee26719ca0e75_base

{-# NOINLINE b_baz #-}
{-| __C declaration:__ @b_baz@

    __defined at:__ @edge-cases\/void_types_external.h 23:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_baz :: BG.FunPtr (PtrConst.PtrConst B -> IO B)
b_baz =
  BG.unsafePerformIO hs_bindgen_97aee26719ca0e75

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_quux@
foreign import ccall unsafe "hs_bindgen_6e079437ddad4702" hs_bindgen_6e079437ddad4702_base ::
     IO (BG.FunPtr BG.Void)

-- __unique:__ @test_edgecasesvoid_types_external_Example_get_b_quux@
hs_bindgen_6e079437ddad4702 :: IO (BG.FunPtr (PtrConst.PtrConst B -> IO (PtrConst.PtrConst B)))
hs_bindgen_6e079437ddad4702 =
  fmap BG.fromFFIType hs_bindgen_6e079437ddad4702_base

{-# NOINLINE b_quux #-}
{-| __C declaration:__ @b_quux@

    __defined at:__ @edge-cases\/void_types_external.h 24:18@

    __exported by:__ @edge-cases\/void_types_external.h@
-}
b_quux :: BG.FunPtr (PtrConst.PtrConst B -> IO (PtrConst.PtrConst B))
b_quux =
  BG.unsafePerformIO hs_bindgen_6e079437ddad4702
