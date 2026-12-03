{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Example
    ( Example.S_Aux(..)
    , Example.S
    )
  where

import qualified HsBindgen.Runtime.FLAM as FLAM
import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Struct as Struct
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import Prelude ((<*>), Eq, Int, Show, pure, type (~))

{-| __C declaration:__ @struct S@

    __defined at:__ @edge-cases\/flam_global.h 4:8@

    __exported by:__ @edge-cases\/flam_global.h@
-}
data S_Aux = S
  { s_n :: BG.CInt
    {- ^ __C declaration:__ @n@

         __defined at:__ @edge-cases\/flam_global.h 4:16@

         __exported by:__ @edge-cases\/flam_global.h@
    -}
  }
  deriving stock (Eq, BG.Generic, Show)

instance Marshal.StaticSize S_Aux where

  staticSizeOf = \_ -> (4 :: Int)

  staticAlignment = \_ -> (4 :: Int)

instance Marshal.ReadRaw S_Aux where

  readRaw =
    \ptr0 ->
          pure S
      <*> HasCField.readRaw (BG.Proxy @"s_n") ptr0

instance Marshal.WriteRaw S_Aux where

  writeRaw =
    \ptr0 ->
      \s1 ->
        case s1 of
          S s_n2 ->
            HasCField.writeRaw (BG.Proxy @"s_n") ptr0 s_n2

deriving via Marshal.EquivStorable S_Aux instance BG.Storable S_Aux

deriving via Struct.IsStructViaReadRaw S_Aux instance Struct.IsStruct S_Aux

{-| __C declaration:__ @n@

    __defined at:__ @edge-cases\/flam_global.h 4:16@

    __exported by:__ @edge-cases\/flam_global.h@
-}
instance (ty ~ BG.CInt) => BG.CompatHasField.HasField "s_n" S_Aux ty where

  hasField =
    \x0 -> (\y1 -> S {s_n = y1}, BG.getField @"s_n" x0)

instance (ty ~ BG.CInt) => BG.HasField "s_n" (BG.Ptr S_Aux) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"s_n")

instance HasCField.HasCField S_Aux "s_n" where

  type CFieldType S_Aux "s_n" = BG.CInt

  offset# = \_ -> \_ -> 0

instance FLAM.Offset BG.CInt S_Aux where

  offset = \_proxy0 -> 4

{-| __C declaration:__ @struct S@

    __defined at:__ @edge-cases\/flam_global.h 4:8@

    __exported by:__ @edge-cases\/flam_global.h@
-}
type S = FLAM.WithFlam BG.CInt S_Aux
