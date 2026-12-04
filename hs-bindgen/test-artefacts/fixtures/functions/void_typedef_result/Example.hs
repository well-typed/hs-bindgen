{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE NoImplicitPrelude #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

module Example
    ( Example.V(..)
    )
  where

import qualified HsBindgen.Runtime.HasCField as HasCField
import qualified HsBindgen.Runtime.Marshal as Marshal
import qualified HsBindgen.Runtime.Support as BG
import qualified HsBindgen.Runtime.Support.CompatHasField as BG.CompatHasField
import Prelude (Eq, Ord, Read, Show, type (~))

{-| __C declaration:__ @V@

    __defined at:__ @functions\/void_typedef_result.h 3:14@

    __exported by:__ @functions\/void_typedef_result.h@
-}
newtype V = V
  { unwrapV :: ()
  }
  deriving stock (Eq, BG.Generic, Ord, Read, Show)
  deriving newtype
    ( BG.HasFFIType
    , Marshal.ReadRaw
    , Marshal.StaticSize
    , BG.Storable
    , Marshal.WriteRaw
    )

instance (ty ~ ()) => BG.CompatHasField.HasField "unwrapV" V ty where

  hasField =
    \x0 ->
      (\y1 -> V {unwrapV = y1}, BG.getField @"unwrapV" x0)

instance (ty ~ ()) => BG.HasField "unwrapV" (BG.Ptr V) (BG.Ptr ty) where

  getField = HasCField.fromPtr (BG.Proxy @"unwrapV")

instance HasCField.HasCField V "unwrapV" where

  type CFieldType V "unwrapV" = ()

  offset# = \_ -> \_ -> 0
