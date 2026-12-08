{-# LANGUAGE NoImplicitPrelude #-}

module Example
    ( Example.a
    )
  where

import qualified HsBindgen.Runtime.Macro as Macro
import Prelude (String)

{-| __C declaration:__ @macro A@

    __defined at:__ @macros\/redeclaration\/value\/identical_undef.h 3:9@

    __exported by:__ @macros\/redeclaration\/value\/identical_undef.h@
-}
a :: Macro.Raw String
a = Macro.objectLike "A" ["5"]
