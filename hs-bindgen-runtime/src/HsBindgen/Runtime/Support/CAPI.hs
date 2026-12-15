{-# OPTIONS_HADDOCK hide #-}

-- We capitalize module names, but use camelCase/PascalCase in code:
--
-- - in types names:    CapiFoo, FooCapiBar
-- - in variable names: capiFoo, fooCapiBar
module HsBindgen.Runtime.Support.CAPI (
    addCSource
  , allocaAndReadRaw
    -- * Auxiliary
  , Data.List.unlines
) where

import Data.List qualified
import Data.Proxy (Proxy (Proxy))
import Foreign (Ptr, allocaBytesAligned)
import Language.Haskell.TH (DecsQ)
import Language.Haskell.TH.Syntax (ForeignSrcLang (LangC), addForeignSource)

import HsBindgen.Runtime.Marshal (ReadRaw (readRaw), StaticSize (..))

addCSource :: String -> DecsQ
addCSource src = do
    addForeignSource LangC src
    return []

-- | Allocate aligned local memory, call a function that writes a value to it,
-- and read the value
--
-- The reading counterpart of 'HsBindgen.Runtime.Marshal.with'.
allocaAndReadRaw :: forall a.
     (StaticSize a, ReadRaw a)
  => (Ptr a -> IO ())
  -> IO a
allocaAndReadRaw k = allocaBytesAligned size align $ \ptr -> k ptr >> readRaw ptr
  where
    size, align :: Int
    size  = staticSizeOf    @a Proxy
    align = staticAlignment @a Proxy
