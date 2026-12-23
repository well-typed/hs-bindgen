module HsBindgen.Eff (
    Eff     -- opaque
  , Support -- opaque
  , wrapEff
  , unwrapEff
  ) where

import Control.Monad.Reader (ReaderT (..))

import HsBindgen.Imports

{-------------------------------------------------------------------------------
  'Eff' monad

  We work mostly in @IO@, and limited by @MonadUnliftIO@,
  but sometimes we need more effects: @Eff@ wrapping @ReaderT r IO@
  pattern can mimic many other monads.

  NOTE: This is intentionally /not/ a member of 'MonadCatch'. We use 'Eff'
  primarily for folding, and exception handling in folding requires special
  care. See detailed discussion of 'foldWithHandler' in the @clang@ bindings.
-------------------------------------------------------------------------------}

newtype Eff m a = Eff (ReaderT (Support m) IO a)
  deriving newtype (
      Functor
    , Applicative
    , Monad
    , MonadIO
    , MonadUnliftIO
    )

getEff :: Eff m a -> ReaderT (Support m) IO a
getEff (Eff ma) = ma

wrapEff :: (Support m -> IO a) -> Eff m a
wrapEff = Eff . ReaderT

unwrapEff :: Eff m a -> Support m -> IO a
unwrapEff = runReaderT . getEff

-- | 'Control.Monad.Reader.ReaderT' argument required to support @m@
type family Support (m :: Star -> Star) :: Star
