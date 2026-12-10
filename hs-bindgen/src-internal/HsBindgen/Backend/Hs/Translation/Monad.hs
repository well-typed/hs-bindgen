-- |
--
-- Intended for qualified import.
--
-- > import HsBindgen.Backend.Hs.Translation.Monad (HsM)
-- > import HsBindgen.Backend.Hs.Translation.Monad qualified as HsM
--
module HsBindgen.Backend.Hs.Translation.Monad (
    HsM
  , runHsM
  , Env(..)
  , initEnv
  ) where

import Control.Monad.Reader

import HsBindgen.Config.Prelims
import HsBindgen.Frontend.Pass.TranslateTypes.SugarInfo (SugarInfos)

newtype HsM a = HsM (Reader Env a)
  deriving newtype (Functor, Applicative, Monad)
  deriving newtype (MonadReader Env)

runHsM ::
     Env
  -> HsM a
  -> a
runHsM env (HsM m) = runReader m env

data Env = Env {
    uniqueId       :: UniqueId
  , baseModuleName :: BaseModuleName
  , sugars         :: SugarInfos
  }

initEnv ::
     UniqueId
  -> BaseModuleName
  -> SugarInfos
  -> Env
initEnv uniqueId baseModuleName sugars =
    Env {
        uniqueId       = uniqueId
      , baseModuleName = baseModuleName
      , sugars         = sugars
      }
