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
import HsBindgen.Instances qualified as Inst

newtype HsM a = HsM (Reader Env a)
  deriving newtype (Functor, Applicative, Monad)
  deriving newtype (MonadReader Env)

runHsM ::
     Env
  -> HsM a
  -> a
runHsM env (HsM m) = runReader m env

data Env = Env {
    uniqueId           :: UniqueId
  , baseModuleName     :: BaseModuleName
  , supportedInstances :: Inst.SupportedInstances
  , sugars             :: SugarInfos
  }

initEnv ::
     UniqueId
  -> BaseModuleName
  -> Inst.SupportedInstances
  -> SugarInfos
  -> Env
initEnv uniqueId baseModuleName supportedInstances sugars =
    Env {
        uniqueId           = uniqueId
      , baseModuleName     = baseModuleName
      , supportedInstances = supportedInstances
      , sugars             = sugars
      }
