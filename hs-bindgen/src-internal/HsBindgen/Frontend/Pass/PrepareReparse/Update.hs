-- | Updater for 'ReparseInfo' after preprocessing
--
-- This module is intended to be imported unqualified. It is also intended to
-- only be imported from within the "HsBindgen.Frontend.Pass.PrepareReparse"
-- module hierarchy.
--
-- > import HsBindgen.Frontend.Pass.PrepareReparse.Update
--
module HsBindgen.Frontend.Pass.PrepareReparse.Update (
    UpdateMode (..)
  , update
  ) where

import Prelude hiding (lex, print)

import Control.Monad (forM_)
import Control.Monad.Reader (MonadReader (ask), ReaderT (..))
import Control.Monad.State (MonadState, State, modify, runState)
import Data.Bifunctor (bimap)
import Data.Kind
import Data.List.NonEmpty (NonEmpty ((:|)))
import Data.List.NonEmpty qualified as NE
import Data.Map.Lazy qualified as Map

import Clang.HighLevel.Types qualified as Clang

import HsBindgen.Errors
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.DelayedMsg
import HsBindgen.Frontend.Pass.ApplyMacroFallback.IsPass
import HsBindgen.Frontend.Pass.Parse.IsPass
import HsBindgen.Frontend.Pass.PrepareReparse.AST
import HsBindgen.Frontend.Pass.PrepareReparse.Flatten
import HsBindgen.Frontend.Pass.PrepareReparse.IsPass
import HsBindgen.Frontend.Pass.PrepareReparse.IsPass.Msg
import HsBindgen.Frontend.Pass.PrepareReparse.Simplifier
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports (Identity (..), Map, mapMaybe)
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass
import HsBindgen.Macro.Analysis.Ambiguity
import HsBindgen.Macro.Analysis.Ambiguity.Types (Ambiguity, Name)
import HsBindgen.Macro.Flip
import HsBindgen.Macro.Syntax (MacroInvocation)

{-------------------------------------------------------------------------------
  Top-level
-------------------------------------------------------------------------------}

data UpdateMode =
    UpdateOnlyFlatten
    -- | The preprocessed targets, all of them for each tag
  | UpdatePreprocessAndFlatten (Map Tag (NonEmpty Decl))

update ::
     forall l.
     UpdateMode
  -> C.TranslationUnit l ApplyMacroFallback
  -> C.TranslationUnit l PrepareReparse
update mode unit = unit{
      C.db = runIdentity $
        DeclDB.traverseActiveWithMsgs DeclDB.AnyOrder (Identity . step) unit.db
    }
  where
    step :: C.Decl l ApplyMacroFallback -> DeclDB.Step l PrepareReparse
    step decl = DeclDB.Step{
          result = DeclDB.Advanced decl'
        , msgs   = map DelayedPrepareReparse msgs
        }
      where
        (decl', msgs) = runM env $ updateIt () decl

    env :: Env
    env = Env{
        updateMode  = mode
      , ambiguityOf = (`DeclDB.lookupAmbiguity` unit.db)
      }

{-------------------------------------------------------------------------------
  Update: class
-------------------------------------------------------------------------------}

class Update a where
  type Ctx a :: Type
  type Ctx a = C.DeclId
  updateIt :: Ctx a -> a ApplyMacroFallback -> M (a PrepareReparse)

{-------------------------------------------------------------------------------
  Update: monad
-------------------------------------------------------------------------------}

-- | Run the monad
--
-- Delayed trace messages are returned in the order they were recorded
runM :: Env -> M a -> (a, [DelayedPrepareReparseMsg])
runM m (M k) = fmap (reverse . (.messages)) $ runState (runReaderT k m) (St [])

newtype M a = M (ReaderT Env (State St) a)
  deriving newtype (Functor, Applicative, Monad)

deriving newtype instance MonadReader Env M
deriving newtype instance MonadState St M

data Env = Env {
    updateMode  :: UpdateMode
  , ambiguityOf :: Name -> Ambiguity
  }

newtype St = St {
    -- | Delayed trace messages in reverse order that they were recorded
    messages :: [DelayedPrepareReparseMsg]
  }

{-------------------------------------------------------------------------------
  Update: instances
-------------------------------------------------------------------------------}

instance Update (C.Decl l) where
  type Ctx (C.Decl l) = ()
  updateIt _ decl = do
      kind' <- (updateIt decl.id) decl.kind
      pure $ C.coercePassDeclWith kind' decl.ann decl

instance Update (C.DeclKind l) where
  updateIt declId declKind = case declKind of
      C.DeclStruct struct          -> C.DeclStruct               <$> recurse struct
      C.DeclUnion union            -> C.DeclUnion                <$> recurse union
      C.DeclTypedef typedef        -> C.DeclTypedef              <$> recurse typedef
      C.DeclEnum enum              -> C.DeclEnum                 <$> recurse enum
      C.DeclUntaggedEnumConstant c -> C.DeclUntaggedEnumConstant <$> recurse c
      C.DeclOpaque               x -> C.DeclOpaque               <$> pure (coercePass x)
      C.DeclMacro macro            -> C.DeclMacro                <$> (flipM recurse) macro
      C.DeclFunction function      -> C.DeclFunction             <$> recurse function
      C.DeclGlobal global          -> C.DeclGlobal               <$> recurse global
    where
      recurse :: forall a.
           (Update a, Ctx a ~ C.DeclId)
        => a ApplyMacroFallback
        -> M (a PrepareReparse)
      recurse = updateIt declId

instance Update C.Struct where
  updateIt declId struct = do
      fields' <- mapM (updateIt declId) struct.fields
      flam' <- C.traverseFlamField (updateIt declId) struct.flam
      pure C.Struct {
          sizeof    = struct.sizeof
        , alignment = struct.alignment
        , fields    = fields'
        , flam      = flam'
        , instances = InstancesNotResolved
        , ann       = struct.ann
        }


instance Update C.Union where
  updateIt declId union = do
      fields' <- mapM (updateIt declId) union.fields
      pure C.Union {
          sizeof    = union.sizeof
        , alignment = union.alignment
        , fields    = fields'
        , instances = InstancesNotResolved
        , ann       = union.ann
        }

instance Update C.Field where
  updateIt declId = C.mapMField (updateIt declId) (updateIt declId)

instance Update C.RegularField where
  updateIt declId field = do
      ann' <- updateReparseInfo (fieldTag declId field.info) field.ann
      pure C.RegularField {
          info      = coercePass field.info
        , typ       = coercePass field.typ
        , offset    = field.offset
        , width     = field.width
        , size      = field.size
        , availability = field.availability
        , accessors = InstancesNotResolved
        , ann       = ann'
        }

instance Update C.ImplicitField where
  updateIt declId field = do
      indirect' <- mapM (updateIt declId) field.indirect
      pure C.ImplicitField {
          info      = coercePass field.info
        , typRef    = coercePass field.typRef
        , offset    = field.offset
        , indirect  = indirect'
        , accessors = InstancesNotResolved
        , ann       = field.ann
        }

instance Update C.IndirectField where
  updateIt declId field = do
      ann' <- updateReparseInfo (fieldTag declId field.info) field.ann
      pure C.IndirectField {
          info      = coercePass field.info
        , typ       = coercePass field.typ
        , offset    = field.offset
        , width     = field.width
        , size      = field.size
        , availability = field.availability
        , path      = fmap coercePass field.path
        , accessors = InstancesNotResolved
        , ann       = ann'
        }

instance Update C.Typedef where
  updateIt declId typedef = do
      ann' <- updateReparseInfo (typedefTag declId) typedef.ann
      pure C.Typedef {
          typ = coercePass typedef.typ
        , alignment = typedef.alignment
        , instances = InstancesNotResolved
        , ann = ann'
        }

instance Update C.Enum where
  updateIt _ enum = pure $ coercePass enum

instance Update C.UntaggedEnumConstant where
  updateIt _ constant = pure $ coercePass constant

instance Update (Flip TypecheckedMacro l) where
  updateIt _declId (Flip macro) = pure $ Flip $ coercePassParam macro

instance Update C.Function where
  updateIt declId function = do
      ann' <- updateReparseInfo (functionTag declId) function.ann
      pure C.Function {
          sig = bimap coercePass coercePass function.sig
        , attrs = function.attrs
        , ann = ann'
        }

instance Update C.Global where
  updateIt declId global = do
      ann' <- updateReparseInfo (variableTag declId) global.ann
      pure C.Global {
          typ = coercePass global.typ
        , instances = InstancesNotResolved
        , ann = ann'
        }

updateReparseInfo ::
     Tag
  -> ReparseInfo Tokens
  -> M (ReparseInfo FlatTokens)
updateReparseInfo tag@(Tag typ _) reparseInfo = do
    case reparseInfo of
      ReparseNotNeeded -> pure ReparseNotNeeded
      ReparseNeeded tokens macroInvs -> goReparseNeeded tokens macroInvs
  where
    goReparseNeeded :: Tokens -> NonEmpty MacroInvocation -> M (ReparseInfo FlatTokens)
    goReparseNeeded tokens macroInvs = do
        env <- ask
        case env.updateMode of
          UpdateOnlyFlatten -> pure fallback
          UpdatePreprocessAndFlatten preprocessedMap -> do
            forM_ failuresMay $ \failures ->
              addMessage (PrepareReparseMacroInvocationParseFailures failures)
            if all (isExpansionUnique env.ambiguityOf) parseResults then do
              case Map.lookup tag preprocessedMap of
                Nothing -> do
                  addMessage PrepareReparseNoPreprocessorOutput
                  pure fallback
                Just (Decl preppedTokens :| []) ->
                  pure $ ReparseNeeded (mkFlatTokens preppedTokens) macroInvs
                Just decls -> do
                  addMessage $
                    PrepareReparseDuplicateTag tag (length decls)
                  pure fallback
            else do
              addMessage $
                PrepareReparseExpansionNotUnique fallbackTokens.locStart fallbackTokens.flatten
              pure fallback
      where
        fallback :: ReparseInfo FlatTokens
        fallback = mkReparseNeeded fallbackTokens

        fallbackTokens :: FlatTokens
        fallbackTokens = mkFlatTokens $ case typ of
            Function -> flattenFunction tokens
            _        -> flattenDefault tokens

        mkReparseNeeded :: FlatTokens -> ReparseInfo FlatTokens
        mkReparseNeeded flatTokens = ReparseNeeded flatTokens macroInvs

        mkFlatTokens :: String -> FlatTokens
        mkFlatTokens flatten = FlatTokens {
              flatten = flatten
            , locStart = getLocation tokens
            }

        parseResults = fmap parseInvocation macroInvs
        failuresMay = NE.nonEmpty $ mapMaybe isFailure $ NE.toList parseResults

{-------------------------------------------------------------------------------
  Internal auxiliary
-------------------------------------------------------------------------------}

getLocation :: [Clang.Token Clang.SourcePath a] -> Clang.MultiLoc Clang.SourcePath
getLocation []    = panicPure "Unexpected empty list of tokens"
getLocation (t:_) = Clang.rangeStart $ Clang.tokenExtent t

addMessage :: DelayedPrepareReparseMsg -> M ()
addMessage msg = modify $ \st -> st {
      messages = msg : st.messages
    }
