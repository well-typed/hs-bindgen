-- | Parse functions related to struct and union fields
module HsBindgen.Frontend.Pass.Parse.Decl.Field (
    regularFieldDecl
  , getFieldInfo
  ) where

import Control.Exception (try)
import Control.Monad.IO.Class (MonadIO, liftIO)

import Clang.Enum.Simple (fromSimpleEnum)
import Clang.HighLevel qualified as HighLevel
import Clang.LowLevel.Core (CXAvailabilityKind (..), CXCursor, CallFailed,
                            clang_Cursor_getOffsetOfField,
                            clang_Cursor_isBitField, clang_Type_getSizeOf,
                            clang_getCursorAvailability,
                            clang_getCursorDisplayName, clang_getCursorType,
                            clang_getFieldDeclBitWidth)

import HsBindgen.Frontend.Pass.Parse.Context (ParseCtx)
import HsBindgen.Frontend.Pass.Parse.Decl.Macro (getReparseInfo)
import HsBindgen.Frontend.Pass.Parse.IsPass (Parse)
import HsBindgen.Frontend.Pass.Parse.Monad.Decl (ParseDecl)
import HsBindgen.Frontend.Pass.Parse.Type (fromCXType)
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass (CommentNotAttached (..), InstancesNotResolved (..))

regularFieldDecl :: ParseCtx -> CXCursor -> ParseDecl (C.RegularField Parse)
regularFieldDecl ctx = \curr -> do
    info   <- getFieldInfo curr
    typ    <- fromCXType ctx =<< clang_getCursorType curr
    offset <- fromIntegral <$> clang_Cursor_getOffsetOfField curr
    width  <- getFieldWidth curr
    size   <- getFieldSize curr width
    availability <- getFieldAvailability curr
    ann    <- getReparseInfo curr
    pure C.RegularField{
        info      = info
      , typ       = typ
      , offset    = offset
      , width     = width
      , size      = size
      , availability = availability
      , accessors = InstancesNotResolved
      , ann       = ann
      }

getFieldWidth :: MonadIO m => CXCursor -> m (Maybe Int)
getFieldWidth = \curr -> do
    isBitField <- clang_Cursor_isBitField curr
    if isBitField
      then Just . fromIntegral <$> clang_getFieldDeclBitWidth curr
      else return Nothing

-- | Size of a field in bytes, if @sizeof@ accepts the field
getFieldSize :: MonadIO m => CXCursor -> Maybe Int -> m (Maybe Int)
getFieldSize curr = \case
    Just _bitWidth -> return Nothing
    Nothing        -> liftIO $ do
      res <- try @CallFailed $ clang_Type_getSizeOf =<< clang_getCursorType curr
      return $ either (const Nothing) (Just . fromIntegral) res

getFieldAvailability :: MonadIO m => CXCursor -> m C.FieldAvailability
getFieldAvailability = \curr -> do
    sAvailability <- clang_getCursorAvailability curr
    return $ case fromSimpleEnum sAvailability of
      Right CXAvailability_Available     -> C.FieldAvailable
      Right CXAvailability_Deprecated    -> C.FieldAvailable
      Right CXAvailability_NotAvailable  -> C.FieldUnavailable
      Right CXAvailability_NotAccessible -> C.FieldUnavailable
      -- A missing layout assertion is better than one that does not compile.
      Left _unknown                      -> C.FieldUnavailable

-- | Get field info from a cursor
--
-- Comments are filled in later by the 'EnrichComments' pass.
getFieldInfo :: MonadIO m => CXCursor -> m (C.FieldInfo Parse)
getFieldInfo = \curr -> do
    fieldLoc  <- fmap C.InHeader <$> HighLevel.clang_getCursorLocation' curr
    fieldName <- C.ScopedName <$> clang_getCursorDisplayName curr
    return C.FieldInfo {
        loc     = fieldLoc
      , name    = fieldName
      , comment = CommentNotAttached
      }
