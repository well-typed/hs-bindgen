-- | Parse functions related to struct and union members
module HsBindgen.Frontend.Pass.Parse.Decl.Members (
    parseMembersWith
  ) where

import Data.Bifunctor (first)
import Data.Either (partitionEithers)
import Data.List.NonEmpty (NonEmpty (..))
import Data.List.NonEmpty qualified as NE
import Data.Maybe (isJust)
import Data.Text qualified as Text

import Clang.Enum.Simple (fromSimpleEnum)
import Clang.HighLevel.Types (Fold, FoldException (exception), Next,
                              foldContinue, foldContinueWith, foldRecurseWith,
                              foldTry)
import Clang.LowLevel.Core (CXCursorKind (CXCursor_FieldDecl), CXType,
                            clang_getCursorKind)

import HsBindgen.Frontend.Pass.Parse.Context (ExceptionInCtx (exception),
                                              ParseCtx)
import HsBindgen.Frontend.Pass.Parse.Decl.Field (regularFieldDecl)
import HsBindgen.Frontend.Pass.Parse.Decl.ImplicitFields (Member (..))
import HsBindgen.Frontend.Pass.Parse.Decl.ImplicitFields qualified as IFields
import HsBindgen.Frontend.Pass.Parse.IsPass (Parse)
import HsBindgen.Frontend.Pass.Parse.Monad.Decl (ParseDecl, Parser, parseFail)
import HsBindgen.Frontend.Pass.Parse.Msg (DelayedParseMsg (ParseImplicitFieldFailed, ParseNestedDeclsFailed),
                                          NestedDeclFailure (..))
import HsBindgen.Frontend.Pass.Parse.Result (ParseFailure (..),
                                             ParseNotAttempted (..),
                                             ParseResult (..), ParseResultTree,
                                             ParseSuccess (..), parseResultTree,
                                             parseSucceed, rootResult)
import HsBindgen.IR.C qualified as C

-- | Parse a struct\/union by parsing all its members
--
-- The struct\/union itself fails if any of its members fails: we do not generate
-- bindings with missing fields.
parseMembersWith ::
     -- | Context of the struct\/union
     ParseCtx
     -- | Identifier of the struct\/union
  -> C.PrelimDeclId
  -> C.DeclInfo
     -- | Type of the struct\/union
  -> CXType
     -- | How to parse a member that is not a field: a nested declaration, but
     -- also, for example, an attribute or a static assertion
  -> Parser l
     -- | Construct the struct\/union from its regular and implicit fields, in
     -- source order and without padding
  -> ([C.Field Parse] -> C.Decl l Parse)
  -> ParseDecl (Next ParseDecl (ParseResultTree l))
parseMembersWith ctx declId info ty parseNonField mkDecl =
    foldRecurseWith (parseMember ctx parseNonField) $ \members -> do
      result <- case checkMembers members of
        Left failures ->
          parseFail ctx declId info $ membersFailedMsg failures
        Right parsed -> do
          -- All members parsed, as 'IFields.withImplicitFields' requires
          mFields <- IFields.withImplicitFields (IFields.EnclosingObject ty) parsed
          case mFields of
            Left  err    -> parseFail ctx declId info $ ParseImplicitFieldFailed err
            Right fields -> pure $ parseSucceed (mkDecl fields)
      -- Always return all nested declarations, regardless of their parse
      -- status: no other traversal returns them. The @Select@ pass will handle
      -- deselecting declarations if necessary.
      pure $ parseResultTree [tree | Right (MemberDecl tree) <- members] result

{-------------------------------------------------------------------------------
  Members
-------------------------------------------------------------------------------}

-- | Parse a single member of a struct\/union
--
-- 'Left' if parsing the member threw an exception. A 'MemberDecl' may have
-- failed to parse, too.
parseMember ::
     ParseCtx
     -- | How to parse a member that is not a field
  -> Parser l
  -> Fold ParseDecl (Either DelayedParseMsg (Member (ParseResultTree l)))
parseMember ctx parseNonField =
    fmap (first getMsg) $ foldTry $ \curr -> do
      kind <- fromSimpleEnum <$> clang_getCursorKind curr
      case kind of
        Right CXCursor_FieldDecl -> do
          field <- regularFieldDecl ctx curr
          -- Field declarations can have struct\/union declarations as children in
          -- the clang AST; however, those are duplicates of declarations that
          -- appear elsewhere, so here we choose not to recurse.
          if isPadding field
            then foldContinue
            else foldContinueWith $ MemberField field
        _otherwise ->
          fmap MemberDecl <$> parseNonField curr
  where
    getMsg :: FoldException (ExceptionInCtx DelayedParseMsg) -> DelayedParseMsg
    getMsg err = err.exception.exception

-- | Is this an unnamed bit-field?
--
-- An unnamed bit-field specifies padding: its width is that of the padding, or
-- zero to instruct the compiler to not pack any more fields into the current
-- storage unit.
isPadding :: C.RegularField Parse -> Bool
isPadding field = Text.null field.info.name.text && isJust field.width

{-------------------------------------------------------------------------------
  Failures
-------------------------------------------------------------------------------}

-- | Why a struct\/union fails because of one of its members
data MemberFailure =
    -- | A nested declaration has a parse result, but not a successful one
    NestedDeclFailed NestedDeclFailure
    -- | Parsing a field or nested declaration threw an exception, so there is no
    -- parse result
  | MemberException DelayedParseMsg

-- | All members if all of them parsed, or else all failures; in source order
checkMembers ::
     [Either DelayedParseMsg (Member (ParseResultTree l))]
  -> Either (NonEmpty MemberFailure) [Member (C.Decl l Parse)]
checkMembers members =
    case partitionEithers (map checkMember members) of
      ([]    , parsed)  -> Right parsed
      (f : fs, _parsed) -> Left (f :| fs)
  where
    checkMember ::
         Either DelayedParseMsg (Member (ParseResultTree l))
      -> Either MemberFailure (Member (C.Decl l Parse))
    checkMember = \case
        Left  msg    -> Left (MemberException msg)
        Right member -> first NestedDeclFailed $ traverse checkNestedDecl member

-- | The nested declaration itself, or its failure
--
-- Does not inspect the declarations nested in it.
checkNestedDecl ::
     ParseResultTree l
  -> Either NestedDeclFailure (C.Decl l Parse)
checkNestedDecl tree =
    case rootResult tree of
      ParseResultSuccess success ->
        Right success.decl
      ParseResultNotAttempted notAttempted -> Left $
        case notAttempted.id of
          C.PrelimDeclIdNamed   name      -> NestedNamedDeclFailed name
          C.PrelimDeclIdUnnamed unnamedId -> NestedUnnamedDeclUnavailable unnamedId
      ParseResultFailure failure -> Left $
        case failure.id of
          C.PrelimDeclIdNamed   name      -> NestedNamedDeclFailed name
          C.PrelimDeclIdUnnamed unnamedId -> NestedUnnamedDeclFailed unnamedId failure.msg

-- | The failure of a struct\/union, given those of its members
--
-- Reports all failed nested declarations or, if there are none, only the first
-- failure.
membersFailedMsg :: NonEmpty MemberFailure -> DelayedParseMsg
membersFailedMsg failures =
    case [failure | NestedDeclFailed failure <- NE.toList failures] of
      f : fs -> ParseNestedDeclsFailed (f :| fs)
      []     -> case NE.head failures of
        NestedDeclFailed failure -> ParseNestedDeclsFailed (NE.singleton failure)
        MemberException  msg     -> msg
