-- | Parse functions related to struct and union members
module HsBindgen.Frontend.Pass.Parse.Decl.Members (
    ParseMembersResult (..)
  , parseMembersWith
  ) where

import Data.List.NonEmpty qualified as NE
import Data.Maybe (mapMaybe)

import Clang.Enum.Simple (fromSimpleEnum)
import Clang.HighLevel.Types (Fold, FoldException (exception), Next,
                              foldContinueWith, foldRecurseWith, foldTry)
import Clang.LowLevel.Core (CXCursor, CXCursorKind (CXCursor_FieldDecl), CXType,
                            clang_getCursorKind)

import HsBindgen.Frontend.Pass.Parse.Context (ExceptionInCtx (exception),
                                              ParseCtx)
import HsBindgen.Frontend.Pass.Parse.Decl.Field (regularFieldDecl)
import HsBindgen.Frontend.Pass.Parse.Decl.ImplicitFields qualified as IFields
import HsBindgen.Frontend.Pass.Parse.IsPass (Parse)
import HsBindgen.Frontend.Pass.Parse.Monad.Decl (ParseDecl)
import HsBindgen.Frontend.Pass.Parse.Msg (DelayedParseMsg (ParseImplicitFieldFailed, ParseNestedDeclsFailed),
                                          NestedDeclFailure (..))
import HsBindgen.Frontend.Pass.Parse.Result (ParseFailure (..),
                                             ParseResult (..),
                                             getParseResultMaybeDecl,
                                             parseResultId)
import HsBindgen.IR.C qualified as C
import HsBindgen.Macro.Type qualified as Macro

-- NOTE: this is a copy of 'HsBindgen.Frontend.Pass.Parse.Decl.Parser' for
-- internal use to prevent cyclic module dependencies
type Parser l = CXCursor -> ParseDecl (Next ParseDecl [ParseResult l Parse])

-- | The result of parsing the members of a struct\/union
data ParseMembersResult l = ParseMembersResult {
      -- | Nested object declarations (i.e., structs and unions)
      declMembers  :: [ParseResult l Parse]
      -- | Field declarations
      --
      -- Returns 'Left' if any nested struct\/union declarations or field
      -- declarations failed to be parsed. Returns 'Right' otherwise.
    , fieldMembers :: Either DelayedParseMsg [C.Field Parse]
    }

deriving stock instance (Macro.HasTypes l)
  => Show (ParseMembersResult l)

-- | Parse all members of a struct\/union
parseMembersWith ::
     -- | Type of the enclosing object
     CXType
  -> ParseCtx
     -- | How to parse a non-field declaration (e.g., a union or struct
     -- declaration)
  -> (ParseCtx -> Parser l)
     -- | How to continue with the result of parsing members
  -> (ParseMembersResult l -> ParseDecl a)
  -> ParseDecl (Next ParseDecl a)
parseMembersWith ty ctx parseObject k =
    foldRecurseWith (parseMember ctx parseObject) $ \xs -> do
      let declsPerMember = [ds | ParseMemberResultDecls ds <- xs]
          foldExceptions = [e  | ParseMemberResultFoldException e <- xs]
          fails          = concatMap memberFailure declsPerMember
          successes      = foldMap memberInputs xs
          -- Always return all nested declarations, regardless of their parse
          -- status. The @Select@ pass will handle deselecting declarations if
          -- necessary.
          declMembers    = concat declsPerMember
      if
        -- If any nested declarations failed to parse, then we can't parse the
        -- current declaration for fear of missing (implicit) fields.
        | Just fails' <- NE.nonEmpty fails
        -> k ParseMembersResult {
                declMembers = declMembers
              , fieldMembers = Left (ParseNestedDeclsFailed fails')
              }
        -- If any exceptions occurred during folding, only return the first one
        | Just foldExceptions' <- NE.nonEmpty foldExceptions
        -> k ParseMembersResult {
                declMembers = declMembers
              , fieldMembers = Left (NE.head foldExceptions').exception.exception
              }
        -- Local declarations inside structs\/unions that are not used by any
        -- fields result in implicit fields. Unfortunately, @libclang@ does
        -- not make these visible
        -- <https://github.com/llvm/llvm-project/issues/122257>. This matters,
        -- because we need the offsets of these implicit fields. For now we
        -- therefore only try to detect the situation and report an error when
        -- it happens. Hopefully this is anyway very rare.
        --
        -- Implicit fields might exist for fields of nested anonymous
        -- structs\/unions that failed to parse. At this point, we have already
        -- checked that there are no failed parses. So all nested anonymous
        -- structs\/unions were parsed successfully, and we can properly detect
        -- implicit fields using 'IFields.withImplicitFields'.
        | otherwise
        -> do -- From the regular members, derive implicit fields and include them in
              -- the list of members
              members <- IFields.withImplicitFields (IFields.EnclosingObject ty) successes
              k $ case members of
                -- Some implicit fields were not successfully detected. It is unsafe
                -- to return an incomplete list of implicit and regular fields, so we
                -- return a failure message instead.
                IFields.OutputFail exc ->
                  ParseMembersResult {
                      declMembers = declMembers
                    , fieldMembers = Left (ParseImplicitFieldFailed exc)
                    }
                IFields.OutputSuccess fields ->
                  ParseMembersResult {
                      declMembers = declMembers
                    , fieldMembers = Right fields
                    }

-- | The result of parsing a single member of a struct\/union
data ParseMemberResult l =
    ParseMemberResultFoldException (FoldException (ExceptionInCtx DelayedParseMsg))
  | ParseMemberResultDecls [ParseResult l Parse]
  | ParseMemberResultField (C.RegularField Parse)

-- | Parse successes, for detecting implicit fields
memberInputs :: ParseMemberResult l -> IFields.Inputs l
memberInputs = \case
    ParseMemberResultFoldException _ ->
      IFields.inputEmpty
    ParseMemberResultDecls ds ->
      foldMap IFields.inputDecl $ mapMaybe getParseResultMaybeDecl ds
    ParseMemberResultField x ->
      IFields.inputField x

-- | Failure of the member declaration itself
--
-- The struct and union parsers return the results of nested declarations before
-- their own. A failed nested declaration fails all enclosing declarations, so
-- the failure of the member accounts for those of its descendants.
memberFailure :: [ParseResult l Parse] -> [NestedDeclFailure]
memberFailure results =
    case NE.last <$> NE.nonEmpty results of
      Nothing     -> []
      Just member -> case (member, parseResultId member) of
        (ParseResultSuccess{}, _) ->
          []
        (_failure, C.PrelimDeclIdNamed name) ->
          [NestedNamedDeclFailed name]
        (ParseResultFailure failure, C.PrelimDeclIdUnnamed unnamedId) ->
          [NestedUnnamedDeclFailed unnamedId failure.msg]
        (ParseResultNotAttempted{}, C.PrelimDeclIdUnnamed unnamedId) ->
          [NestedUnnamedDeclUnavailable unnamedId]

-- | Parse a single member of a struct\/union
parseMember ::
     ParseCtx
     -- | How to parse a non-field declaration (e.g., a union or struct
     -- declaration)
  -> (ParseCtx -> Parser l)
  -> Fold ParseDecl (ParseMemberResult l)
parseMember ctx parseObject =
    fmap flatten $
    foldTry $ \curr -> do
      kind <- fromSimpleEnum <$> clang_getCursorKind curr
      case kind of
        Right CXCursor_FieldDecl -> do
          field <- regularFieldDecl ctx curr
          -- Field declarations can have struct\/union declarations as children in
          -- the clang AST; however, those are duplicates of declarations that
          -- appear elsewhere, so here we choose not to recurse.
          foldContinueWith $ ParseMemberResultField field
        _otherwise -> do
          fmap ParseMemberResultDecls <$> parseObject ctx curr
  where
    flatten ::
         Either (FoldException (ExceptionInCtx DelayedParseMsg)) (ParseMemberResult l)
      -> ParseMemberResult l
    flatten = \case
        Left e -> ParseMemberResultFoldException e
        Right x -> x
