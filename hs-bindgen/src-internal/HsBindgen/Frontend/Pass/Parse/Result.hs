-- | Results from the parser proper
module HsBindgen.Frontend.Pass.Parse.Result (
    ParseResult(..)
  , ParseSuccess(..)
  , ParseNotAttempted(..)
  , NotAttemptedReason(..)
  , ParseFailure(..)
  , ParseResultTree(..)
  , flatten
    -- * Convenience constructors
  , parseSucceed
  , parseSucceedWith
  , parseNotAttempted
  , parseResultTree
    -- * Query
  , rootResult
  , parseResultId
  , parseResultInfo
  , getParseResultMaybeDecl
  ) where

import Data.List.NonEmpty qualified as NE
import Text.SimplePrettyPrint qualified as PP

import Clang.Enum.Simple
import Clang.LowLevel.Core

import HsBindgen.Frontend.Pass.Parse.IsPass (Parse)
import HsBindgen.Frontend.Pass.Parse.Msg
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass
import HsBindgen.Macro.Type qualified as Macro
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

-- | The parse result of a single declaration
--
-- NOTE: This does /NOT/ depend on the @Parse@ pass specifically: we transform
-- these results in the @FillUnnamedIds@ pass.
type ParseResult :: Star -> Pass -> Star
data ParseResult l p =
    ParseResultSuccess      (ParseSuccess l p)
    -- | We did not attempt to parse the declaration
  | ParseResultNotAttempted (ParseNotAttempted p)
  | ParseResultFailure      (ParseFailure p)
  deriving stock (Generic)

deriving stock instance ( IsPass p
                        , Macro.HasTypes l
                        ) => Show (ParseResult l p)

data ParseNotAttempted p = ParseNotAttempted{
      id     :: Id p
    , info   :: C.DeclInfo
    , reason :: NotAttemptedReason
    }
  deriving stock (Generic)

deriving stock instance IsPass p => Show (ParseNotAttempted p)

-- | Why we did not attempt to parse a declaration
data NotAttemptedReason =
    -- | Not available or not accessible
    PlatformUnavailable
    -- | @libclang@ reports an availability we do not know
  | UnknownAvailability (SimpleEnum CXAvailabilityKind)
  deriving stock (Show, Eq, Generic)

instance PrettyForTrace NotAttemptedReason where
  prettyForTrace = \case
    PlatformUnavailable ->
      "Declaration is 'unavailable' on this platform"
    UnknownAvailability simpleKind -> PP.hsep [
        "Unknown declaration cursor availability:"
      , PP.show simpleKind
      ]

data ParseFailure p = ParseFailure{
      id   :: Id p
    , info :: C.DeclInfo
    , msg  :: DelayedParseMsg
    }
  deriving stock (Generic)

deriving stock instance IsPass p => Show (ParseFailure p)

data ParseSuccess l p = ParseSuccess {
      decl             :: C.Decl l p
    , delayedParseMsgs :: [DelayedParseMsg]
    }
  deriving stock (Generic)

deriving stock instance (
    IsPass p
  , Macro.HasTypes l
  ) => Show (ParseSuccess l p)

-- | The parse result of a declaration, and those of the declarations nested in
--   it
--
-- See the invariant in "HsBindgen.Frontend.Pass.Parse".
data ParseResultTree l =
    -- | A declaration without nested declarations
    --
    -- This may be a struct or union, if all its members are fields.
    Leaf (ParseResult l Parse)
    -- | A declaration with nested declarations
  | Node
      -- | The nested declarations, each with its own nested results
      (NonEmpty (ParseResultTree l))
      -- | The result of the declaration itself
      (ParseResult l Parse)

deriving stock instance Macro.HasTypes l => Show (ParseResultTree l)

-- | All results in the tree, nested declarations first
flatten :: forall l. ParseResultTree l -> [ParseResult l Parse]
flatten tree = go tree []
  where
    go :: ParseResultTree l -> [ParseResult l Parse] -> [ParseResult l Parse]
    go (Leaf self)        acc = self : acc
    go (Node nested self) acc = foldr go (self : acc) nested

{-------------------------------------------------------------------------------
  Pretty-printing
-------------------------------------------------------------------------------}

instance PrettyForTrace (ParseSuccess l p) where
  prettyForTrace success =
      if null success.delayedParseMsgs then
        "Parse success"
      else
        PP.hang "Parse success with messages:" 2 $
          PP.vcat $
          map prettyForTrace success.delayedParseMsgs

{-------------------------------------------------------------------------------
  Convenience constructors
-------------------------------------------------------------------------------}

-- | Assemble a parse success
parseSucceed :: C.Decl l p -> ParseResult l p
parseSucceed = parseSucceedWith []

-- | Assemble a parse success with delayed parse messages
parseSucceedWith :: [DelayedParseMsg] -> C.Decl l p -> ParseResult l p
parseSucceedWith msgs decl = ParseResultSuccess ParseSuccess{
      decl             = decl
    , delayedParseMsgs = msgs
    }

-- | Assemble a parse result for a declaration we did not attempt to parse
parseNotAttempted ::
     NotAttemptedReason
  -> Id p
  -> C.DeclInfo
  -> ParseResult l p
parseNotAttempted reason declId info = ParseResultNotAttempted ParseNotAttempted{
      id     = declId
    , info   = info
    , reason = reason
    }

-- | Assemble a tree from the nested declarations, if any, and the result of the
--   declaration itself
parseResultTree ::
     [ParseResultTree l]
  -> ParseResult l Parse
  -> ParseResultTree l
parseResultTree = maybe Leaf Node . NE.nonEmpty

{-------------------------------------------------------------------------------
  Query
-------------------------------------------------------------------------------}

-- | The result of the declaration itself, without those nested in it
rootResult :: ParseResultTree l -> ParseResult l Parse
rootResult = \case
    Leaf self   -> self
    Node _ self -> self

parseResultId :: ParseResult l p -> Id p
parseResultId = \case
    ParseResultSuccess      success     -> success.decl.id
    ParseResultNotAttempted notAttempted -> notAttempted.id
    ParseResultFailure      failure     -> failure.id

parseResultInfo :: ParseResult l p -> C.DeclInfo
parseResultInfo = \case
    ParseResultSuccess      success     -> success.decl.info
    ParseResultNotAttempted notAttempted -> notAttempted.info
    ParseResultFailure      failure     -> failure.info

getParseResultMaybeDecl :: ParseResult l p -> Maybe (C.Decl l p)
getParseResultMaybeDecl result =
    case result of
      ParseResultSuccess success -> Just $ success.decl
      _other                     -> Nothing

{-------------------------------------------------------------------------------
  CoercePass instances
-------------------------------------------------------------------------------}

instance (
      CoercePassId p p'
    , CoercePass (C.Decl l) p p'
    , Ann "TranslationUnit" p ~ Ann "TranslationUnit" p'
    ) => CoercePass (ParseResult l) p p' where
  coercePass = \case
    ParseResultSuccess      s -> ParseResultSuccess      (coercePass s)
    ParseResultNotAttempted n -> ParseResultNotAttempted (coercePass n)
    ParseResultFailure      f -> ParseResultFailure      (coercePass f)

instance CoercePassId p p' => CoercePass ParseNotAttempted p p' where
  coercePass n = ParseNotAttempted{
        id     = coercePassId (Proxy @'(p, p')) n.id
      , info   = n.info
      , reason = n.reason
      }

instance CoercePassId p p' => CoercePass ParseFailure p p' where
  coercePass f = ParseFailure{
        id   = coercePassId (Proxy @'(p, p')) f.id
      , info = f.info
      , msg  = f.msg
      }

instance (
      CoercePass (C.Decl l) p p'
    , Ann "TranslationUnit" p ~ Ann "TranslationUnit" p'
    ) => CoercePass (ParseSuccess l) p p' where
  coercePass ps = ParseSuccess{
        decl = coercePass ps.decl
      , delayedParseMsgs = ps.delayedParseMsgs
      }
