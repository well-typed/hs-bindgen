-- | Declaration database
--
-- Intended for qualified import.
--
-- > import HsBindgen.Frontend.DeclDB (DeclDB)
-- > import HsBindgen.Frontend.DeclDB qualified as DeclDB
module HsBindgen.Frontend.DeclDB (
    DeclDB -- constructor hidden
      ( entries
      , delayedMsgs
      , declUseGraph
      )
    -- * Entry
  , Entry(..)
  , SquashTarget(..)
  , NotSelectedReason(..)
  , Unusable(..)
  , UnusableReason(..)
  , PassFailure(..)
  , entryToLoc
  , entryToDeprecation
  , unusableToLoc
  , getUnusable
    -- * Construction
  , fromParseResults
    -- * Traversal
  , Order(..)
  , Edges(..)
  , outputOrder
  , PassResult(..)
  , Step(..)
  , traverseActive
  , traverseActiveWithMsgs
  , traverseActiveWithDeps
  , active
    -- * Transitions
  , externalize
    -- * Dependency edges
  , deleteDeps
  , insertDepsOfDecl
    -- * Query active declarations
  , lookup
    -- * Other queries
  , lookupEntry
  , Use(..)
  , UseSoFar(..)
  , lookupUse
  , refTarget
  , lookupDelayedMsgs
  , toList
  , lookupLoc
  , lookupAmbiguity
  , keysSet
  , getOmitted
  , getSquashed
  , lookupCType
  , desugarCType
  ) where

import Prelude hiding (lookup)

import Control.Monad.State.Strict (StateT, evalStateT, get, modify')
import Control.Monad.Trans.Class (lift)
import Data.Digraph qualified as Digraph
import Data.Foldable qualified as Foldable
import Data.Functor.Const (Const (..))
import Data.List.NonEmpty (nonEmpty)
import Data.Map.Strict qualified as Map
import Data.Ord (comparing)
import Data.Set qualified as Set
import Data.Text qualified as Text

import Clang.HighLevel.Types

import HsBindgen.BindingSpec (ResolvedExtBinding)
import HsBindgen.Errors (panicPure)
import HsBindgen.Frontend.Analysis.DeclUseGraph (DeclUseGraph, Dependency (..))
import HsBindgen.Frontend.Analysis.DeclUseGraph qualified as DeclUseGraph
import HsBindgen.Frontend.Analysis.Deps (depsOfDecl, depsOfDeclParsedMacro)
import HsBindgen.Frontend.Analysis.IncludeGraph qualified as IncludeGraph
import HsBindgen.Frontend.DeclDB.ResolveMacro
import HsBindgen.Frontend.DelayedMsg
import HsBindgen.Frontend.Pass.ConstructTranslationUnit.IsPass
import HsBindgen.Frontend.Pass.EnrichComments.IsPass
import HsBindgen.Frontend.Pass.MangleNames.Error
import HsBindgen.Frontend.Pass.Parse.Msg
import HsBindgen.Frontend.Pass.Parse.Result
import HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass (ReparseMacroExpansions)
import HsBindgen.Frontend.Pass.ResolveInstances.Error
import HsBindgen.Frontend.Pass.TranslateTypes.Error
import HsBindgen.Frontend.Predicate (IsMainHeader)
import HsBindgen.Imports hiding (toList)
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass (IsPass, PassId (Id), PassIdNamed (idDeclId),
                          PassMacro, PassTypes, coercePass)
import HsBindgen.IR.Translation (DeclIdPair (..))
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Macro.Analysis.Ambiguity qualified as Ambiguity
import HsBindgen.Macro.Analysis.Ambiguity.Types qualified as Ambiguity
import HsBindgen.Macro.Analysis.Locations qualified as Locs
import HsBindgen.Macro.Error
import HsBindgen.Macro.Interface qualified as Macro
import HsBindgen.Macro.Type qualified as Macro
import HsBindgen.Util.Tracer

type In  = EnrichComments
type Out = ConstructTranslationUnit

{-------------------------------------------------------------------------------
  Definition
-------------------------------------------------------------------------------}

-- | The declaration database: an entry for every declaration in the C source
--
-- An unnamed declaration that we cannot name has no entry: it has no
-- 'C.DeclId' ("HsBindgen.Frontend.Pass.FillUnnamedIds" drops it).
--
-- Passes change the kind of an entry, but do not remove it; the test suite
-- checks the transitions (@Test.HsBindgen.Frontend.DeclDB.checkTransition@).
--
-- Note that each `C.DeclId` is unique by construction, because the declaration
-- database contains a @Map C.DeclId (Entry l p)@. Declaration conflicts do
-- exist, but they are registered under a single key, and marked as @Unusable@.
-- A unique @C.DeclId@ is important, for example, to discriminate tags when
-- reparsing declarations.
data DeclDB l p = DeclDB {
      -- | The entry of every declaration
      entries         :: Map C.DeclId (Entry l p)
      -- | Delayed messages of any entry, in the order the passes issued them
    , delayedMsgs     :: Map C.DeclId (NonEmpty DelayedMsg)
      -- | Dependency edges, from the dependency to the user
      --
      -- Edges follow the bodies of the declarations. Edges change when
      -- externalising, opaquing or reparsing, and when macros fail. Edges do
      -- not change when an entry is squashed, omitted or deselected, or when it
      -- becomes unusable.
      --
      -- Its vertices are the keys of 'entries'.
      --
      -- The reverse use-decl graph is not stored: see
      -- 'DeclUseGraph.fromDeclUseGraph'.
    , declUseGraph    :: DeclUseGraph
      -- | Macros whose expansion depends on where they are invoked
      --
      -- See "HsBindgen.Macro.Analysis.Ambiguity". Ambiguity is independent of the
      -- entries: a macro may be ambiguous whether or not it is usable, and
      -- replacing or removing its entry does not change the verdict.
    , ambiguousMacros :: Set Ambiguity.Name
    }

deriving stock instance (IsPass p, Macro.HasTypes l) => Show (DeclDB l p)

{-------------------------------------------------------------------------------
  Entry
-------------------------------------------------------------------------------}

-- | Information kept about each C declaration
--
-- Usability is not concerned with transitivity: a usable declaration may have
-- unusable transitive dependencies (see "HsBindgen.Frontend.Pass.Select").
data Entry l p =
    -- | We intend to generate a binding
    --
    -- Before the pass @ApplyMacroFallback@, this may also include macros the
    -- macro language gave up on because we may fall back to generating a raw
    -- macro binding.
    Active (C.Decl l p)
    -- | We intend to generate a binding for the squash target only
  | Squashed C.DeclInfo SquashTarget
    -- | Defined elsewhere: an external binding replaces the declaration
  | External
      C.DeclLocs
      -- ^ The locations of the declaration the binding replaced
      ResolvedExtBinding
    -- | The configuration does not ask for a binding, or we cannot select a
    -- transitive dependency (see 'NotSelectedReason')
  | NotSelected C.DeclInfo NotSelectedReason
    -- | We cannot generate a binding
  | Unusable Unusable
  deriving stock (Generic)

deriving stock instance (IsPass p, Macro.HasTypes l) => Show (Entry l p)

-- | The declaration a typedef was squashed into
data SquashTarget = SquashTarget{
      c  :: C.DeclId
    , hs :: Hs.Name Hs.NsTypeConstr
      -- | 'C.alignment' of the squashed typedef
    , typedefAlignment :: Maybe Int
    }
  deriving stock (Show, Eq, Generic)

data NotSelectedReason =
    -- | By a prescriptive binding specification
    Omitted
    -- | By the selection predicate or program slicing, or because we cannot
    -- select a transitive dependency (it is unusable or not selected)
  | Deselected
  deriving stock (Show, Eq, Generic)

data Unusable =
    UnusableDecl     C.DeclInfo UnusableReason
    -- | Several declarations share this name
  | UnusableConflict C.Conflict
  deriving stock (Show, Generic)

instance PrettyForTrace Unusable where
  prettyForTrace = \case
    UnusableDecl     _ reason -> prettyForTrace reason
    UnusableConflict conflict -> prettyForTrace conflict

-- | Why we cannot generate a binding for a declaration
data UnusableReason =
    -- | At construction
    ParseFailed  DelayedParseMsg
    -- | At construction
  | NotAttempted NotAttemptedReason
    -- | By a later pass
  | PassFailed   PassFailure
  deriving stock (Show, Generic)

instance PrettyForTrace UnusableReason where
  prettyForTrace = \case
    ParseFailed{} ->
      "Parse failed"
    NotAttempted reason ->
      prettyForTrace reason
    PassFailed failure ->
      prettyForTrace failure

data PassFailure =
    -- | In @ApplyMacroFallback@, for a macro that does not fall back
    MacroFailed            MacroLangFailure
  | MangleNamesFailed      MangleNamesError
    -- | For a function
  | TranslateTypesFailed   TranslateTypesError
    -- | For a declaration whose instances depend on a reference we cannot
    -- resolve, or a function with an argument or result we cannot serialise
  | ResolveInstancesFailed ResolveInstancesError
  deriving stock (Show, Generic)

instance PrettyForTrace PassFailure where
  prettyForTrace = \case
    MacroFailed failure ->
      case failure of
        FailedParse{}     -> "Parse failed"
        FailedResolve{}   -> "Macro name resolution failed"
        FailedTypecheck{} -> "Macro type-checking failed"
    MangleNamesFailed{} ->
      "Name mangler failure"
    TranslateTypesFailed{} ->
      "Type translation failure"
    ResolveInstancesFailed{} ->
      "Instance resolution failure"

instance IsTrace Level PassFailure where
  getDefaultLogLevel = \case
    MacroFailed            err -> getDefaultLogLevel err
    MangleNamesFailed      err -> getDefaultLogLevel err
    TranslateTypesFailed   err -> getDefaultLogLevel err
    ResolveInstancesFailed err -> getDefaultLogLevel err
  getSource = \case
    MacroFailed            err -> getSource err
    MangleNamesFailed      err -> getSource err
    TranslateTypesFailed   err -> getSource err
    ResolveInstancesFailed err -> getSource err
  getTraceId = \case
    MacroFailed            err -> getTraceId err
    MangleNamesFailed      err -> getTraceId err
    TranslateTypesFailed   err -> getTraceId err
    ResolveInstancesFailed err -> getTraceId err

entryToLoc :: Entry l p -> C.DeclLocs
entryToLoc = \case
    Active   decl      -> C.DeclLoc decl.info.loc
    Squashed info _    -> C.DeclLoc info.loc
    External locs _    -> locs
    NotSelected info _ -> C.DeclLoc info.loc
    Unusable unusable  -> unusableToLoc unusable

-- | Fall back to 'C.NotDeprecated' for conflicts and externals
entryToDeprecation :: Entry l p -> C.Deprecation
entryToDeprecation = \case
    Active decl                       -> decl.info.deprecation
    Squashed info _                   -> info.deprecation
    External{}                        -> C.NotDeprecated
    NotSelected info _                -> info.deprecation
    Unusable (UnusableDecl info _)    -> info.deprecation
    Unusable UnusableConflict{}       -> C.NotDeprecated

unusableToLoc :: Unusable -> C.DeclLocs
unusableToLoc = \case
    UnusableDecl     info _   -> C.DeclLoc info.loc
    UnusableConflict conflict -> C.DeclLocsConflict conflict

-- | Why the entry is unusable, if it is
getUnusable :: Entry l p -> Maybe Unusable
getUnusable = \case
    Unusable unusable -> Just unusable
    Active{}          -> Nothing
    Squashed{}        -> Nothing
    External{}        -> Nothing
    NotSelected{}     -> Nothing

-- | For trace messages
entryKind :: Entry l p -> String
entryKind = \case
    Active{}                 -> "active"
    Squashed{}               -> "squashed"
    External{}               -> "external"
    NotSelected _ Omitted    -> "omitted"
    NotSelected _ Deselected -> "deselected"
    Unusable{}               -> "unusable"

{-------------------------------------------------------------------------------
  Construction
-------------------------------------------------------------------------------}

-- | Construct the declaration database, resolving macro names.
--
-- Macro resolution needs the set of all declaration IDs, which is only known
-- once all parse results are in. We therefore first resolve the macros in each
-- successful declaration ('resolveMacros'), and then build the database from
-- the resolved results ('buildDB'), detecting conflicts even with macros that
-- we cannot resolve.
--
-- The analysis of macro (un)definitions decides whether a macro conflicts, and
-- is recorded in the database as the set of ambiguous macros.
fromParseResults ::
     forall l. Macro.HasTypes l
  => Macro.Lang l
  -> Ambiguity.Analysis
  -> Locs.Analysis
  -> IsMainHeader
  -> [ParseResult l In]
  -> DeclDB l Out
fromParseResults macroLang ambiguityAnalysis locsAnalysis isMainHeader parseResults =
    buildDB ambiguityAnalysis locsAnalysis isMainHeader $
      resolveMacros macroLang declIds parseResults
  where
    declIds :: Set C.DeclId
    declIds = Set.fromList $ map parseResultId parseResults

{-------------------------------------------------------------------------------
  Macro resolution
-------------------------------------------------------------------------------}

parseResultToEntry :: ParseResult l Out -> Entry l Out
parseResultToEntry = \case
    ParseResultSuccess r ->
      Active r.decl
    ParseResultNotAttempted r ->
      Unusable $ UnusableDecl r.info (NotAttempted r.reason)
    ParseResultFailure r ->
      Unusable $ UnusableDecl r.info (ParseFailed r.msg)

parseResultMsgs :: ParseResult l Out -> [DelayedParseMsg]
parseResultMsgs = \case
    ParseResultSuccess r      -> r.delayedParseMsgs
    ParseResultNotAttempted{} -> []
    ParseResultFailure{}      -> []

-- | Resolve macro names in every successful declaration.
--
-- Macros whose names cannot be resolved remain successes; the failure is
-- recorded in the macro (see "HsBindgen.Frontend.MacroFallback").
resolveMacros ::
     forall l.
     Macro.Lang l
  -> Set C.DeclId
  -> [ParseResult l In]
  -> [ParseResult l Out]
resolveMacros macroLang allDeclIds = map resolveResult
  where
    resolveResult :: ParseResult l In -> ParseResult l Out
    resolveResult = \case
      ParseResultSuccess success ->
        ParseResultSuccess ParseSuccess{
          decl             = resolveMacroWith macroLang allDeclIds success.decl
        , delayedParseMsgs = success.delayedParseMsgs
        }
      ParseResultNotAttempted notAttempted ->
        ParseResultNotAttempted (coercePass notAttempted)
      ParseResultFailure failure ->
        ParseResultFailure (coercePass failure)

{-------------------------------------------------------------------------------
  Build from resolved macros
-------------------------------------------------------------------------------}

-- This function checks for conflicts between ordinary declarations and macro
-- declarations, which must be done specially because they are in separate
-- namespaces. This is done here because we need to detect conflicts even with
-- macros the macro language gives up on, which are thrown out in the
-- @ApplyMacroFallback@ pass unless they fall back.
buildDB ::
     forall l. Macro.HasTypes l
  => Ambiguity.Analysis
  -> Locs.Analysis
  -> IsMainHeader
  -> [ParseResult l Out]
  -> DeclDB l Out
buildDB ambiguityAnalysis locsAnalysis isMainHeader =
    finish . Foldable.foldl' aux Build{
        entries   = Map.empty
      , parseMsgs = Map.empty
      }
  where
    finish :: Build l -> DeclDB l Out
    finish build = withEdges DeclDB{
          entries         = build.entries
        , delayedMsgs     = fmap (fmap DelayedParse) build.parseMsgs
        , declUseGraph    = DeclUseGraph.fromVertices (Map.keysSet build.entries)
        , ambiguousMacros = Ambiguity.ambiguous ambiguityAnalysis
        }

    -- Macros are resolved but not yet typechecked, so we derive their
    -- dependencies from the resolved macro body.
    withEdges :: DeclDB l Out -> DeclDB l Out
    withEdges db = db{
          declUseGraph =
            foldl'
              (\graph decl ->
                DeclUseGraph.insertDeps
                  decl.id
                  (depsOfDeclParsedMacro decl.kind)
                  graph)
              db.declUseGraph
              (active AnyOrder db)
        }

    aux :: Build l -> ParseResult l Out -> Build l
    aux db new =
      let declId :: C.DeclId
          declId = parseResultId new

          checkWith :: C.DeclId -> Maybe (IsConflict l)
          checkWith oldId = do
            let old = (oldId,) <$> Map.lookup oldId db.entries
            checkIsConflict ambiguityAnalysis locsAnalysis isMainHeader new old

          altDeclId :: C.NameKind -> C.DeclId
          altDeclId kind = C.DeclId{
                name      = C.DeclName{text = declId.name.text, kind = kind}
              , isUnnamed = False
              }

          mConflict :: Maybe (IsConflict l)
          mConflict = Foldable.asum [
              checkWith declId
            , case declId.name.kind of
                C.NameKindOrdinary -> checkWith (altDeclId C.NameKindMacro)
                C.NameKindMacro    -> checkWith (altDeclId C.NameKindOrdinary)
                C.NameKindTagged{} -> Nothing
            ]

          -- A conflict keeps the messages of its members for Bug-level
          -- reporting, each once.
          conflictMember :: C.Conflict -> Build l -> C.DeclId -> Build l
          conflictMember conflict db' x =
            let newMsgs
                  | x == declId =
                      parseResultMsgs new ++ parseFailedMsg (parseResultToEntry new)
                  | otherwise =
                      []
                oldMsgs = case Map.lookup x db'.entries of
                  Nothing  -> []
                  Just old -> lookupBuildMsgs x db' ++ parseFailedMsg old
            in  setEntry x
                  (Unusable (UnusableConflict conflict))
                  (mergeMsgs oldMsgs newMsgs)
                  db'
      in  case Map.lookup declId db.entries of
            -- The same identifier at the same location is the same
            -- declaration, seen twice; e.g., Parse emits a struct defined
            -- inline in a variable or function declaration twice.
            Just old | entryToLoc old == C.DeclLoc (parseResultInfo new).loc ->
              db
            _otherwise -> case mConflict of
              Nothing ->
                setEntry declId (parseResultToEntry new) (parseResultMsgs new) db
              Just (Redefinition entry) ->
                mergeRedefinition declId entry (parseResultMsgs new) db
              Just (SingleConflict ids conflict) ->
                Foldable.foldl' (conflictMember conflict) db ids

parseFailedMsg :: Entry l p -> [DelayedParseMsg]
parseFailedMsg = \case
    Unusable (UnusableDecl _ (ParseFailed msg)) ->
      [msg]
    _otherwise ->
      []

-- | The database under construction
data Build l = Build {
      entries   :: Map C.DeclId (Entry l Out)
      -- | Delayed messages: only @Parse@ has issued any so far
    , parseMsgs :: Map C.DeclId (NonEmpty DelayedParseMsg)
    }

lookupBuildMsgs :: C.DeclId -> Build l -> [DelayedParseMsg]
lookupBuildMsgs x build = foldMap Foldable.toList $ Map.lookup x build.parseMsgs

-- | Set an entry and its delayed messages
setEntry :: C.DeclId -> Entry l Out -> [DelayedParseMsg] -> Build l -> Build l
setEntry declId entry msgs db = Build{
      entries   = Map.insert declId entry db.entries
    , parseMsgs = case msgs of
        []     -> Map.delete declId db.parseMsgs
        m : ms -> Map.insert declId (m :| ms) db.parseMsgs
    }

{-------------------------------------------------------------------------------
  Conflicts
-------------------------------------------------------------------------------}

data IsConflict l =
    -- | The entry to keep
    Redefinition (Entry l Out)
  | SingleConflict (Set C.DeclId) C.Conflict

-- | Check whether a declaration can be added to a 'DeclDB'
--
-- Given the 'C.DeclId' of the candidate, if an entry already exists in the
-- 'DeclDB' for that identifier, we check if the candidate and the existing
-- entry conflict (see 'checkTwo'). They will typically not be conflicts if the
-- candidate and existing entry can be recognized as duplicates, or in the case
-- of macros benign redefinitions.
--
-- When there is no existing entry, there can still be a conflict if the
-- candidate is a macro (see 'checkOne'). An ambiguous macro (a macro with a
-- non-benign redefinitions and/or undefinitions) is marked as a conflict
-- because it is unusable.
checkIsConflict ::
     forall l. Macro.HasTypes l
  => Ambiguity.Analysis
  -> Locs.Analysis
  -> IsMainHeader
     -- | Candidate to become a new entry in the 'DeclDB'
  -> ParseResult l Out
     -- | Old entry in the 'DeclDB' (if it exists)
  -> Maybe (C.DeclId, Entry l Out)
  -> Maybe (IsConflict l)
checkIsConflict ambiguityAnalysis locsAnalysis isMainHeader new oldMay = case oldMay of
    Nothing           -> checkOne ambiguityAnalysis locsAnalysis new
    Just (oldId, old) -> Just $
      checkTwo ambiguityAnalysis locsAnalysis isMainHeader new (oldId, old)

-- | Check whether a new macro declaration conflicts (without an existing entry
-- in the 'DeclDB')
--
-- Some macro @#define@'s may not be parsed successfully as a 'C.Decl', or they
-- may not reach the 'DeclDB' because they failed to advance through a frontend
-- pass. Macro @#undef@'s are never represented as a 'C.Decl'. Regardless, we
-- should not generate bindings for a macro if it has a non-benign redefinition
-- or if it is undefined somewhere. In such cases, the C macro is not considered
-- part of the public API of the C code: we'd be unable to reference that C
-- macro at all.
--
-- For the sake of simplicity, we will use the ambiguity analysis here. A macro
-- is ambiguous if it has non-benign redefinitions (@#undef@'s included) in the
-- translation unit. If a macro is ambiguous, then we mark it as a conflict.
--
-- A downside of using ambiguity analysis is that it is conservative. It may
-- mark some macros as ambiguous even though they are not problematic in
-- practice. However, it would arguably be too complex to make the analysis
-- exact. So, we favour a conservative approach, though we may still improve the
-- ambiguity analysis in the future.
checkOne ::
     Ambiguity.Analysis
  -> Locs.Analysis
  -> ParseResult l Out
  -> Maybe (IsConflict l)
checkOne ambiguityAnalysis locsAnalysis new
  | C.NameKindMacro <- newId.name.kind
  = case ambiguous of
      Ambiguity.Ambiguous -> Just $
        SingleConflict (Set.singleton newId) $
        C.conflictFromSet newLocs
      Ambiguity.Unambiguous -> Nothing
  | otherwise
  = Nothing
  where
    newId :: C.DeclId
    newId = parseResultId new

    newLoc :: SingleLoc C.DeclPath
    newLoc = (parseResultInfo new).loc

    -- | Locations for all (un)definitions of the macro name are reported
    newLocs :: Set (SingleLoc C.DeclPath)
    newLocs =
        Set.insert newLoc $
        fromMaybe noLocs $
        Locs.getLocs newId.name.text locsAnalysis
      where
        -- NOTE: If we see a macro 'C.Decl', then it should have been analysed
        -- as well, so this panic should never occur in theory
        noLocs = panicPure ("no locations available for " <>  Text.unpack (C.renderDeclId newId))

    ambiguous :: Ambiguity.Ambiguity
    ambiguous = Ambiguity.ambiguity ambiguityAnalysis $
        Ambiguity.Name newId.name.text

-- | Check whether a new declaration conflicts with an existing entry
--
-- A macro that is defined more than once is not a conflict if the analysis of
-- the macro definitions deems the redefinition benign. Two ordinary
-- declarations are not a conflict if they are successfully parsed to the same
-- kind of declaration.
checkTwo ::
     forall l. Macro.HasTypes l
  => Ambiguity.Analysis
  -> Locs.Analysis
  -> IsMainHeader
     -- | Candidate to become a new entry in the 'DeclDB'
  -> ParseResult l Out
     -- | Old entry in the 'DeclDB' (if it exists)
  -> (C.DeclId, Entry l Out)
  -> IsConflict l
checkTwo ambiguityAnalysis locsAnalysis isMainHeader new (oldId, old)
    | C.NameKindMacro <- newId.name.kind
    , C.NameKindMacro <- oldId.name.kind
    = case (redefinition, old) of
        -- E.g., the macro conflicts with an ordinary declaration
        (_, Unusable UnusableConflict{}) -> singleConflict
        -- The definitions are identical, so the macro language fared the same
        -- with both.
        (Ambiguity.Benign, _)      -> Redefinition kept
        (Ambiguity.NotBenign, _)   -> singleConflict
    | ParseResultSuccess newSuccess <- new
    , Active oldDecl <- old
    , newSuccess.decl.kind == oldDecl.kind
    = Redefinition kept
    -- If a declaration fails to parse, and is itself repeated in the source
    -- code, we will report this as a conflict, rather than with the parse
    -- failure. Fixing this is difficult: in the absence of a parse result, we
    -- cannot detect that we are dealing with the same declaration repeated
    -- twice.
    | otherwise
    = singleConflict
  where
    newId :: C.DeclId
    newId = parseResultId new

    newLoc :: SingleLoc C.DeclPath
    newLoc = (parseResultInfo new).loc

    -- | In case the candidate is a macro, all locations for (un)definitions of
    -- the macro name are reported
    newLocs :: Set (SingleLoc C.DeclPath)
    newLocs
      | C.NameKindMacro <- newId.name.kind
      = Set.insert newLoc $
        fromMaybe noLocs $
        Locs.getLocs newId.name.text locsAnalysis
      | otherwise
      = Set.singleton newLoc
      where
        -- NOTE: If we see a macro 'C.Decl', then it should have been analysed
        -- as well, so this panic should never occur in theory
        noLocs = panicPure ("no locations available for " <>  Text.unpack (C.renderDeclId newId))

    redefinition :: Ambiguity.Redefinition
    redefinition =
      Ambiguity.redefinition ambiguityAnalysis $
        Ambiguity.Name newId.name.text

    kept :: Entry l Out
    kept = case keepRedefinition isMainHeader newLoc old of
      KeepNew -> parseResultToEntry new
      KeepOld -> old

    singleConflict :: IsConflict l
    singleConflict =
      let conflict :: C.Conflict
          conflict = case old of
            Unusable (UnusableConflict c) ->
              C.conflictAppendSet c newLocs
            _otherwise ->
              C.conflictFromSet $
                newLocs `Set.union` C.declLocsToSet (entryToLoc old)
      in SingleConflict (Set.fromList [newId, oldId]) conflict

-- TODO <https://github.com/well-typed/hs-bindgen/issues/2282>
--
-- We should keep more information in a redefinition so we can apply the select
-- predicate to any of the declarations.

-- | Which of two definitions of the same declaration to keep
data Keep = KeepNew | KeepOld

-- | Keep the new definition if it is in a main header and the old one is not
--
-- The location of the kept definition decides whether the default selection
-- predicate selects it, and its header determines the generated @#include@.
keepRedefinition :: IsMainHeader -> SingleLoc C.DeclPath -> Entry l p -> Keep
keepRedefinition isMainHeader newLoc old
    | inMainHeader newLoc
    , not $ any inMainHeader $ C.declLocsToList (entryToLoc old)
    = KeepNew
    | otherwise
    = KeepOld
  where
    inMainHeader :: SingleLoc C.DeclPath -> Bool
    inMainHeader = maybe False isMainHeader . C.declPathRealPath . singleLocPath

-- | Merge two definitions, keeping the delayed messages of both, each once
--
-- Two definitions of the same declaration often carry the same message, e.g.
-- two tentative definitions @int i; int i;@.
mergeRedefinition ::
     C.DeclId
  -> Entry l Out
     -- ^ The definition to keep
  -> [DelayedParseMsg]
     -- ^ The messages of the new definition
  -> Build l
  -> Build l
mergeRedefinition declId kept newMsgs db =
    setEntry declId kept (mergeMsgs (lookupBuildMsgs declId db) newMsgs) db

-- | Append the new messages not already present
mergeMsgs :: [DelayedParseMsg] -> [DelayedParseMsg] -> [DelayedParseMsg]
mergeMsgs oldMsgs newMsgs = oldMsgs ++ filter (`notElem` oldMsgs) newMsgs

{-------------------------------------------------------------------------------
  Traversal
-------------------------------------------------------------------------------}

-- = Orderings
--
-- The declaration database does not store any particular 'Order': each
-- traversal states the order it needs. We distinguish three orderings:
--
-- * Sequence order: the order in which @libclang@ visits the declarations,
--   and in which 'HsBindgen.Frontend.Pass.Parse.parseDecls' returns them.
--   @libclang@ visits the macros first and the remaining declarations in
--   source order, so sequence order is /not/ source order.
--
-- * Source order: roughly, how the declarations appear in the C source.
--   @Parse@ records it in 'C.DeclInfo' (@sourceOrderIndex@), sorting on
--   source position with @clang_isBeforeInTranslationUnit@ (accurate, but
--   requires Clang >= 20.1). 'annSortKey' computes a best-effort source order
--   without that API; it can be inaccurate, e.g. when a header includes
--   another header part-way through its own declarations.
--
-- * Dependency order: topological over the dependency edges; if @A@ uses @B@,
--   then @B@ comes before @A@. 'DependencyOrder' follows the given 'Edges'
--   and orders the entries that do not depend on each other by a key, such as
--   'annSortKey'.
--
-- @Parse@ parses the declarations, macro bodies included, in sequence order;
-- any other order would work too.
--
-- Most later passes need no particular order and use 'AnyOrder'.

-- | The order of a traversal
--
-- In the future, we may add source order.
data Order l p =
    AnyOrder
    -- | Topological over the given edges, dependencies first. The key function
    -- is used to break ties between active declarations (the lesser key @k@
    -- comes first). Inactive entries come as early as their dependencies
    -- allow, so they never hold back an active declaration. If keys are equal,
    -- no order is promised.
  | forall k. Ord k => DependencyOrder Edges (C.Decl l p -> k)

-- | The dependency edges a 'DependencyOrder' follows
data Edges =
    ShapeEdges -- ^ Only the 'NeedsShape' edges
  | AllEdges   -- ^ Every edge

-- | The order of the generated bindings: dependency order, refined by
-- best-effort source order
outputOrder :: HasCallStack => IncludeGraph.IncludeGraph -> Order l p
outputOrder includeGraph =
    DependencyOrder ShapeEdges $ \decl ->
      annSortKey includeOrder decl.info.loc
  where
    includeOrder :: IncludeGraph.IncludeOrder
    includeOrder = IncludeGraph.toIncludeOrder includeGraph

data SortKey = SortKey{
      sortPathIx :: IncludeGraph.IncludeOrderIx
    , sortLineNo :: Int
    , sortColNo  :: Int
    }
  deriving (Eq, Ord, Show)

-- | Best-effort source order
annSortKey ::
     HasCallStack
  => IncludeGraph.IncludeOrder
  -> SingleLoc C.DeclPath
  -> SortKey
annSortKey order loc = SortKey{
      sortPathIx = sortPathIx
    , sortLineNo = singleLocLine   loc
    , sortColNo  = singleLocColumn loc
    }
  where
    path = singleLocPath loc
    -- Unlike a trace message, a declaration whose source is not in the include
    -- graph means the frontend is broken; there is nothing to salvage.
    sortPathIx = case IncludeGraph.lookupIncludeOrder order path of
      IncludeGraph.NotInIncludeGraph ->
        panicPure $ "Source of declaration " <> show path <> " not in include graph"
      ix -> ix

-- | The outcome of processing one active declaration in a pass
data PassResult l p' =
    Advanced   (C.Decl l p') -- ^ Still active, advanced to pass @p'@
  | Squash     SquashTarget  -- ^ Happens only in @MangleNames@
  | NotSelect  NotSelectedReason
    -- ^ 'Omitted' only in @ResolveBindingSpecs@, 'Deselected' only in @Select@
  | Fail       PassFailure

-- | The outcome of processing one active declaration, with the delayed messages
-- about it
data Step l p' = Step{
      result :: PassResult l p'
      -- | Appended to the delayed messages of the declaration, in list order
    , msgs   :: [DelayedMsg]
    }

-- | Advance the active declarations; other entries are rewrapped unchanged
--
-- Keeps every dependency edge.
traverseActive ::
     forall f l p p'. (HasCallStack, Applicative f)
  => Order l p
  -> (C.Decl l p -> f (PassResult l p'))
  -> DeclDB l p
  -> f (DeclDB l p')
traverseActive order f =
    traverseActiveWithMsgs order (fmap (\r -> Step r []) . f)

-- | Advance the active declarations, like 'traverseActive', and record the
-- delayed messages of each step
traverseActiveWithMsgs ::
     forall f l p p'. (HasCallStack, Applicative f)
  => Order l p
  -> (C.Decl l p -> f (Step l p'))
  -> DeclDB l p
  -> f (DeclDB l p')
traverseActiveWithMsgs order f = traverseActiveWithId order (const f)

-- | Advance the active declarations, like 'traverseActiveWithMsgs'; the step
-- also sees the entries advanced so far
--
-- The step gets 'lookupUse' over the entries advanced so far (see
-- 'UseSoFar').
--
-- With @'DependencyOrder' edges key@, the dependencies of a declaration along
-- @edges@ come before it, so the step can look up their results.
--
-- Keeps every dependency edge.
traverseActiveWithDeps ::
     forall m l p p'. (HasCallStack, Monad m)
  => Order l p
  -> ((C.DeclId -> Maybe (UseSoFar l p')) -> C.Decl l p -> m (Step l p'))
  -> DeclDB l p
  -> m (DeclDB l p')
traverseActiveWithDeps order f db =
    evalStateT (traverseActiveWithId order step db) Map.empty
  where
    step ::
         C.DeclId
      -> C.Decl l p
      -> StateT (Map C.DeclId (Entry l p')) m (Step l p')
    step declId decl = do
      visited <- get
      s       <- lift $ f (lookupUseSoFar visited) decl
      modify' $ Map.insert declId (advanceEntry decl s.result)
      pure s

    lookupUseSoFar ::
         Map C.DeclId (Entry l p')
      -> C.DeclId
      -> Maybe (UseSoFar l p')
    lookupUseSoFar visited declId = lookupEntry declId db >>= \case
      Squashed _ target -> lookupEntry target.c db >>= useSoFar target.c
      entry             -> useSoFar declId entry
      where
        useSoFar :: C.DeclId -> Entry l p -> Maybe (UseSoFar l p')
        useSoFar declId' entry = case splitActive entry of
          Left _decl   -> case Map.lookup declId' visited of
            Nothing     -> Just UseNotVisited
            Just entry' -> UseVisited <$> useOf declId' entry'
          Right entry' -> UseVisited <$> useOf declId' entry'

-- | 'traverseActive', with the identifier of the declaration
--
-- Panics if the vertices of the dependency graph are not the keys of the
-- entries, an invariant of 'DeclDB'.
traverseActiveWithId ::
     forall f l p p'. (HasCallStack, Applicative f)
  => Order l p
  -> (C.DeclId -> C.Decl l p -> f (Step l p'))
  -> DeclDB l p
  -> f (DeclDB l p')
traverseActiveWithId order f db = case order of
    AnyOrder                  -> finish <$> Map.traverseWithKey step db.entries
    DependencyOrder edges key ->
      -- 'Nothing' sorts first
      inOrder $ Digraph.sortBy
        (comparing $ \declId -> key <$> lookup declId db)
        (graph edges)
  where
    step :: C.DeclId -> Entry l p -> f (Entry l p', [DelayedMsg])
    step declId e = case splitActive e of
      Left decl    ->
        (\s -> (advanceEntry decl s.result, s.msgs)) <$> f declId decl
      Right entry' -> pure (entry', [])

    finish :: Map C.DeclId (Entry l p', [DelayedMsg]) -> DeclDB l p'
    finish results = db'{
          delayedMsgs =
            Map.unionWith (<>) db'.delayedMsgs $
              Map.mapMaybe (nonEmpty . snd) results
        }
      where
        db' :: DeclDB l p'
        db' = withEntries db (fst <$> results)

    graph :: Edges -> Digraph.Digraph Dependency C.DeclId
    graph = \case
      ShapeEdges -> Digraph.filterEdges (== NeedsShape) declUseDigraph
      AllEdges   -> declUseDigraph

    declUseDigraph :: Digraph.Digraph Dependency C.DeclId
    declUseDigraph = DeclUseGraph.toDigraph db.declUseGraph

    entry :: C.DeclId -> Entry l p
    entry declId = case Map.lookup declId db.entries of
      Just x  -> x
      Nothing -> panicPure $ "traverseActive: vertex without entry " ++ show declId

    inOrder :: [C.DeclId] -> f (DeclDB l p')
    inOrder declIds
      | length declIds /= Map.size db.entries =
          panicPure "traverseActive: the vertices are not the keys"
      | otherwise =
          finish . Map.fromList <$>
            traverse (\declId -> (declId,) <$> step declId (entry declId)) declIds

-- | An active declaration, or the entry, which a traversal does not change
splitActive :: Entry l p -> Either (C.Decl l p) (Entry l p')
splitActive = \case
    Active      decl     -> Left decl
    Squashed    info t   -> Right $ Squashed info t
    External    locs b   -> Right $ External locs b
    NotSelected info r   -> Right $ NotSelected info r
    Unusable    unusable -> Right $ Unusable unusable

-- | The entry of an active declaration after a step
advanceEntry :: C.Decl l p -> PassResult l p' -> Entry l p'
advanceEntry decl = \case
    Advanced decl' -> Active decl'
    Squash target  -> Squashed decl.info target
    NotSelect r    -> NotSelected decl.info r
    Fail failure   -> Unusable $ UnusableDecl decl.info (PassFailed failure)

-- | Get active declarations
active :: Order l p -> DeclDB l p -> [C.Decl l p]
active order = getConst . traverseActive order collect
  where
    collect :: C.Decl l p -> Const [C.Decl l p] (PassResult l p)
    collect decl = Const [decl]

-- | Advance every entry
--
-- Internal use only: the signature permits any transition.
traverseAll ::
     Applicative f
  => (C.DeclId -> Entry l p -> f (Entry l p'))
  -> DeclDB l p
  -> f (DeclDB l p')
traverseAll f db = withEntries db <$> Map.traverseWithKey f db.entries

-- | Replace the entries
--
-- Precondition: the keys are unchanged.
withEntries :: DeclDB l p -> Map C.DeclId (Entry l p') -> DeclDB l p'
withEntries db entries = DeclDB{
      entries         = entries
    , delayedMsgs     = db.delayedMsgs
    , declUseGraph    = db.declUseGraph
    , ambiguousMacros = db.ambiguousMacros
    }

{-------------------------------------------------------------------------------
  Transitions
-------------------------------------------------------------------------------}

-- | Replace active or unusable declarations by external bindings
--
-- Deletes the edges from the externalised declarations to their users in the
-- 'declUseGraph': the binding is defined elsewhere, and its users refer to it
-- by 'HsBindgen.IR.Pass.RefExt'. Keeps the dependency edges of the externalised
-- declarations, so that externalising a declaration does not change how its
-- dependencies are used (e.g., whether a typedef of a dependency is squashed).
--
-- For example, assume the C code
--
-- @
-- typedef struct {    // D1
--   int x;
-- } foo_t;            // D2
--
-- typedef foo_t foo;  // D3
-- @
--
-- - D1 declares an untagged @struct@
-- - D2 declares the typedef @foo_t@ depending on D1
-- - D3 declares a typedef @foo@ depending on D2
--
-- The decl-use graph is
--
-- > D1 -> D2 -> D3
--
-- Further, assume we have an external binding specification for D2, the
-- Haskell type R2. After externalising D2, the decl-use graph is
--
-- > D1 -> D2    D3
--
-- The edge from D2 to D3 was deleted; D2 still depends on D1; D3 now depends on
-- R2, which is not part of the decl-use graph.
--
-- Panics on any other entry, or on an identifier without an entry.
--
-- Deliberately not a 'PassResult': 'traverseActive' visits only active
-- entries and keeps every edge.
externalize ::
     forall l p. HasCallStack
  => Map C.DeclId ResolvedExtBinding
  -> DeclDB l p
  -> DeclDB l p
externalize bindings db
    | not (Set.null unknown) =
        panicPure $ "externalize: unknown declarations " ++ show unknown
    | otherwise =
        deleteEdges . runIdentity $ traverseAll (\declId -> pure . step declId) db
  where
    deleteEdges :: DeclDB l p -> DeclDB l p
    deleteEdges db' = db'{
          declUseGraph = DeclUseGraph.deleteRevDeps ids db'.declUseGraph
        }

    ids :: Set C.DeclId
    ids = Map.keysSet bindings

    unknown :: Set C.DeclId
    unknown = Set.difference ids (Map.keysSet db.entries)

    step :: C.DeclId -> Entry l p -> Entry l p
    step declId entry = case Map.lookup declId bindings of
      Nothing      -> entry
      Just binding -> case entry of
        Active{}   -> External (entryToLoc entry) binding
        Unusable{} -> External (entryToLoc entry) binding
        _otherwise ->
          panicPure $
            "externalize: unexpected " ++ entryKind entry ++ " entry "
              ++ show declId

{-------------------------------------------------------------------------------
  Dependency edges
-------------------------------------------------------------------------------}

-- | Delete the dependency edges of the given declarations
--
-- For example, when a type is opaqued, it no longer has dependencies.
deleteDeps :: Set C.DeclId -> DeclDB l p -> DeclDB l p
deleteDeps declIds db = db{
      declUseGraph = DeclUseGraph.deleteDeps declIds db.declUseGraph
    }

-- | Insert the dependency edges of a declaration
--
-- Panics if the declaration or one of its dependencies has no entry.
insertDepsOfDecl ::
     HasCallStack
  => C.Decl l ReparseMacroExpansions
  -> DeclDB l p
  -> DeclDB l p
insertDepsOfDecl decl db = db{
      declUseGraph =
        DeclUseGraph.insertDeps decl.id (depsOfDecl decl.kind) db.declUseGraph
    }

{-------------------------------------------------------------------------------
  Query active declarations
-------------------------------------------------------------------------------}

-- | Lookup an active declaration.
lookup :: C.DeclId -> DeclDB l p -> Maybe (C.Decl l p)
lookup declId db = case Map.lookup declId db.entries of
    Just (Active decl) -> Just decl
    _otherwise         -> Nothing

{-------------------------------------------------------------------------------
  Other queries
-------------------------------------------------------------------------------}

-- | Lookup an entry.
lookupEntry :: C.DeclId -> DeclDB l p -> Maybe (Entry l p)
lookupEntry x db = Map.lookup x db.entries

-- | What users of a declaration refer to
--
-- Users of a squashed typedef refer to its squash target.
data Use l p =
    -- | An active declaration: the declaration itself, or its squash target
    UseActive (C.Decl l p)
    -- | An external binding replaces the declaration
  | UseExternal ResolvedExtBinding
    -- | The declaration, or its squash target, is not selected or unusable, so
    -- its users cannot be selected
  | UseUnavailable
      -- | The declaration that is not selected or unusable
      C.DeclId

-- | What users of a declaration refer to, during 'traverseActiveWithDeps'
data UseSoFar l p =
    -- | An active declaration, the declaration itself or its squash target,
    -- that the traversal has not visited yet
    UseNotVisited
    -- | After the step for the declaration, or the entry, which the traversal
    -- does not change
  | UseVisited (Use l p)

-- | Look up what users of a declaration refer to
--
-- 'Nothing' if the declaration, or its squash target, has no entry. A squash
-- target is a tagged type, never a squashed typedef; 'Nothing' if it is.
lookupUse :: C.DeclId -> DeclDB l p -> Maybe (Use l p)
lookupUse declId db = lookupEntry declId db >>= \case
    Squashed _ target -> lookupEntry target.c db >>= useOf target.c
    entry             -> useOf declId entry

-- | The target of a reference to a declaration: the active squash target of a
-- squashed typedef, the declaration itself otherwise
--
-- The pair is that of the target: the squash target's own, or the reference
-- unchanged. A squashed typedef whose target is not active has no
-- Haskell type, and its users fail (see 'lookupUse').
refTarget :: Id p ~ DeclIdPair => DeclIdPair -> DeclDB l p -> DeclIdPair
refTarget ref db = case lookupEntry ref.declId db of
    Just (Squashed _ target)
      | Just (Active decl) <- lookupEntry target.c db -> decl.id
    _otherwise                                        -> ref

-- | What users of a declaration with this entry refer to, if not squashed
useOf :: C.DeclId -> Entry l p -> Maybe (Use l p)
useOf declId = \case
    Active   decl -> Just $ UseActive decl
    External _ b  -> Just $ UseExternal b
    NotSelected{} -> Just $ UseUnavailable declId
    Unusable{}    -> Just $ UseUnavailable declId
    Squashed{}    -> Nothing

-- | The delayed messages of a declaration, in the order the passes issued them
lookupDelayedMsgs :: C.DeclId -> DeclDB l p -> [DelayedMsg]
lookupDelayedMsgs x db = foldMap Foldable.toList $ Map.lookup x db.delayedMsgs

-- | Get all entries.
toList :: DeclDB l p -> [(C.DeclId, Entry l p)]
toList db = Map.toList db.entries

-- | Get the source locations of a declaration.
--
-- 'Nothing' indicates the declaration was /not found/.
lookupLoc :: C.DeclId -> DeclDB l p -> Maybe C.DeclLocs
lookupLoc d db = entryToLoc <$> lookupEntry d db

-- | Does the expansion of a macro depend on where it is invoked?
--
-- An identifier that is not defined as a macro is
-- 'Ambiguity.Unambiguous'.
lookupAmbiguity :: Ambiguity.Name -> DeclDB l p -> Ambiguity.Ambiguity
lookupAmbiguity name db
    | name `Set.member` db.ambiguousMacros =
        Ambiguity.Ambiguous
    | otherwise =
        Ambiguity.Unambiguous

-- | Get the identifiers of all declarations.
keysSet :: DeclDB l p -> Set C.DeclId
keysSet db = Map.keysSet db.entries

-- | Get omitted entries, and typedefs squashed into omitted entries.
getOmitted :: DeclDB l p -> Map C.DeclId RealPath
getOmitted db = Map.mapMaybe toOmitted db.entries
  where
    toOmitted :: Entry l p -> Maybe RealPath
    toOmitted = \case
      Squashed _ target ->
        lookupEntry target.c db >>= toOmitted
      NotSelected info Omitted ->
        C.declPathRealPath (singleLocPath info.loc)
      _otherwise ->
        Nothing

-- | Get squashed entries.
--
-- TODO <https://github.com/well-typed/hs-bindgen/issues/1549>
-- We may no longer need `getSquashed` once we properly record lists of aliases.
getSquashed ::
     DeclDB l p
  -> Set C.DeclId
  -> Map C.DeclId (RealPath, Hs.Name Hs.NsTypeConstr)
getSquashed db targets = Map.mapMaybe onlySquashedTargetingSet db.entries
  where
    onlySquashedTargetingSet ::
         Entry l p
      -> Maybe (RealPath, Hs.Name Hs.NsTypeConstr)
    onlySquashedTargetingSet = \case
      Squashed info target
        | Set.member target.c targets ->
            (, target.hs) <$>
              C.declPathRealPath (singleLocPath info.loc)
      _otherwise ->
        Nothing

-- | Look up what a C type reference desugars to
lookupCType ::
     forall l p. (PassIdNamed p, PassTypes p)
  => DeclDB l p -> C.TypeLookup p
lookupCType db = \declId -> case lookupEntry (idDeclId p declId) db of
    Nothing -> Nothing
    Just e  -> case e of
      Active d      -> case d.kind of
        C.DeclStruct{}               -> Nothing
        C.DeclUnion{}                -> Nothing
        C.DeclTypedef typedef        -> Just (C.typedefType typedef.typ)
        C.DeclEnum{}                 -> Nothing
        C.DeclUntaggedEnumConstant{} -> Nothing
        C.DeclOpaque{}               -> Nothing
        -- TODO <https://github.com/well-typed/hs-bindgen/issues/2376>: also
        -- desugar macro types, if possible
        C.DeclMacro{}                -> Nothing
        C.DeclFunction{}             -> Nothing
        C.DeclGlobal{}               -> Nothing
      Squashed{}    -> Nothing
      External{}    -> Nothing
      NotSelected{} -> Nothing
      Unusable{}    -> Nothing
  where
    p = Proxy @p

-- | Desugar a type by erasing typedefs and macro types
desugarCType ::
     (PassIdNamed p, PassMacro p, PassTypes p)
  => DeclDB l p -> C.Type p -> C.Type p
desugarCType db = C.desugar (lookupCType db)
