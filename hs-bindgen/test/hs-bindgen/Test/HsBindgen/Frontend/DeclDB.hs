-- | Invariants of the declaration database, and its transitions between passes
module Test.HsBindgen.Frontend.DeclDB (
    -- * Checks
    Target(..)
  , Violation(..)
  , checkTransition
  , checkKeysDeclId
  , checkKeysDeclIdPair
    -- * Frontend
  , checkFrontend
  ) where

import Data.Digraph (Digraph)
import Data.Digraph qualified as Digraph
import Data.Map.Strict qualified as Map
import Data.Set ((\\))
import Data.Set qualified as Set

import HsBindgen.Artefact (Artefact (..), FrontendPass (..))
import HsBindgen.Frontend.Analysis.DeclUseGraph (Dependency)
import HsBindgen.Frontend.Analysis.DeclUseGraph qualified as DeclUseGraph
import HsBindgen.Frontend.DeclDB (DeclDB (..), Entry (..),
                                  NotSelectedReason (..), PassFailure (..),
                                  Unusable (..), UnusableReason (..))
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass (Id)
import HsBindgen.IR.Translation (DeclIdPair (..))

{-------------------------------------------------------------------------------
  Checks
-------------------------------------------------------------------------------}

-- | What an entry may become between two consecutive databases
data Target =
    ToFailed PassFailure
  | ToSquashed
  | ToExternal
  | ToNotSelected NotSelectedReason

data Violation =
    -- | An active declaration whose identifier is not its key
    ActiveIdNotKey C.DeclId C.DeclId
  | DelayedMsgsWithoutEntry C.DeclId
  | VertexWithoutEntry C.DeclId
  | EntryWithoutVertex C.DeclId
    -- | An 'External' entry with users
  | UsersOfExternal C.DeclId
    -- | An entry unusable since construction, with dependency edges
  | DependencyEdgesOfNeverActive C.DeclId
    -- | An entry of the earlier database only
  | EntryDisappeared C.DeclId
    -- | An entry of the later database only
  | EntryAppeared C.DeclId
  | ForbiddenTransition C.DeclId String String
  deriving stock (Show)

-- | Check the invariants of both databases, and the transitions between them
checkTransition ::
     forall l p p'.
     (Target -> Bool)
  -> DeclDB l p
  -> DeclDB l p'
  -> [Violation]
checkTransition allowed old new = concat [
      checkInvariants old
    , checkInvariants new
    , map EntryDisappeared $ Set.toList $ oldKeys \\ newKeys
    , map EntryAppeared    $ Set.toList $ newKeys \\ oldKeys
    , concat $ Map.elems $
        Map.intersectionWithKey checkEntry old.entries new.entries
    ]
  where
    oldKeys, newKeys :: Set C.DeclId
    oldKeys = Map.keysSet old.entries
    newKeys = Map.keysSet new.entries

    checkEntry :: C.DeclId -> Entry l p -> Entry l p' -> [Violation]
    checkEntry declId x y
      | isAllowed x y = []
      | otherwise     = [ForbiddenTransition declId (describe x) (describe y)]

    isAllowed :: Entry l p -> Entry l p' -> Bool
    isAllowed x y = case (x, y) of
      (Active{}, Active{}) -> True
      (Active{}, Unusable (UnusableDecl _ (PassFailed f))) ->
        allowed (ToFailed f)
      (Active{}  , Squashed{})      -> allowed ToSquashed
      (Active{}  , External{})      -> allowed ToExternal
      (Active{}  , NotSelected _ r) -> allowed (ToNotSelected r)
      (Unusable{}, External{})      -> allowed ToExternal
      (Active{}, _) -> False
      -- An entry that is not active is pass-independent: it stays as it is
      (_, Active{}) -> False
      _otherwise    -> describe x == describe y

-- | Everything but the declaration of an active entry
describe :: Entry l p -> String
describe = \case
    Active{}        -> "Active"
    Squashed i t    -> "Squashed " ++ show i ++ " " ++ show t
    External _ x    -> "External " ++ show x
    NotSelected i r -> "NotSelected " ++ show i ++ " " ++ show r
    Unusable x      -> "Unusable " ++ show x

-- | Invariants of a single database, but for the identifiers of active
-- declarations ('checkKeysDeclId', 'checkKeysDeclIdPair')
checkInvariants :: DeclDB l p -> [Violation]
checkInvariants db = concat [
      map DelayedMsgsWithoutEntry $ Set.toList $
        Map.keysSet db.delayedMsgs \\ keys
    , map VertexWithoutEntry $ Set.toList $ vertices \\ keys
    , map EntryWithoutVertex $ Set.toList $ keys \\ vertices
    , [ UsersOfExternal declId
      | (declId, External{}) <- Map.toList db.entries
      , hasEdges declId graph
      ]
    , [ DependencyEdgesOfNeverActive declId
      | (declId, Unusable unusable) <- Map.toList db.entries
      , isNeverActive unusable
      , hasEdges declId depGraph
      ]
    ]
  where
    keys, vertices :: Set C.DeclId
    keys     = Map.keysSet db.entries
    vertices = Set.fromList $ Digraph.vertices graph

    -- Edges from the dependency to the user, and from the user to the
    -- dependency
    graph, depGraph :: Digraph Dependency C.DeclId
    graph    = DeclUseGraph.toDigraph db.declUseGraph
    depGraph = Digraph.transpose graph

    hasEdges :: C.DeclId -> Digraph Dependency C.DeclId -> Bool
    hasEdges declId = not . Map.null . Digraph.neighbors declId

    isNeverActive :: Unusable -> Bool
    isNeverActive = \case
      UnusableConflict{}            -> True
      UnusableDecl _ ParseFailed{}  -> True
      UnusableDecl _ NotAttempted{} -> True
      UnusableDecl _ PassFailed{}   -> False

-- | Every active declaration's identifier is its key
checkKeysDeclId :: Id p ~ C.DeclId => DeclDB l p -> [Violation]
checkKeysDeclId = checkKeys (\decl -> decl.id)

-- | Every active declaration's C identifier is its key
checkKeysDeclIdPair :: Id p ~ DeclIdPair => DeclDB l p -> [Violation]
checkKeysDeclIdPair = checkKeys (\decl -> decl.id.declId)

checkKeys :: (C.Decl l p -> C.DeclId) -> DeclDB l p -> [Violation]
checkKeys key db = [
      ActiveIdNotKey declId (key decl)
    | (declId, Active decl) <- Map.toList db.entries
    , key decl /= declId
    ]

{-------------------------------------------------------------------------------
  Frontend
-------------------------------------------------------------------------------}

-- | Check the databases of a frontend run, pass by pass and pair by pair
--
-- @applyMacroFallback@ to @reparseMacroExpansions@ spans @PrepareReparse@.
-- Allowed transitions compose.
checkFrontend :: Artefact m l [String]
checkFrontend = do
    constructTranslationUnit <- FrontendPassA ConstructTranslationUnitPass
    typecheckMacros          <- FrontendPassA TypecheckMacrosPass
    applyMacroFallback       <- FrontendPassA ApplyMacroFallbackPass
    reparseMacroExpansions   <- FrontendPassA ReparseMacroExpansionsPass
    resolveBindingSpecs      <- FrontendPassA ResolveBindingSpecsPass
    mangleNames              <- FrontendPassA MangleNamesPass
    translateTypes           <- FrontendPassA TranslateTypesPass
    resolveInstances         <- FrontendPassA ResolveInstancesPass
    select                   <- FrontendPassA SelectPass
    final                    <- FrontendPassA FinalPass
    pure $ concat [
        atDeclId "constructTranslationUnit" constructTranslationUnit
      , atDeclId "typecheckMacros" typecheckMacros
      , atDeclId "applyMacroFallback" applyMacroFallback
      , atDeclId "reparseMacroExpansions" reparseMacroExpansions
      , atDeclId "resolveBindingSpecs" resolveBindingSpecs
      , atDeclIdPair "mangleNames" mangleNames
      , atDeclIdPair "translateTypes" translateTypes
      , atDeclIdPair "resolveInstances" resolveInstances
      , atDeclIdPair "select" select
      , atDeclIdPair "final" final
      , pair "constructTranslationUnit" "typecheckMacros" none
          constructTranslationUnit typecheckMacros
      , pair "typecheckMacros" "applyMacroFallback" (\case
            ToFailed MacroFailed{} -> True
            _otherwise             -> False)
          typecheckMacros applyMacroFallback
      , pair "applyMacroFallback" "reparseMacroExpansions" none
          applyMacroFallback reparseMacroExpansions
      , pair "reparseMacroExpansions" "resolveBindingSpecs" (\case
            ToNotSelected Omitted -> True
            ToExternal            -> True
            _otherwise            -> False)
          reparseMacroExpansions resolveBindingSpecs
      , pair "resolveBindingSpecs" "mangleNames" (\case
            ToFailed MangleNamesFailed{} -> True
            ToSquashed                   -> True
            _otherwise                   -> False)
          resolveBindingSpecs mangleNames
      , pair "mangleNames" "translateTypes" (\case
            ToFailed TranslateTypesFailed{} -> True
            _otherwise                      -> False)
          mangleNames translateTypes
      , pair "translateTypes" "resolveInstances" (\case
            ToFailed ResolveInstancesFailed{} -> True
            _otherwise                        -> False)
          translateTypes resolveInstances
      , pair "resolveInstances" "select" (\case
            ToNotSelected Deselected -> True
            _otherwise               -> False)
          resolveInstances select
      , pair "select" "final" none
          select final
      ]
  where
    none :: Target -> Bool
    none = const False

    atDeclId :: Id p ~ C.DeclId => String -> C.TranslationUnit l p -> [String]
    atDeclId name unit =
      report name $ checkKeysDeclId unit.db

    atDeclIdPair ::
         Id p ~ DeclIdPair
      => String
      -> C.TranslationUnit l p
      -> [String]
    atDeclIdPair name unit =
      report name $ checkKeysDeclIdPair unit.db

    report :: String -> [Violation] -> [String]
    report name violations = [
          name ++ ": " ++ show violation
        | violation <- violations
        ]

    pair ::
         String
      -> String
      -> (Target -> Bool)
      -> C.TranslationUnit l p
      -> C.TranslationUnit l p'
      -> [String]
    pair nameOld nameNew allowed old new =
      report (nameOld ++ " -> " ++ nameNew) $
        checkTransition allowed old.db new.db
