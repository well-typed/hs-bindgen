-- | The dependency graph of the declarations
--
-- The vertices are the declarations ('C.DeclId'). An edge connects a
-- declaration with a declaration it uses, and is labelled with what the user
-- needs to know about it ('Dependency'). The 'DeclUseGraph' directs the edges
-- from the declaration to its users, its transpose 'UseDeclGraph' from the user
-- to the declarations it uses.
--
-- "HsBindgen.Frontend.Analysis.Deps" computes the edges of a declaration.
--
-- Intended for qualified import.
--
-- > import HsBindgen.Frontend.Analysis.DeclUseGraph (DeclUseGraph, Dependency (..), UseDeclGraph)
-- > import HsBindgen.Frontend.Analysis.DeclUseGraph qualified as DeclUseGraph
module HsBindgen.Frontend.Analysis.DeclUseGraph (
    -- * Edges
    Dependency(..)
    -- * Decl-use graph
  , DeclUseGraph -- opaque
  , toDigraph
    -- ** Construction
  , fromVertices
  , insertDeps
  , deleteDeps
  , deleteRevDeps
    -- ** Query
  , getUseSitesTransitively
  , getUseSites
  , getUseSitesNoSelfReferences
    -- * Use-decl graph
  , UseDeclGraph -- opaque
  , fromDeclUseGraph
    -- ** Query
  , getDirectDeps
  , getDeps
  , getTransitiveDeps
  , getStrictTransitiveDeps
    -- ** Visualization
  , renderMermaid
  ) where

import Data.Digraph (Digraph)
import Data.Digraph qualified as Digraph
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import HsBindgen.Errors
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C

{-------------------------------------------------------------------------------
  Edges
-------------------------------------------------------------------------------}

-- | Label of an edge: what the user of a declaration needs to know about it
--
-- The label follows from the C layout, not from what the generated binding
-- needs. The output order, and with it instance resolution, follows the
-- 'NeedsShape' edges: the instances of a Haskell type follow its
-- representation, which follows the C layout.
data Dependency =
    -- | The layout (size, alignment, representation) of the dependent is
    -- determined by the layout of the dependency.
    --
    -- For example, @B@ needs the shape of @A@:
    --
    -- @
    -- typedef int A;
    -- struct B {
    --   A fieldA;
    -- };
    -- @
    --
    -- A layout cannot contain itself, so the 'NeedsShape' edges are acyclic.
    NeedsShape
    -- | The layout of the dependent is independent of the dependency.
    --
    -- For example, @fieldA@ is a /pointer/ to @A@, so @B@ needs the name of @A@
    -- only:
    --
    -- @
    -- typedef int A;
    -- struct B {
    --   A* fieldA;
    -- };
    -- @
    --
    -- The same holds under a block pointer and inside a function type, which
    -- has no layout. Here @B@ is a pointer, and @C@ a function type; both need
    -- the name of @A@ only:
    --
    -- @
    -- typedef int A;
    -- typedef void (*B) (A);
    -- typedef void C (A);
    -- @
    --
    -- C completeness is not the criterion: C allows @typedef struct S T;@ with
    -- an incomplete @S@, yet @T@ needs the shape of @S@.
  | NeedsNameOnly
  deriving stock (Eq, Ord, Show)

{-------------------------------------------------------------------------------
  Decl-use graph
-------------------------------------------------------------------------------}

-- | Edges from each declaration to its users
data DeclUseGraph = DeclUseGraph {
      graph :: Digraph Dependency C.DeclId
    }
  deriving stock (Eq, Show)

toDigraph :: DeclUseGraph -> Digraph Dependency C.DeclId
toDigraph declUseGraph = declUseGraph.graph

{-------------------------------------------------------------------------------
  Decl-use graph: construction
-------------------------------------------------------------------------------}

-- | The given declarations, without edges
fromVertices :: Set C.DeclId -> DeclUseGraph
fromVertices declIds = DeclUseGraph{
      graph = foldl' (flip Digraph.insertVertex) Digraph.empty $
        Set.toList declIds
    }

-- | Insert the edges from the given dependencies to their user
--
-- Panics if the user or one of its dependencies is not a vertex.
insertDeps ::
     HasCallStack
  => C.DeclId                  -- ^ User
  -> [(C.DeclId, Dependency)]  -- ^ Dependencies
  -> DeclUseGraph
  -> DeclUseGraph
insertDeps user deps declUseGraph = DeclUseGraph{
      graph = foldl' aux declUseGraph.graph deps
    }
  where
    aux ::
         Digraph Dependency C.DeclId
      -> (C.DeclId, Dependency)
      -> Digraph Dependency C.DeclId
    aux graph (dep, edge) =
      case Digraph.insertEdgeIfVerticesExist dep edge user graph of
        Digraph.InsertEdgeSuccess graph' -> graph'
        Digraph.InsertEdgeSourceVertexNotFound declId ->
          panicPure $ "source declaration ID not in graph: " ++ show declId
        Digraph.InsertEdgeTargetVertexNotFound declId ->
          panicPure $ "target declaration ID not in graph: " ++ show declId

-- | Delete the edges to the given users, i.e., their dependencies
--
-- For example, when a type is opaqued, it no longer has dependencies.
deleteDeps :: Set C.DeclId -> DeclUseGraph -> DeclUseGraph
deleteDeps declIds declUseGraph = DeclUseGraph{
      graph = Digraph.deleteEdgesTo declIds declUseGraph.graph
    }

-- | Delete the edges from the given declarations, i.e., their uses
--
-- For example, when a type is replaced with an external reference, its users
-- no longer depend on it directly.
deleteRevDeps :: Set C.DeclId -> DeclUseGraph -> DeclUseGraph
deleteRevDeps declIds declUseGraph = DeclUseGraph{
      graph = Digraph.deleteEdgesFrom declIds declUseGraph.graph
    }

{-------------------------------------------------------------------------------
  Decl-use graph: query
-------------------------------------------------------------------------------}

getUseSitesTransitively :: DeclUseGraph -> Set C.DeclId -> Set C.DeclId
getUseSitesTransitively declUseGraph declIds =
    Digraph.reaches declIds declUseGraph.graph

getUseSites :: DeclUseGraph -> C.DeclId -> [(C.DeclId, Dependency)]
getUseSites declUseGraph declId =
    aux $ Digraph.neighbors declId declUseGraph.graph
  where
    aux :: Map C.DeclId (Set Dependency) -> [(C.DeclId, Dependency)]
    aux m = [
        (declId', edge)
      | (declId', edges) <- Map.toList m
      , edge <- Set.elems edges
      ]

getUseSitesNoSelfReferences ::
     DeclUseGraph
  -> C.DeclId
  -> [(C.DeclId, Dependency)]
getUseSitesNoSelfReferences graph declId =
  filter (not . isSelfReference) $ getUseSites graph declId
    where
      isSelfReference :: (C.DeclId, Dependency) -> Bool
      isSelfReference (declId', _usage) = declId == declId'

{-------------------------------------------------------------------------------
  Use-decl graph
-------------------------------------------------------------------------------}

-- | Edges from each declaration to the declarations it uses
data UseDeclGraph = UseDeclGraph {
      graph :: Digraph Dependency C.DeclId
    }
  deriving stock (Eq, Show)

-- | The transpose of the decl-use graph
--
-- The declaration database stores only the decl-use graph. We compute the
-- use-decl graph on demand.
fromDeclUseGraph :: DeclUseGraph -> UseDeclGraph
fromDeclUseGraph declUseGraph = UseDeclGraph{
      graph = Digraph.transpose declUseGraph.graph
    }

{-------------------------------------------------------------------------------
  Use-decl graph: query
-------------------------------------------------------------------------------}

getDirectDeps :: UseDeclGraph -> Set C.DeclId -> Set C.DeclId
getDirectDeps useDeclGraph decls =
    Set.fromList
      [ dep
      | d <- Set.toList decls
      , dep <- Map.keys (Digraph.neighbors d useDeclGraph.graph)
      ]

-- | The direct dependencies of a declaration
getDeps :: UseDeclGraph -> C.DeclId -> [(C.DeclId, Dependency)]
getDeps useDeclGraph declId = [
      (declId', edge)
    | (declId', edges) <- Map.toList $ Digraph.neighbors declId useDeclGraph.graph
    , edge <- Set.elems edges
    ]

getTransitiveDeps :: UseDeclGraph -> Set C.DeclId -> Set C.DeclId
getTransitiveDeps useDeclGraph declIds =
    Digraph.reaches declIds useDeclGraph.graph

getStrictTransitiveDeps :: UseDeclGraph -> Set C.DeclId -> Set C.DeclId
getStrictTransitiveDeps graph declIds =
    getTransitiveDeps graph declIds Set.\\ declIds

{-------------------------------------------------------------------------------
  Use-decl graph: visualization
-------------------------------------------------------------------------------}

renderMermaid :: UseDeclGraph -> String
renderMermaid useDeclGraph = Digraph.renderMermaid opts useDeclGraph.graph
  where
    opts :: Digraph.VisOptions Dependency C.DeclId
    opts = Digraph.VisOptions{
        visVertex = \v -> Digraph.VisVertex{
            label = Just (show v)
          }
      , visEdge   = \e -> Digraph.VisEdge{
            label = Just (show e)
          , style = Digraph.Solid
          }
      , reverseEdges = False
      }
