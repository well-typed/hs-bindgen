-- | Location analysis for macro (un)definitions
--
-- Intended for qualified import:
--
-- > import HsBindgen.Macro.Analysis.Locations as Locs
module HsBindgen.Macro.Analysis.Locations (
    Analysis
  , analyse
  , getLocs
  ) where

import Data.Map.Strict (Map)
import Data.Map.Strict qualified as Map
import Data.Set (Set)
import Data.Set qualified as Set
import Data.Text (Text)

import Clang.HighLevel.Types (SingleLoc)

import HsBindgen.IR.C qualified as C
import HsBindgen.Macro.Syntax (MacroDefinition (..), MacroUndefinition (..))

-- | Location analysis for macro (un)definitions
--
-- These locations are reported by 'DeclDB' conflict resolution
newtype Analysis = Analysis {
    -- | Mapping of macro name to definition\/undefinition locations
    locs :: Map Text (Set (SingleLoc C.DeclPath))
  }

-- | Aggregates locations for all macro (un)definitions of the same name
analyse :: [MacroDefinition] -> [MacroUndefinition C.DeclPath] -> Analysis
analyse defs undefs = Analysis {
      locs = locs
    }
  where
    defLocs   = Map.fromListWith Set.union [
          (def.name, Set.singleton def.loc)
        | def <- defs
        ]
    undefLocs = Map.fromListWith Set.union [
          (undef.name, Set.singleton undef.loc)
        | undef <- undefs
        ]
    locs      = Map.unionsWith Set.union [
          defLocs
        , undefLocs
        ]

-- | Get all definition\/undefinition locations for a given macro name
--
-- The resulting set is non-empty
getLocs ::
     -- | Macro name
     Text
  -> Analysis
  -> Maybe (Set (SingleLoc C.DeclPath))
getLocs name analysis = Map.lookup name analysis.locs
