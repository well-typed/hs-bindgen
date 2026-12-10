-- | Derived instances of the generated declarations
module HsBindgen.Backend.Hs.Translation.Deriving (
    deriveDecls
  ) where

import Data.Map.Strict qualified as Map

import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.Language.Haskell qualified as Hs

--------------------------------------------------------------------------------

-- | Derive the resolved instances with their default strategy
--
-- An instance with default strategy 'Inst.HsBindgen' is not derived: the
-- translation of the declaration generates it.
deriveDecls ::
     Map Inst.TypeClass Inst.SupportedStrategies
     -- ^ Supported instances of the kind of declaration
  -> Set Inst.TypeClass -- ^ Resolved instances
  -> Hs.Name Hs.NsTypeConstr
  -> [Hs.Decl l]
deriveDecls supInsts insts name = [
      Hs.DeclDeriveInstance Hs.DeriveInstance{
          name     = name
        , clss     = clss
        , strategy = strat
        , comment  = Nothing
        }
    | (clss, supStrats) <- Map.assocs (Map.restrictKeys supInsts insts)
    , Just strat <- [deriveStrat supStrats.defStrategy]
    ]

deriveStrat :: Maybe Inst.Strategy -> Maybe (Hs.Strategy ty)
deriveStrat = \case
    Nothing             -> Nothing
    Just Inst.HsBindgen -> Nothing
    Just Inst.Newtype   -> Just Hs.DeriveNewtype
    Just Inst.Stock     -> Just Hs.DeriveStock
