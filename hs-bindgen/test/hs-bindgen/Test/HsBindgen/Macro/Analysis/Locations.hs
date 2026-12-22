module Test.HsBindgen.Macro.Analysis.Locations (
    tests
  ) where

import Data.Set qualified as Set
import Data.Text (Text)
import Data.Text qualified as Text
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.QuickCheck

import Clang.HighLevel.Types

import HsBindgen.IR.C qualified as C
import HsBindgen.Macro.Analysis.Locations as Locs
import HsBindgen.Macro.Error (MacroParseError (..))
import HsBindgen.Macro.Syntax

{-------------------------------------------------------------------------------
  Tests
-------------------------------------------------------------------------------}

tests :: TestTree
tests = testGroup "Test.HsBindgen.Macro.Analysis.Locations" [
      testProperty "prop_analyseGetLocs" prop_analyseGetLocs
    ]

{-------------------------------------------------------------------------------
  Properties
-------------------------------------------------------------------------------}

-- | If a macro (un)definition is part of an analysis, then we can look up that
-- macro in the analysis result.
prop_analyseGetLocs ::
     [TestMacroDefinition]
  -> [TestMacroUndefinition]
  -> Property
prop_analyseGetLocs (map (.unwrap) -> defs) (map (.unwrap) -> undefs) = conjoin [
      conjoin [ check def.name   def.loc   | def   <- defs ]
    , conjoin [ check undef.name undef.loc | undef <- undefs ]
    ]
  where
    analysis = Locs.analyse defs undefs

    check name loc =
        counterexample ("name = " <> show name) $
        counterexample ("loc = "  <> show loc) $
        counterexample ("getLocs name analysis = " <> show locsMay) $
        case locsMay of
          Nothing   -> property False
          Just locs ->
            tabulate "lookup size" [show (Set.size locs)] $
            loc `Set.member` locs
      where
        locsMay = Locs.getLocs name analysis

newtype TestMacroDefinition = TestMacroDefinition {
    unwrap :: MacroDefinition
  }
  deriving newtype (Show)

instance Arbitrary TestMacroDefinition where
  arbitrary = do
      name <- genName
      loc <- genLoc
      pure $ TestMacroDefinition $ MacroDefinition {
          name  = name
        , loc   = loc
          -- Locations analysis does not depend on @macro@, so we use a
          -- default placeholder
        , macro = Left $ MacroParseError ""
        }
  -- NOTE: shrinker not implemented yet
  shrink _ = []

-- | Generate a macro name
--
-- The number of possible macro names is linear in the size parameter.
genName :: Gen Text
genName = sized $ \n -> do
    i <- chooseInt (0, n `div` 5)
    pure $ Text.pack ("A" ++ show i)

-- | Generate a macro location
--
-- The number of possible locations is linear in the size parameter.
genLoc :: Gen (SingleLoc C.DeclPath)
genLoc = sized $ \n -> do
    i <- chooseInt (0, n)
    pure $ SingleLoc C.InRootHeader i 0 0

newtype TestMacroUndefinition = TestMacroUndefinition {
    unwrap :: MacroUndefinition C.DeclPath
  }
  deriving newtype (Show)

instance Arbitrary TestMacroUndefinition where
  arbitrary = do
      name <- genName
      loc <- genLoc
      pure $ TestMacroUndefinition $ MacroUndefinition {
          name  = name
        , loc   = loc
        }
  -- NOTE: shrinker not implemented yet
  shrink _ = []
