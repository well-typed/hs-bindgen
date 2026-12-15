-- | Names of the Haskell modules and declarations that an @hs-bindgen@ run
-- generates
--
-- This module should only be used within the @HsBindgen.IR@ hierarchy.  From
-- outside the @HsBindgen.IR@ hierarchy, "HsBindgen.IR.Hs" should be used.
--
-- Within @HsBindgen.IR@, all modules aside from "HsBindgen.IR.Hs" should import
-- this module qualified for consistency.
--
-- > import HsBindgen.IR.Hs.Naming qualified as Hs
module HsBindgen.IR.Hs.Naming (
    -- * Base module names
    BaseModuleName(..)
  , baseModuleNameToString
    -- * Identifiers
  , Identifier(..)
  ) where

import Data.Text qualified as Text
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Imports
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Base module names
-------------------------------------------------------------------------------}

-- | Base module name: the name of a family of modules
--
-- The bindings of a base module go to one module per binding category. With
-- the base module @Generated@, types go to @Generated@, safe imports of
-- functions to @Generated.Safe@, and so on (see
-- 'HsBindgen.Config.Prelims.fromBaseModuleName'). Single-header mode can also
-- put all of them in the one module @Generated@.
--
-- A base module is also the scope in which name mangling checks the Haskell
-- names that it generates for clashes: its names can end up in one module, and
-- its other modules import its types module whole. Names of different base
-- modules may coincide. Single-header mode has one base module, given by
-- @--module@. Library mode gives each unit a base module of its own, with
-- @--module@ as its prefix (see "HsBindgen.Frontend.Placement").
newtype BaseModuleName = BaseModuleName { text :: Text }
  deriving stock (Eq, Generic)
  deriving newtype (IsString, Ord, Show)

instance Default BaseModuleName where
  def = "Generated"

instance PrettyForTrace BaseModuleName where
  prettyForTrace baseModule = PP.text baseModule.text

baseModuleNameToString :: BaseModuleName -> String
baseModuleNameToString baseModule = Text.unpack baseModule.text

{-------------------------------------------------------------------------------
  Identifiers
-------------------------------------------------------------------------------}

-- | A name that this @hs-bindgen@ run generates, with the base module that
-- defines it
--
-- Name mangling gives every declaration an 'Identifier'. It reports a clash
-- only between names of one base module, so in library mode two headers can
-- use the same name (see 'BaseModuleName').
--
-- An 'Identifier' does not say which module holds the binding, because that
-- depends on the binding category: a type goes to the types module, a safe
-- function import to the @Safe@ module, and so on. Only the backend knows the
-- category. It keeps an 'Identifier' of another base module in the reference
-- that prints qualified, and derives the module from the base module when it
-- prints that reference (see 'HsBindgen.Backend.SHs.AST.refModule').
--
-- A declaration that a binding specification replaces gets no 'Identifier'.
-- Its binding holds an 'Hs.ExtRef' instead.
data Identifier = Identifier {
      baseModule :: BaseModuleName
    , name       :: Hs.SomeName
    }
  deriving stock (Eq, Generic, Ord, Show)

instance PrettyForTrace Identifier where
  prettyForTrace identifier = PP.hsep [
      prettyForTrace identifier.name
    , "in base module"
    , prettyForTrace identifier.baseModule
    ]
