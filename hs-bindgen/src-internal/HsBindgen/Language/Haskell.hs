-- | General Haskell language types
--
-- Intended for qualified import.
--
-- > import HsBindgen.Language.Haskell qualified as Hs
module HsBindgen.Language.Haskell (
    -- * Module names
    ModuleName(..)
  , moduleNameFromString
  , moduleNameToString
  , moduleNamePath
  , moduleNameBootPath
    -- * Base module names
  , BaseModuleName(..)
  , baseModuleNameToString
    -- * Module imports
  , Import(..)
    -- * References
  , Identifier(..)
  , ExtRef(..)
    -- * Namespaces
  , Namespace(..)
  , SNamespace(..)
  , namespaceOf
  , SingNamespace(..)
    -- * Namespaced names
  , Name(..)
  , nameToStr
  , SomeName(..)
  , demoteNs
  , assertNs
  ) where

import Data.Foldable qualified as Foldable
import Data.Text qualified as Text
import System.FilePath
import Text.SimplePrettyPrint ((><))
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Errors
import HsBindgen.Imports
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Module names
-------------------------------------------------------------------------------}

-- | Haskell module name: the name of the one module that a file defines
--
-- Example: @HsBindgen.Runtime.LibC@
--
-- Compare 'BaseModuleName', which names a family of modules.
newtype ModuleName = ModuleName { text :: Text }
  deriving stock (Generic)
  -- 'Show' instance valid due to 'IsString' instance
  deriving newtype (Eq, IsString, Ord, Show)

moduleNameFromString :: String -> ModuleName
moduleNameFromString = ModuleName . Text.pack

moduleNameToString :: ModuleName -> String
moduleNameToString moduleName = Text.unpack moduleName.text

moduleNamePath :: ModuleName -> FilePath
moduleNamePath moduleName = moduleNamePathWithoutExt moduleName <.> "hs"

-- | Path of the boot file of a module
moduleNameBootPath :: ModuleName -> FilePath
moduleNameBootPath moduleName = moduleNamePathWithoutExt moduleName <.> "hs-boot"

moduleNamePathWithoutExt :: ModuleName -> FilePath
moduleNamePathWithoutExt moduleName =
    Foldable.foldl' (</>) "" $
      map Text.unpack (Text.splitOn "." moduleName.text)

instance PrettyForTrace ModuleName where
  prettyForTrace moduleName = PP.text moduleName.text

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
-- @--module@. Library mode gives each header unit a base module of its own,
-- with @--module@ as its prefix (see "HsBindgen.Library").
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
  Module imports
-------------------------------------------------------------------------------}

-- | A qualified or unqualified import of a module
data Import =
    -- | Unqualified import, listing the names in use
    UnqualifiedImport ModuleName
    -- | Qualified import possibly with an alias
  | QualifiedImport   ModuleName (Maybe String)
  deriving (Eq, Ord, Show)

{-------------------------------------------------------------------------------
  References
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
-- category. It turns an 'Identifier' of another base module into an 'ExtRef'.
--
-- A declaration that a binding specification replaces gets no 'Identifier'.
-- Its binding holds an 'ExtRef' instead.
data Identifier = Identifier {
      baseModule :: BaseModuleName
    , name       :: SomeName
    }
  deriving stock (Eq, Generic, Ord, Show)

instance PrettyForTrace Identifier where
  prettyForTrace identifier = PP.hsep [
      prettyForTrace identifier.name
    , "in base module"
    , prettyForTrace identifier.baseModule
    ]

-- | External reference: a name together with the module that exports it
--
-- The module is one that a file defines, so a reference can import it and
-- qualify the name with it. External references come from
--
-- * binding specifications and the runtime, which give the module of each of
--   their types, and
-- * the backend, when a binding refers to a name of another base module (see
--   'Identifier').
--
-- The index is the Haskell 'Namespace' of the name: a type constructor
-- ('NsTypeConstr'), or a variable for a macro value of another base module
-- ('NsVar').
data ExtRef (ns :: Namespace) = ExtRef {
      moduleName :: ModuleName
    , name       :: Name ns
    }
  deriving stock (Eq, Generic, Ord, Show)

{-------------------------------------------------------------------------------
  Namespaces
-------------------------------------------------------------------------------}

-- | Namespace
--
-- See section 1.4, "Namespaces" of the Haskell report
-- <https://www.haskell.org/onlinereport/haskell2010/haskellch1.html#x6-130001.4>
data Namespace =
    NsTypeConstr
  | NsConstr
  | NsVar
  deriving (Eq, Ord, Show)

instance PrettyForTrace Namespace where
  prettyForTrace = \case
    NsTypeConstr -> "type constructor"
    NsConstr     -> "data constructor"
    NsVar        -> "variable"

-- | Namespace singleton
data SNamespace :: Namespace -> Star where
  SNsTypeConstr :: SNamespace 'NsTypeConstr
  SNsConstr     :: SNamespace 'NsConstr
  SNsVar        :: SNamespace 'NsVar

deriving stock instance Show (SNamespace ns)

-- | Get the namespace of a namespace singleton
namespaceOf :: SNamespace ns -> Namespace
namespaceOf = \case
    SNsTypeConstr -> NsTypeConstr
    SNsConstr     -> NsConstr
    SNsVar        -> NsVar

-- | Namespace singleton class
class SingNamespace ns where
  singNamespace :: SNamespace ns

instance SingNamespace 'NsTypeConstr where singNamespace = SNsTypeConstr
instance SingNamespace 'NsConstr     where singNamespace = SNsConstr
instance SingNamespace 'NsVar        where singNamespace = SNsVar

{-------------------------------------------------------------------------------
  Namespaced names
-------------------------------------------------------------------------------}

-- | Haskell name created by "HsBindgen.Config.MangleCandidate" with correctness
-- guarantees.
--
-- Also stores information about the Haskell namespace on the type level.
-- Useful locally, to ensure correctness on the type level.
--
-- The constructor is "unsafe", because only the name mangler can ensure that
-- namespace-specific naming rules are honored.
newtype Name (ns :: Namespace) = UnsafeName {
      text :: Text
    }
    deriving stock   (Show, Eq, Ord, Generic)

nameToStr :: Name ns -> String
nameToStr n = Text.unpack n.text

instance SingNamespace ns => PrettyForTrace (Name ns) where
  prettyForTrace x = prettyForTrace $ UnsafeSomeName ns x.text
    where
      ns :: Namespace
      ns = namespaceOf (singNamespace @ns)

-- | Haskell names with information about the Haskell namespace on the value
--   level. Useful when handling names more globally such as in the list of
--   declarations.
--
-- The constructor is "unsafe", because only the name mangler can ensure that
-- namespace-specific naming rules are honored.
data SomeName = UnsafeSomeName {
      ns   :: Namespace
    , text :: Text
    }
  deriving stock (Show, Eq, Ord, Generic)

instance PrettyForTrace SomeName where
  prettyForTrace x = PP.hsep [
      "'" >< PP.text x.text >< "'"
    , "(" >< prettyForTrace x.ns >< ")"
    ]

-- | Remove the type-level namespace information, and store it on the value
--   level.
demoteNs :: forall ns. SingNamespace ns => Name ns -> SomeName
demoteNs name = UnsafeSomeName (namespaceOf $ singNamespace @ns) name.text

-- | Get Haskell name for some name in the expected namespace
--
-- Panics if the stored namespace does not match the expected one.
assertNs ::
     forall ns. (HasCallStack, SingNamespace ns)
  => Proxy ns -> SomeName -> Name ns
assertNs _ nm
    | nm.ns == expected = UnsafeName nm.text
    | otherwise = panicPure $
        "assertNs: namespace mismatch; expected "
          <> show expected <> " but got " <> show nm.ns
  where
    expected :: Namespace
    expected = namespaceOf (singNamespace @ns)
