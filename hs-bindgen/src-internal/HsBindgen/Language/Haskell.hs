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
    -- * Module imports
  , Import(..)
    -- * References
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
-- Compare 'HsBindgen.IR.Hs.BaseModuleName', the name of a family of modules.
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

-- | External reference: a name together with the module that exports it
--
-- The module is one that a file defines, so a reference can import it and
-- qualify the name with it. External references come from binding
-- specifications and the runtime, which give the module of each of their
-- types. A name that this @hs-bindgen@ run generates has an
-- 'HsBindgen.IR.Hs.Identifier' instead, also when another base module holds
-- it.
--
-- The index is the Haskell 'Namespace' of the name. Binding specifications and
-- the runtime only give type constructors ('NsTypeConstr').
--
-- TODO <https://github.com/well-typed/hs-bindgen/issues/423>
-- A binding specification could also give a term, such as a macro value that a
-- macro of this @hs-bindgen@ run uses. Its reference would be a variable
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
