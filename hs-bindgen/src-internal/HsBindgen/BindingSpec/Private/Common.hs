-- | Binding specification code that is common across all versions
--
-- This /private/ module may only be used by "HsBindgen.BindingSpec" and
-- sub-modules.
--
-- Intended for qualified import when re-exporting.
--
-- > import HsBindgen.BindingSpec.Private.Common qualified as Common
--
-- Intended for unqualified import otherwise.
module HsBindgen.BindingSpec.Private.Common (
    -- * Trace messages
    BindingSpecReadMsg(..)
  , BindingSpecResolveMsg(..)
  , BindingSpecMergeMsg(..)
  , BindingSpecMsg(..)
    -- * Aeson representation
  , ARepV
  , ARep
  , ARepIso(..)
  , ARepKV(..)
    -- * Omittable
  , Omittable(..)
  , AOmittable(..)
  , AOmittable'
    -- * File API
  , Format(..)
  , getFormat
  , readVersion
  , ParseSpecFunction
  , ParseSpecError(..)
  , readFile
    -- * Hs names
  , MangleCandidateError(..)
  , parseHsName
    -- * Aeson auxiliary functions
  , lookupBy
  , omitWhenNull
  , listToJSON
  , listFromJSON
  , typeOf
  ) where

import Prelude hiding (readFile)

import Control.Applicative (asum)
import Data.Aeson ((.:), (.=))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types qualified as Aeson
import Data.Coerce
import Data.List qualified as List
import Data.Typeable (Typeable, typeRep)
import Data.Yaml qualified as Yaml
import Data.Yaml.Internal qualified
import Text.SimplePrettyPrint ((><))
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.BindingSpec.Private.Version
import HsBindgen.Config.MangleCandidate (MangleCandidate (..))
import HsBindgen.Config.MangleCandidate qualified as MangleCandidate
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Resolve (ResolveHeaderMsg)
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Trace messages
-------------------------------------------------------------------------------}

-- | Load binding specification file trace messages
data BindingSpecReadMsg =
    BindingSpecReadAesonError FilePath String
  | BindingSpecReadYamlError FilePath String
  | BindingSpecReadYamlWarning FilePath String
  | BindingSpecReadParseVersion FilePath AVersion
  | BindingSpecReadCompatibleVersion   FilePath BindingSpecVersion BindingSpecVersion
  | BindingSpecReadIncompatibleVersion FilePath BindingSpecVersion BindingSpecVersion
  | BindingSpecReadNoCompatibleVersion FilePath BindingSpecVersion
  | BindingSpecReadModuleMismatch FilePath Hs.ModuleName Hs.ModuleName
  | BindingSpecReadModuleNotSpecified FilePath
  | BindingSpecReadInvalidCName FilePath Text
  | BindingSpecReadCTypeConflict FilePath C.DeclId C.HashIncludeArg
  | BindingSpecReadHsTypeNameNoRef FilePath (Hs.Name Hs.NsTypeConstr)
  | BindingSpecReadHsTypeConflict FilePath (Hs.Name Hs.NsTypeConstr)
  | BindingSpecReadHashIncludeArg FilePath C.HashIncludeArgMsg
  | BindingSpecReadConvertVersion FilePath BindingSpecVersion BindingSpecVersion
  deriving stock (Show)

instance IsTrace Level BindingSpecReadMsg where
  getDefaultLogLevel = \case
    BindingSpecReadAesonError{}           -> Error
    BindingSpecReadYamlError{}            -> Error
    BindingSpecReadYamlWarning{}          -> Error
    BindingSpecReadParseVersion{}         -> Debug
    BindingSpecReadCompatibleVersion{}    -> Debug
    BindingSpecReadIncompatibleVersion{}  -> Debug
    BindingSpecReadNoCompatibleVersion{}  -> Error
    BindingSpecReadModuleMismatch{}       -> Warning
    BindingSpecReadModuleNotSpecified{}   -> Error
    BindingSpecReadInvalidCName{}         -> Error
    BindingSpecReadCTypeConflict{}        -> Error
    BindingSpecReadHsTypeNameNoRef{}      -> Error
    BindingSpecReadHsTypeConflict{}       -> Error
    BindingSpecReadHashIncludeArg _ x     -> getDefaultLogLevel x
    BindingSpecReadConvertVersion _ f t
      | f <= t                            -> Info
      | otherwise                         -> Notice
  getSource = \case
    BindingSpecReadHashIncludeArg _ x -> getSource x
    _otherwise                        -> HsBindgen
  getTraceId = const "binding-spec-read"

instance PrettyForTrace BindingSpecReadMsg where
  prettyForTrace = \case
    BindingSpecReadAesonError path msg -> PP.hcat [
        "error parsing JSON: "
      , PP.string path
      , ": "
      , PP.string msg
      ]
    BindingSpecReadYamlError path msg ->
      -- 'lines' is used because the error includes newlines
      PP.hangs' ("error parsing YAML: " >< PP.string path) 2 $
        map PP.string $ lines msg
    BindingSpecReadYamlWarning path msg -> PP.hcat [
        "error parsing YAML: "
      , PP.string path
      , ": "
      , PP.string msg
      ]
    BindingSpecReadParseVersion path version ->
      PP.hangs' ("parsing binding specification: " >< PP.string path) 2 [
          "hs-bindgen version: " ><
            prettyForTraceHsBindgenVersion version.bindgen
        , "binding specification version: " ><
            prettyForTrace version.bindingSpec
        ]
    BindingSpecReadCompatibleVersion path parserVersion version ->
      PP.hangs' ("Found a compatible binding specification parser: " >< PP.string path) 2 [
          "parser version: " >< prettyForTrace parserVersion
        , "binding specification version: " >< prettyForTrace version
        ]
    BindingSpecReadIncompatibleVersion path parserVersion version ->
      PP.hangs' ("Found an incompatible binding specification parser: " >< PP.string path) 2 [
          "parser version: " >< prettyForTrace parserVersion
        , "binding specification version: " >< prettyForTrace version
        ]
    BindingSpecReadNoCompatibleVersion path version ->
      PP.hangs' ("Found no compatible binding specification parser: " >< PP.string path) 2 [
          "binding specification version: " >< prettyForTrace version
        ]
    BindingSpecReadModuleMismatch path bsModule curModule ->
      PP.hangs'
        ("binding specification module mismatch: " >< PP.string path)
        2
        [ "binding specification module: " >< prettyForTrace bsModule
        , "current module: " >< prettyForTrace curModule
        ]
    BindingSpecReadModuleNotSpecified path ->
      "module not specified in external binding specification: " >< PP.string path
    BindingSpecReadInvalidCName path t -> PP.hcat [
        "invalid C name in "
      , PP.string path
      , ": "
      , PP.text t
      ]
    BindingSpecReadCTypeConflict path cDeclId header -> PP.hcat [
        "multiple entries in "
      , PP.string path
      , " for C type: "
      , prettyForTrace cDeclId
      , " ("
      , PP.string header.path
      , ")"
      ]
    BindingSpecReadHsTypeNameNoRef path hsIdentifier -> PP.hcat [
        "Haskell identifier in "
      , PP.string path
      , " not referenced by C type: "
      , PP.text hsIdentifier.text
      ]
    BindingSpecReadHsTypeConflict path hsIdentifier -> PP.hcat [
        "multiple entries in "
      , PP.string path
      , " for Haskell type: "
      , PP.text hsIdentifier.text
      ]
    BindingSpecReadHashIncludeArg path msg ->
      prettyForTrace msg >< " in " >< PP.string path
    BindingSpecReadConvertVersion path versionFrom versionTo -> PP.hcat [
        "converting binding specification: "
      , PP.string path
      , " (from version "
      , prettyForTrace versionFrom
      , ", to version "
      , prettyForTrace versionTo
      , ")"
      ]

--------------------------------------------------------------------------------

-- | Resolve binding specification trace messages
data BindingSpecResolveMsg =
    BindingSpecResolveExternalHeader     ResolveHeaderMsg
  | BindingSpecResolvePrescriptiveHeader ResolveHeaderMsg
  | BindingSpecResolveTypeDropped        C.DeclId
  deriving stock (Show)

instance IsTrace Level BindingSpecResolveMsg where
  getDefaultLogLevel = \case
    BindingSpecResolveExternalHeader x
      -- Any warnings/errors that happen while resolving /external/ headers are
      -- 'Info' only: the only consequence is that those headers will then not
      -- match against anything (and we might generate separate warnings/errors
      -- for that anyway while resolving the binding specification).
      | lvl > Info -> Info
      | otherwise  -> lvl
      where
        lvl = getDefaultLogLevel x
    BindingSpecResolvePrescriptiveHeader x ->
      -- However, any errors that happen during /prescriptive/ binding specs
      -- truly are errors.
      getDefaultLogLevel x
    BindingSpecResolveTypeDropped{} -> Info
  getSource = \case
    BindingSpecResolveExternalHeader     x -> getSource x
    BindingSpecResolvePrescriptiveHeader x -> getSource x
    BindingSpecResolveTypeDropped{}        -> HsBindgen
  getTraceId = const "binding-spec-resolve"

instance PrettyForTrace BindingSpecResolveMsg where
  prettyForTrace = \case
    BindingSpecResolveExternalHeader x ->
      PP.hang
        "During resolution of external binding specification:"
        2
        (prettyForTrace x)
    BindingSpecResolvePrescriptiveHeader x ->
      PP.hang
        "During resolution of prescriptive binding specification:"
        2
        (prettyForTrace x)
    BindingSpecResolveTypeDropped cDeclId ->
      "Type dropped: " >< prettyForTrace cDeclId

--------------------------------------------------------------------------------

-- | Merge binding specification trace messages
newtype BindingSpecMergeMsg =
    BindingSpecMergeConflict C.DeclId
  deriving stock (Show)

instance IsTrace Level BindingSpecMergeMsg where
  getDefaultLogLevel = const Error
  getSource          = const HsBindgen
  getTraceId         = const "binding-spec-merge"

instance PrettyForTrace BindingSpecMergeMsg where
  prettyForTrace = \case
    BindingSpecMergeConflict cDeclId ->
      "conflicting binding specifications for C type: "
        >< prettyForTrace cDeclId

--------------------------------------------------------------------------------

-- | All binding specification trace messages
data BindingSpecMsg =
    BindingSpecReadMsg    BindingSpecReadMsg
  | BindingSpecResolveMsg BindingSpecResolveMsg
  | BindingSpecMergeMsg   BindingSpecMergeMsg
  deriving stock    (Show, Generic)
  deriving anyclass (IsTrace Level, PrettyForTrace)

{-------------------------------------------------------------------------------
  Aeson representation
-------------------------------------------------------------------------------}

-- | Kind of Aeson representation version
--
-- Each binding specification version module should define a version as follows,
-- where the name matches the module name.
--
-- > type V1 :: ARepV
-- > data V1 a
--
-- Version modules should always be imported qualified, except that the Aeson
-- representation version should be imported unqualified.
type ARepV = ARepVSimulatedOpenKind -> Star

-- | Internal type used only to simulate an open kind.  Not exported.
data ARepVSimulatedOpenKind

-- | Aeson representation data family
--
-- All Aeson instances should be defined for Aeson representations of types, not
-- the types themselves.  This data family organizes Aeson representations per
-- Aeson representation version.
--
-- Type @ARep v a@ is the Aeson representation for version @v@ of type @a@.
data family ARep (v :: ARepV) a :: Star

-- | Aeson representation that is isomorphic to the type
--
-- @v@ is the Aeson representation version.  Type @ARep v a@ is the Aeson
-- representation for type @a@ for that version.
class ARepIso (v :: ARepV) a where
  fromARep :: ARep v a -> a
  toARep   :: a -> ARep v a

  default fromARep :: Coercible (ARep v a) a => ARep v a -> a
  fromARep = coerce

  default toARep   :: Coercible a (ARep v a) => a -> ARep v a
  toARep = coerce

-- | Aeson representation that encodes a key in addition to the type
--
-- Type @ARepK v a@ is the key that is encoded within Aeson representation
-- @ARep v a@ for version @v@ of type @a@.
class ARepKV (v :: ARepV) a where
  data ARepK v a

  fromARepKV :: ARep v a -> (ARepK v a, a)

  toARepKV :: ARepK v a -> a -> ARep v a

{-------------------------------------------------------------------------------
  Omittable
-------------------------------------------------------------------------------}

-- | Wrapper for types that may be omitted
--
-- This type is isomorphic with 'Maybe'.
--
-- In general, the following conventions are followed:
--
-- * If something is specified, it is required.  It is an error if @hs-bindgen@
--   is unable to satisfy the requirement.
-- * If something is omitted, then @hs-bindgen@ does /not/ generate the
--   corresponding code.  Use of something that is omitted is an error.
-- * If nothing is specified, @hs-bindgen@ generates code using defaults.  This
--   case is /not/ represented by 'Omittable'.
data Omittable a =
    Require a
  | Omit
  deriving stock (Eq, Ord, Generic, Show, Functor)

-- | Aeson representation of 'Omittable'
--
-- A value of type @r@ is required by specifying it as usual.
--
-- A value of type @o@ is omitted by wrapping it in an object as the value for
-- single key @omit@.
--
-- The wrapped types differ because omitted values may not require as much
-- information as required values.
data AOmittable o r = AOmit o | ARequire r
  deriving stock Show

instance
     (Aeson.FromJSON o, Aeson.FromJSON r)
  => Aeson.FromJSON (AOmittable o r)
  where
    parseJSON = \case
      Aeson.Object o | KM.size o == 1 && KM.member "omit" o ->
        AOmit <$> o .: "omit"
      v -> ARequire <$> Aeson.parseJSON v

instance (Aeson.ToJSON o, Aeson.ToJSON r) => Aeson.ToJSON (AOmittable o r) where
  toJSON = \case
    ARequire x -> Aeson.toJSON x
    AOmit    x -> Aeson.object ["omit" .= x]

-- | Aeson representation of 'Omittable' with same omitted and required type
type AOmittable' a = AOmittable a a

{-------------------------------------------------------------------------------
  File API
-------------------------------------------------------------------------------}

-- | Supported specification file formats
data Format =
    FormatJSON
  | FormatYAML

-- | Get format based on filename
--
-- YAML is used if the extension is unknown.
getFormat :: FilePath -> Format
getFormat path
    | ".json" `List.isSuffixOf` path = FormatJSON
    | otherwise                      = FormatYAML

-- | Function that reads a file and gets the 'HsBindgen.BindingSpec.Private.Version.AVersion', which determines how to
-- parse the corresponding 'Aeson.Value'
type ReadVersionFunction =
     Tracer BindingSpecReadMsg
  -> FilePath
  -> IO (Maybe (AVersion, Aeson.Value))

-- | Read a binding specification file, returning the 'BindingSpecVersion' and
-- 'Aeson.Value'
--
-- The format is determined by the filename extension.
readVersion :: ReadVersionFunction
readVersion tracer path = case getFormat path of
    FormatYAML -> readVersionYaml tracer path
    FormatJSON -> readVersionJson tracer path

-- | Read a binding specification JSON file, returning the 'BindingSpecVersion'
-- and 'Aeson.Value'
readVersionJson :: ReadVersionFunction
readVersionJson tracer path = Aeson.eitherDecodeFileStrict' path >>= \case
    Right value -> getAVersionM tracer path value
    Left err -> do
      traceWith tracer $ withCallStack $ BindingSpecReadAesonError path err
      return Nothing

-- | Read a binding specification YAML file, returning the 'BindingSpecVersion'
-- and 'Aeson.Value'
readVersionYaml :: ReadVersionFunction
readVersionYaml tracer path = Yaml.decodeFileWithWarnings path >>= \case
    Right (warnings, value) -> do
      forM_ warnings $ \case
        Data.Yaml.Internal.DuplicateKey jsonPath -> do
          let msg = "duplicate key: " ++ Aeson.formatPath jsonPath
          traceWith tracer $ withCallStack $ BindingSpecReadYamlWarning path msg
      getAVersionM tracer path value
    Left err -> do
      let msg = Yaml.prettyPrintParseException err
      traceWith tracer $ withCallStack $ BindingSpecReadYamlError path msg
      return Nothing

getAVersionM ::
     MonadIO m
  => Tracer BindingSpecReadMsg
  -> FilePath
  -> Aeson.Value
  -> m (Maybe (AVersion, Aeson.Value))
getAVersionM tracer path value = case getAVersion value of
    Right aVersion -> do
      traceWith tracer $ withCallStack $ BindingSpecReadParseVersion path aVersion
      return $ Just (aVersion, value)
    Left err -> do
      traceWith tracer $ withCallStack $ BindingSpecReadAesonError path err
      return Nothing

type ParseSpecFunction spec =
     Tracer BindingSpecReadMsg
  -> BindingSpecCompatibility
  -> Maybe Hs.ModuleName
  -> FilePath
  -> AVersion
  -> Aeson.Value
  -> IO (Either ParseSpecError spec)

data ParseSpecError =
    NoCompatibleParser
  | OtherError

-- | Read a binding specification file
--
-- The format is determined by the filename extension.
readFile ::
     Tracer BindingSpecReadMsg
  -> BindingSpecCompatibility
  -> Maybe Hs.ModuleName
  -> FilePath
  -> ParseSpecFunction spec
  -> IO (Maybe spec)
readFile tracer cmpt mHsModuleName path parseSpec =
    readVersion tracer path >>= \case
      Nothing                -> return Nothing
      Just (aVersion, value) ->
        parseSpec tracer cmpt mHsModuleName path aVersion value >>= \case
          Left e     -> case e of
            NoCompatibleParser -> do
              traceWith tracer $ withCallStack $
                BindingSpecReadNoCompatibleVersion path aVersion.bindingSpec
              pure Nothing
            OtherError -> pure Nothing
          Right spec -> pure (Just spec)

{-------------------------------------------------------------------------------
  Hs names
-------------------------------------------------------------------------------}

data MangleCandidateError =
    MangleCandidateCouldNotMangleError Text
  | MangleCandidateParseError          MangleCandidate.ParseCandidateError

instance PrettyForTrace MangleCandidateError where
  prettyForTrace = \case
    MangleCandidateCouldNotMangleError x -> PP.hsep [
        "Could not mangle:"
      , PP.text x
      ]
    MangleCandidateParseError err -> PP.hsep [
        "Name does not adhere to naming rules:"
      , prettyForTrace err
      ]

parseHsName :: forall ns.
     Hs.SingNamespace ns
  => Proxy ns
  -> Text
  -> Either MangleCandidateError (Hs.Name ns)
parseHsName _ hsNameCandidate =
    case MangleCandidate.parseCandidate mangleCandidateConfig hsNameCandidate of
      Nothing ->
        Left $ MangleCandidateCouldNotMangleError hsNameCandidate
      Just (Left  err) ->
        Left $ MangleCandidateParseError err
      Just (Right hsName) ->
        Right $ hsName
  where
    mangleCandidateConfig :: MangleCandidate Maybe
    mangleCandidateConfig =
      MangleCandidate.mangleCandidateDefault
        -- Names in binding specs are supplied by the user and are expected to
        -- be valid Haskell identifiers. We therefore do not check reserved
        -- names: the user is trusted to avoid them, and checking would reject
        -- names like @type@ that are legitimately used in external packages.
        & #reservedNames .~ mempty

{-------------------------------------------------------------------------------
  Aeson auxiliary functions
-------------------------------------------------------------------------------}

-- 'List.lookup' using a predicate
lookupBy :: (a -> Bool) -> [(a, b)] -> Maybe b
lookupBy p = fmap snd . List.find (p . fst)

-- | Omit empty lists in aeson output
omitWhenNull :: [a] -> Maybe [a]
omitWhenNull xs
    | null xs   = Nothing
    | otherwise = Just xs

-- | Convert list to JSON, with special case for the singleton list
--
-- This results in format that is somewhat more friendly for human consumption.
-- It can however not be used for lists-of-lists.
--
-- See also 'listFromJSON'.
listToJSON :: Aeson.ToJSON a => [a] -> Aeson.Value
listToJSON [x] = Aeson.toJSON x
listToJSON xs  = Aeson.toJSON xs

-- | Inverse to 'listToJSON'
listFromJSON :: forall a.
     (Aeson.FromJSON a, Typeable a)
  => Aeson.Value
  -> Aeson.Parser [a]
listFromJSON value = asum [
      Aeson.withArray (show (typeRep (Proxy @[a]))) parseList value
    , parseSingleton
    ]
  where
    parseList :: Aeson.Array -> Aeson.Parser [a]
    parseList = mapM Aeson.parseJSON . toList

    parseSingleton :: Aeson.Parser [a]
    parseSingleton = List.singleton <$> Aeson.parseJSON value

-- | 'Aeson.Value' constructor name, for use in error messages
typeOf :: Aeson.Value -> String
typeOf = \case
    Aeson.Object{} -> "Object"
    Aeson.Array{}  -> "Array"
    Aeson.String{} -> "String"
    Aeson.Number{} -> "Number"
    Aeson.Bool{}   -> "Bool"
    Aeson.Null     -> "Null"
