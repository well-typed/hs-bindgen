{-# LANGUAGE TemplateHaskell #-}

-- | Binding specification format V1
--
-- This is an old version of the binding specification format that is only kept
-- for backwards compatibility with binding specification format V2. See 'parseValue'.
--
-- This /private/ module may only be used by "HsBindgen.BindingSpec.Private.V2".
--
-- Intended for qualified import.
--
-- > import HsBindgen.BindingSpec.Private.V1 (V1)
-- > import HsBindgen.BindingSpec.Private.V1 qualified as V1
module HsBindgen.BindingSpec.Private.V1 (
    -- * Version
    currentBindingSpecVersion
    -- * Types
  , BindingSpec(..)
  , UnresolvedBindingSpec
  , CTypeSpec(..)
  , CEnumSpec(..)
  , HsTypeSpec(..)
  , HsTypeRep(..)
  , HsRecordRep(..)
  , HsNewtypeRep(..)
  , HsFFIType(..)
  , hsSpecFFIType
    -- ** Instances
  , InstanceSpec(..)
    -- * API
    -- ** YAML/JSON
  , parseValue
    -- ** Aeson representation
  , V1
  ) where

import Prelude hiding (readFile)

import Data.Aeson ((.!=), (.:), (.:?))
import Data.Aeson qualified as Aeson
import Data.Aeson.KeyMap qualified as KM
import Data.Aeson.Types qualified as Aeson
import Data.Map.Strict qualified as Map
import Data.Set qualified as Set
import Data.Text qualified as Text
import Text.Read (readMaybe)

import HsBindgen.BindingSpec.Private.Common
import HsBindgen.BindingSpec.Private.Version
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.Orphans ()
import HsBindgen.Util.Tracer

{-------------------------------------------------------------------------------
  Version
-------------------------------------------------------------------------------}

-- | Binding specification version
currentBindingSpecVersion :: BindingSpecVersion
currentBindingSpecVersion = $$(constBindingSpecVersion 1 0)

{-------------------------------------------------------------------------------
  Types
-------------------------------------------------------------------------------}

-- | Binding specification
--
-- This type serves two purposes:
--
-- * A /prescriptive binding specification/ is used to configure how bindings
--   are generated.
-- * An /external binding specification/ is used to specify existing bindings
--   that should be used, /external/ from the module being generated.
--
-- Note that a /generated binding specification/ may be used for either/both of
-- these two purposes.
--
-- The @header@ type parameter determines the representation of header paths.
-- See 'UnresolvedBindingSpec' and 'ResolvedBindingSpec'.
data BindingSpec header = BindingSpec {
      -- | Binding specification module
      --
      -- Each binding specification is specific to a Haskell module.
      --
      -- The module name is optional in prescriptive binding specifications.  If
      -- one is specified, it must match the current module.  If not specified,
      -- the current module is used.
      --
      -- The module name is required in external binding specifications.
      moduleName :: Hs.ModuleName

      -- | C type specifications
      --
      -- A C type is identified using a 'C.DeclId' and a set of headers that
      -- provide the type.  For a given 'C.DeclId', the sets of headers are
      -- disjoint.  The type of this map is therefore equivalent to
      -- @'Map' 'C.DeclId' ('Map' header ('Omittable' t'CTypeSpec'))@, but this
      -- type is used as an optimization.
    , cTypes :: Map C.DeclId [(Set header, Omittable CTypeSpec)]

      -- | Haskell type specifications
    , hsTypes :: Map (Hs.Name Hs.NsTypeConstr) HsTypeSpec
    }

-- | Binding specification with unresolved headers
--
-- The headers are as specified in a C include directive, relative to a
-- directory in the C include search path.
type UnresolvedBindingSpec = BindingSpec C.HashIncludeArg

--------------------------------------------------------------------------------

-- | Binding specification for a C type
data CTypeSpec = CTypeSpec {
      hsName :: Maybe (Hs.Name Hs.NsTypeConstr)
    , enum   :: Maybe CEnumSpec -- ^ Specified for C @enum@ types
    }

--------------------------------------------------------------------------------

-- | C @enum@ specification
data CEnumSpec =
    CEnumOpen   -- ^ C @enum@ may have values other than those declared
  | CEnumClosed -- ^ C @enum@ may only have declared vlaues
  deriving stock (Bounded, Enum)

--------------------------------------------------------------------------------

-- | Binding specification for a Haskell type
data HsTypeSpec = HsTypeSpec {
      -- | Haskell type representation
      hsRep :: Maybe HsTypeRep

       -- | Instance specification
    , instances :: Map Inst.TypeClass (Omittable InstanceSpec)
    }

hsSpecFFIType :: HsTypeSpec -> Maybe HsFFIType
hsSpecFFIType hsSpec = do
    rep <- hsSpec.hsRep
    case rep of
      HsTypeRepNewtype ntRep -> ntRep.ffiType
      _ -> Nothing

--------------------------------------------------------------------------------

-- | Haskell type representation
data HsTypeRep =
    -- | Record representation
    --
    -- A type and constructor is generated using @data@.
    HsTypeRepRecord HsRecordRep

  | -- | Newtype representation
    --
    -- A type and constructor is generated using @newtype@.
    HsTypeRepNewtype HsNewtypeRep

  | -- | Empty data representation
    --
    -- A type but no constructor is generated using @data@.
    HsTypeRepEmptyData

  | -- | Type alias representation
    --
    -- A type is generated using @type@.
    HsTypeRepTypeAlias

-- | Haskell record representation
data HsRecordRep = HsRecordRep {
      constructor :: Maybe (Hs.Name Hs.NsConstr)
    , fields      :: Maybe [Hs.Name Hs.NsVar]
    }

instance Default HsRecordRep where
  def = HsRecordRep{
        constructor = Nothing
      , fields      = Nothing
      }

-- | Haskell newtype representation
data HsNewtypeRep = HsNewtypeRep {
      -- | Constructor name
      constructor :: Maybe (Hs.Name Hs.NsConstr)

      -- | Field name
    , field :: Maybe (Hs.Name Hs.NsVar)

      -- | FFI type
    , ffiType :: Maybe HsFFIType
    }

data HsFFIType = HsFFIType { unwrap :: Hs.ExtRef Hs.NsTypeConstr }

instance Default HsNewtypeRep where
  def = HsNewtypeRep{
        constructor = Nothing
      , field       = Nothing
      , ffiType     = Nothing
      }

{-------------------------------------------------------------------------------
  Types: Instances
-------------------------------------------------------------------------------}

-- | Instance specification
data InstanceSpec = InstanceSpec {
      -- | Strategy used to generate/derive the instance
      --
      -- A 'Nothing' value indicates that @hs-bindgen@ defaults should be used.
      strategy :: Maybe Inst.Strategy

      -- | Instance constraints
      --
      -- If specified, /all/ constraints must be listed.
    , constraints :: [Inst.Constraint]
    }

{-------------------------------------------------------------------------------
  API: YAML/JSON
-------------------------------------------------------------------------------}

parseValue :: ParseSpecFunction UnresolvedBindingSpec
parseValue tracer cmpt mHsModuleName path aVersion value
  | isCompatBindingSpecVersions
      cmpt
      aVersion.bindingSpec
      currentBindingSpecVersion
  = do
      traceWith tracer $ withCallStack $
        BindingSpecReadCompatibleVersion path currentBindingSpecVersion aVersion.bindingSpec
      case Aeson.fromJSON value of
        Aeson.Success arep ->
          case fromABindingSpec mHsModuleName path arep of
            Right (errs, spec) -> do
              mapM_ (traceWith tracer . withCallStack) errs
              return (Right spec)
            Left err -> do
              traceWith tracer (withCallStack err)
              return (Left OtherError)
        Aeson.Error err -> do
          traceWith tracer $ withCallStack $ BindingSpecReadAesonError path err
          return (Left OtherError)
  | otherwise = do
      traceWith tracer $ withCallStack $
        BindingSpecReadIncompatibleVersion path currentBindingSpecVersion aVersion.bindingSpec
      return (Left NoCompatibleParser)

{-------------------------------------------------------------------------------
  Aeson representation
-------------------------------------------------------------------------------}

-- | Aeson representation version
type V1 :: ARepV
data V1 a

-- | Convert from the Aeson representation /for this version/
fromARep' :: ARepIso V1 a => ARep V1 a -> a
fromARep' = fromARep

--------------------------------------------------------------------------------

data instance ARep V1 UnresolvedBindingSpec = ABindingSpec {
      version  :: AVersion
    , hsModule :: Maybe Hs.ModuleName
    , cTypes   :: [AOCTypeSpec]
    , hsTypes  :: [ARep V1 HsTypeSpec]
    }

instance Aeson.FromJSON (ARep V1 UnresolvedBindingSpec) where
  parseJSON = Aeson.withObject "BindingSpec" $ \o -> do
    aBindingSpecVersion  <- o .:  "version"
    aBindingSpecHsModule <- o .:? "hsmodule"
    aBindingSpecCTypes   <- o .:? "ctypes"  .!= []
    aBindingSpecHsTypes  <- o .:? "hstypes" .!= []
    return ABindingSpec{
        version  = aBindingSpecVersion
      , hsModule = fromARep' <$> aBindingSpecHsModule
      , cTypes   = aBindingSpecCTypes
      , hsTypes  = aBindingSpecHsTypes
      }

fromABindingSpec ::
     Maybe Hs.ModuleName
  -> FilePath
  -> ARep V1 UnresolvedBindingSpec
  -> Either BindingSpecReadMsg ([BindingSpecReadMsg], UnresolvedBindingSpec)
fromABindingSpec mHsModuleName path arep = do
    (moduleErrs, hsModuleName) <- case (arep.hsModule, mHsModuleName) of
      (Just bsModule, Just curModule)
        | bsModule == curModule -> return ([], bsModule)
        | otherwise -> return
            ([BindingSpecReadModuleMismatch path bsModule curModule], bsModule)
      (Just bsModule, Nothing) -> return ([], bsModule)
      (Nothing, Just curModule) -> return ([], curModule)
      (Nothing, Nothing) -> Left $ BindingSpecReadModuleNotSpecified path
    let (cTypeErrs, hsNms, bindingSpecCTypes) =
          fromAOCTypeSpecs path arep.cTypes
        (hsTypeErrs, bindingSpecHsTypes) =
          fromAHsTypeSpecs path hsNms arep.hsTypes
    return
      ( moduleErrs ++ cTypeErrs ++ hsTypeErrs
      , BindingSpec{
            moduleName = hsModuleName
          , cTypes     = bindingSpecCTypes
          , hsTypes    = bindingSpecHsTypes
          }
      )

--------------------------------------------------------------------------------

newtype instance ARep V1 Hs.ModuleName = AModuleName Hs.ModuleName
  deriving stock (Show)

instance ARepIso V1 Hs.ModuleName

instance Aeson.FromJSON (ARep V1 Hs.ModuleName) where
  parseJSON = Aeson.withText "ModuleName" $ return . AModuleName . Hs.ModuleName

--------------------------------------------------------------------------------

data instance ARep V1 CTypeSpec = ACTypeSpec {
      headers :: [FilePath]
    , cName   :: Text
    , hsName  :: Maybe (Hs.Name Hs.NsTypeConstr)
    , enum    :: Maybe CEnumSpec
    }

instance Aeson.FromJSON (ARep V1 CTypeSpec) where
  parseJSON = Aeson.withObject "CTypeSpec" $ \o -> do
    aCTypeSpecHeaders <- o .:  "headers" >>= listFromJSON
    aCTypeSpecCName   <- o .:  "cname"
    aCTypeSpecHsName  <- o .:? "hsname"
    aCTypeSpecEnum    <- o .:? "enum"
    return ACTypeSpec{
        headers = aCTypeSpecHeaders
      , cName   = aCTypeSpecCName
      , hsName  = fromARep' <$> aCTypeSpecHsName
      , enum    = fromARep' <$> aCTypeSpecEnum
      }

instance ARepKV V1 CTypeSpec where
  data ARepK V1 CTypeSpec = AKCTypeSpec {
      headers :: [FilePath]
    , cName   :: Text
    }

  fromARepKV arep =
    ( AKCTypeSpec{
          headers = arep.headers
        , cName   = arep.cName
        }
    , CTypeSpec{
          hsName = arep.hsName
        , enum   = arep.enum
        }
    )

  toARepKV k v = ACTypeSpec{
      headers = k.headers
    , cName   = k.cName
    , hsName  = v.hsName
    , enum    = v.enum
    }

instance Aeson.FromJSON (ARepK V1 CTypeSpec) where
  parseJSON = Aeson.withObject "AKCTypeSpec" $ \o -> do
    akCTypeSpecHeaders <- o .: "headers" >>= listFromJSON
    akCTypeSpecCName   <- o .: "cname"
    return AKCTypeSpec{
        headers = akCTypeSpecHeaders
      , cName   = akCTypeSpecCName
      }

type AOCTypeSpec = AOmittable (ARepK V1 CTypeSpec) (ARep V1 CTypeSpec)

fromAOCTypeSpecs ::
     FilePath
  -> [AOCTypeSpec]
  -> ( [BindingSpecReadMsg]
     , Set (Hs.Name Hs.NsTypeConstr)
     , Map C.DeclId [(Set C.HashIncludeArg, Omittable CTypeSpec)]
     )
fromAOCTypeSpecs path =
    fin . foldr auxInsert (Set.empty, [], Map.empty, Set.empty, Map.empty)
  where
    fin ::
         ( Set Text
         , [C.HashIncludeArgMsg]
         , Map C.DeclId (Set C.HashIncludeArg)
         , Set (Hs.Name Hs.NsTypeConstr)
         , Map C.DeclId [(Set C.HashIncludeArg, Omittable CTypeSpec)]
         )
      -> ( [BindingSpecReadMsg]
         , Set (Hs.Name Hs.NsTypeConstr)
         , Map C.DeclId [(Set C.HashIncludeArg, Omittable CTypeSpec)]
         )
    fin (invalids, msgs, conflicts, hsNms, cTypeMap) =
      let invalidErrs = BindingSpecReadInvalidCName path <$> Set.toList invalids
          argErrs = BindingSpecReadHashIncludeArg path <$> msgs
          conflictErrs = [
              BindingSpecReadCTypeConflict path cDeclId header
            | (cDeclId, headers) <- Map.toList conflicts
            , header <- Set.toList headers
            ]
      in  (invalidErrs ++ argErrs ++ conflictErrs, hsNms, cTypeMap)

    auxInsert ::
         AOCTypeSpec
      -> ( Set Text
         , [C.HashIncludeArgMsg]
         , Map C.DeclId (Set C.HashIncludeArg)
         , Set (Hs.Name Hs.NsTypeConstr)
         , Map C.DeclId [(Set C.HashIncludeArg, Omittable CTypeSpec)]
         )
      -> ( Set Text
         , [C.HashIncludeArgMsg]
         , Map C.DeclId (Set C.HashIncludeArg)
         , Set (Hs.Name Hs.NsTypeConstr)
         , Map C.DeclId [(Set C.HashIncludeArg, Omittable CTypeSpec)]
         )
    auxInsert aoCTypeMapping (invalids, msgs, conflicts, hsNms, acc) =
      let (cname, headers, mHsNm, oCTypeSpec) = case aoCTypeMapping of
            ARequire arep ->
              let (k, cTypeSpec) = fromARepKV arep
              in  (k.cName, k.headers, cTypeSpec.hsName, Require cTypeSpec)
            AOmit k -> (k.cName, k.headers, Nothing, Omit)
          (msgs', headers') = bimap ((msgs ++) . concat) Set.fromList $
            unzip (map C.hashIncludeArg headers)
          hsNms' = maybe hsNms (`Set.insert` hsNms) mHsNm
          newV = [(headers', oCTypeSpec)]
      in  case C.parseDeclId cname of
            Nothing ->
              (Set.insert cname invalids, msgs', conflicts, hsNms', acc)
            Just cDeclId ->
              case Map.insertLookupWithKey (const (++)) cDeclId newV acc of
                (Nothing, acc') -> (invalids, msgs', conflicts, hsNms', acc')
                (Just oldV, acc') ->
                  let conflicts' = auxDup cDeclId newV oldV conflicts
                  in  (invalids, msgs', conflicts', hsNms', acc')

    auxDup ::
         C.DeclId
      -> [(Set C.HashIncludeArg, a)]
      -> [(Set C.HashIncludeArg, a)]
      -> Map C.DeclId (Set C.HashIncludeArg)
      -> Map C.DeclId (Set C.HashIncludeArg)
    auxDup cDeclId newV oldV =
      case Set.intersection (mconcat (fst <$> newV)) (mconcat (fst <$> oldV)) of
        commonHeaders
          | Set.null commonHeaders -> id
          | otherwise -> Map.insertWith Set.union cDeclId commonHeaders

--------------------------------------------------------------------------------

newtype instance ARep V1 CEnumSpec = ACEnumSpec CEnumSpec

instance ARepIso V1 CEnumSpec

instance Aeson.FromJSON (ARep V1 CEnumSpec) where
  parseJSON = Aeson.withText "CEnumSpec" $ \t ->
    case Map.lookup t cEnumSpecFromText of
      Just cEnumSpec -> return (ACEnumSpec cEnumSpec)
      Nothing        -> Aeson.parseFail $
        "unknown C enum specification: " ++ Text.unpack t

cEnumSpecToText :: CEnumSpec -> Text
cEnumSpecToText = \case
    CEnumOpen   -> "open"
    CEnumClosed -> "closed"

cEnumSpecFromText :: Map Text CEnumSpec
cEnumSpecFromText = Map.fromList [
      (cEnumSpecToText cEnumSpec, cEnumSpec)
    | cEnumSpec <- [minBound..]
    ]

--------------------------------------------------------------------------------

newtype instance ARep V1 (Hs.Name ns) =
    AHsName (Hs.Name ns)
  deriving stock (Show)

instance ARepIso V1 (Hs.Name ns)

instance Hs.SingNamespace ns => Aeson.FromJSON (ARep V1 (Hs.Name ns)) where
  parseJSON = case Hs.singNamespace @ns of
    Hs.SNsTypeConstr ->
      Aeson.withText "Hs.Name Hs.NsTypeConstr" $ \text ->
        case parseHsName (Proxy @Hs.NsTypeConstr) text of
          Left err ->
            Aeson.parseFail $
              "failed parsing type constructor name: " <> show (prettyForTrace err)
          Right hsName ->
            pure $ AHsName hsName
    Hs.SNsConstr ->
      Aeson.withText "Hs.Name Hs.NsConstr" $ \text ->
        case parseHsName (Proxy @Hs.NsConstr) text of
          Left err ->
            Aeson.parseFail $
              "failed parsing data constructor name: " <> show (prettyForTrace err)
          Right hsName ->
            pure $ AHsName hsName
    Hs.SNsVar ->
      Aeson.withText "Hs.Name Hs.NsVar" $ \text ->
        case parseHsName (Proxy @Hs.NsVar) text of
          Left err ->
            Aeson.parseFail $
              "failed parsing variable name: " <> show (prettyForTrace err)
          Right hsName ->
            pure $ AHsName hsName

--------------------------------------------------------------------------------

data instance ARep V1 HsTypeSpec = AHsTypeSpec {
      hsName    :: Hs.Name Hs.NsTypeConstr
    , hsRep     :: Maybe HsTypeRep
    , instances :: [AOInstanceSpec]
    }

instance Aeson.FromJSON (ARep V1 HsTypeSpec) where
  parseJSON = Aeson.withObject "HsTypeSpec" $ \o -> do
    aHsTypeSpecHsName    <- o .:  "hsname"
    aHsTypeSpecHsRep     <- o .:? "representation"
    aHsTypeSpecInstances <- o .:? "instances" .!= []
    return AHsTypeSpec{
        hsName    = fromARep' aHsTypeSpecHsName
      , hsRep     = fromARep' <$> aHsTypeSpecHsRep
      , instances = aHsTypeSpecInstances
      }

instance ARepKV V1 HsTypeSpec where
  newtype ARepK V1 HsTypeSpec = AKHsTypeSpec { unwrap :: Hs.Name Hs.NsTypeConstr }

  fromARepKV arep =
    ( AKHsTypeSpec arep.hsName
    , HsTypeSpec{
          hsRep     = arep.hsRep
        , instances = fromAOInstanceSpecs arep.instances
        }
    )

  toARepKV k v = AHsTypeSpec{
      hsName    = k.unwrap
    , hsRep     = v.hsRep
    , instances = toAOInstanceSpecs v.instances
    }

fromAHsTypeSpecs ::
     FilePath
  -> Set (Hs.Name Hs.NsTypeConstr)
  -> [ARep V1 HsTypeSpec]
  -> ([BindingSpecReadMsg], Map (Hs.Name Hs.NsTypeConstr) HsTypeSpec)
fromAHsTypeSpecs path hsNms = fin . foldr auxInsert (Set.empty, Map.empty)
  where
    fin ::
         ( Set (Hs.Name Hs.NsTypeConstr)
         , Map (Hs.Name Hs.NsTypeConstr) HsTypeSpec )
      -> ([BindingSpecReadMsg], Map (Hs.Name Hs.NsTypeConstr) HsTypeSpec)
    fin (conflicts, hsTypeMap) =
      let conflictErrs = BindingSpecReadHsTypeConflict path <$>
            Set.toList conflicts
          noRefErrs = BindingSpecReadHsTypeNameNoRef path <$>
            Set.toList (Map.keysSet hsTypeMap `Set.difference` hsNms)
      in  (conflictErrs ++ noRefErrs, hsTypeMap)

    auxInsert ::
         ARep V1 HsTypeSpec
      -> (Set (Hs.Name Hs.NsTypeConstr), Map (Hs.Name Hs.NsTypeConstr) HsTypeSpec)
      -> (Set (Hs.Name Hs.NsTypeConstr), Map (Hs.Name Hs.NsTypeConstr) HsTypeSpec)
    auxInsert arep (conflicts, acc) =
      let (k, hsTypeSpec) = fromARepKV arep
      in  case Map.insertLookupWithKey (\_ n _ -> n) k.unwrap hsTypeSpec acc of
            (Nothing, acc') -> (conflicts,                     acc')
            (Just{},  acc') -> (Set.insert k.unwrap conflicts, acc')

--------------------------------------------------------------------------------

newtype instance ARep V1 HsTypeRep = AHsTypeRep HsTypeRep

instance ARepIso V1 HsTypeRep

instance Aeson.FromJSON (ARep V1 HsTypeRep) where
  parseJSON = fmap AHsTypeRep . parseHsTypeRep
    where
      parseHsTypeRep :: Aeson.Value -> Aeson.Parser HsTypeRep
      parseHsTypeRep = \case
        Aeson.Object o | KM.size o == 1 && KM.member "record" o ->
          HsTypeRepRecord
            <$> Aeson.explicitParseField parseHsRecordRep o "record"
        Aeson.Object o | KM.size o == 1 && KM.member "newtype" o ->
          HsTypeRepNewtype
            <$> Aeson.explicitParseField parseHsNewtypeRep o "newtype"
        v -> Aeson.withText "HsTypeRep" parseHsTypeRepText v

      parseHsTypeRepText :: Text -> Aeson.Parser HsTypeRep
      parseHsTypeRepText t = case t of
        "record"    -> return (HsTypeRepRecord def)
        "newtype"   -> return (HsTypeRepNewtype def)
        "emptydata" -> return HsTypeRepEmptyData
        "typealias" -> return HsTypeRepTypeAlias
        _           ->
          Aeson.parseFail $ "unknown Haskell representation: " ++ Text.unpack t

      parseHsRecordRep :: Aeson.Value -> Aeson.Parser HsRecordRep
      parseHsRecordRep = Aeson.withObject "HsRecordRep" $ \o -> do
        hsRecordRepConstructor <- o .:? "constructor"
        hsRecordRepFields      <- o .:? "fields"
        return HsRecordRep{
            constructor = fromARep' <$> hsRecordRepConstructor
          , fields      = map fromARep' <$> hsRecordRepFields
          }

      parseHsNewtypeRep :: Aeson.Value -> Aeson.Parser HsNewtypeRep
      parseHsNewtypeRep = Aeson.withObject "HsNewtypeRep" $ \o -> do
        hsNewtypeRepConstructor <- o .:? "constructor"
        fields <- o .:? "fields"
        hsNewtypeRepField <- case fields of
          Nothing          -> return Nothing
          Just [fieldName] -> return (Just fieldName)
          Just []          ->
            Aeson.parseFail "newtype representation with no fields"
          Just{}           ->
            Aeson.parseFail "newtype representation with more than one field"
        hsNewtypeRepFFIType <- o .:? "ffitype"
        return HsNewtypeRep{
            constructor = fromARep' <$> hsNewtypeRepConstructor
          , field       = fromARep' <$> hsNewtypeRepField
          , ffiType     = fromARep' <$> hsNewtypeRepFFIType
          }

--------------------------------------------------------------------------------

newtype instance ARep V1 HsFFIType = AHsFFIType HsFFIType

instance ARepIso V1 HsFFIType

instance Aeson.FromJSON (ARep V1 HsFFIType) where
  parseJSON = fmap AHsFFIType . parseFFIType
    where
      parseFFIType = Aeson.withObject "HsFFIType" $ \o -> do
          moduleName <- o .: "hsmodule"
          typeName   <- o .: "hsname"
          pure $ HsFFIType $ Hs.ExtRef {
              moduleName = fromARep' moduleName
            , name = fromARep' typeName
            }

--------------------------------------------------------------------------------

data instance ARep V1 InstanceSpec = AInstanceSpec {
      clss        :: Inst.TypeClass
    , strategy    :: Maybe Inst.Strategy
    , constraints :: [Inst.Constraint]
    }
  deriving stock (Show)

instance Aeson.FromJSON (ARep V1 InstanceSpec) where
  parseJSON = \case
    s@Aeson.String{} -> do
      aInstanceSpecClass <- Aeson.parseJSON s
      let aInstanceSpecStrategy    = Nothing
          aInstanceSpecConstraints = []
      return AInstanceSpec{
          clss        = fromARep' aInstanceSpecClass
        , strategy    = aInstanceSpecStrategy
        , constraints = aInstanceSpecConstraints
        }
    Aeson.Object o -> do
      aInstanceSpecClass       <- o .:  "class"
      aInstanceSpecStrategy    <- o .:? "strategy"
      aInstanceSpecConstraints <- o .:? "constraints" .!= []
      return AInstanceSpec{
          clss        = fromARep' aInstanceSpecClass
        , strategy    = fromARep' <$> aInstanceSpecStrategy
        , constraints = fromARep' <$> aInstanceSpecConstraints
        }
    v -> Aeson.parseFail $
      "expected InstanceSpec String or Object, but encountered " ++ typeOf v

instance ARepKV V1 InstanceSpec where
  newtype ARepK V1 InstanceSpec = AKInstanceSpec { unwrap :: Inst.TypeClass }

  fromARepKV arep =
    ( AKInstanceSpec arep.clss
    , InstanceSpec{
          strategy    = arep.strategy
        , constraints = arep.constraints
        }
    )

  toARepKV k v = AInstanceSpec{
      clss        = k.unwrap
    , strategy    = v.strategy
    , constraints = v.constraints
    }

instance Aeson.FromJSON (ARepK V1 InstanceSpec) where
  parseJSON = fmap (AKInstanceSpec . fromARep') . Aeson.parseJSON

type AOInstanceSpec = AOmittable (ARepK V1 InstanceSpec) (ARep V1 InstanceSpec)

-- duplicates ignored, last value retained
fromAOInstanceSpecs ::
     [AOInstanceSpec]
  -> Map Inst.TypeClass (Omittable InstanceSpec)
fromAOInstanceSpecs xs = Map.fromList . flip map xs $ \case
    ARequire arep -> bimap (.unwrap) Require (fromARepKV arep)
    AOmit    k    -> (k.unwrap, Omit)

toAOInstanceSpecs ::
     Map Inst.TypeClass (Omittable InstanceSpec)
  -> [AOInstanceSpec]
toAOInstanceSpecs instMap = [
      case oInstSpec of
        Require spec -> ARequire $ toARepKV (AKInstanceSpec hsTypeClass) spec
        Omit         -> AOmit (AKInstanceSpec hsTypeClass)
    | (hsTypeClass, oInstSpec) <- Map.toAscList instMap
    ]

--------------------------------------------------------------------------------

newtype instance ARep V1 Inst.TypeClass = ATypeClass Inst.TypeClass
  deriving stock (Show)

instance ARepIso V1 Inst.TypeClass

instance Aeson.FromJSON (ARep V1 Inst.TypeClass) where
  parseJSON = Aeson.withText "TypeClass" $ \t ->
    let s = Text.unpack t
    in  case readMaybe s of
          Just clss -> return (ATypeClass clss)
          Nothing   -> Aeson.parseFail $ "unknown type class: " ++ s

--------------------------------------------------------------------------------

newtype instance ARep V1 Inst.Strategy = AStrategy Inst.Strategy
  deriving stock (Show)

instance ARepIso V1 Inst.Strategy

instance Aeson.FromJSON (ARep V1 Inst.Strategy) where
  parseJSON = Aeson.withText "Strategy" $ \t ->
    case Map.lookup t strategyFromText of
      Just strat -> return (AStrategy strat)
      Nothing    -> Aeson.parseFail $ "unknown strategy: " ++ Text.unpack t

strategyToText :: Inst.Strategy -> Text
strategyToText = \case
    Inst.HsBindgen -> "hs-bindgen"
    Inst.Newtype   -> "newtype"
    Inst.Stock     -> "stock"

strategyFromText :: Map Text Inst.Strategy
strategyFromText = Map.fromList [
      (strategyToText strat, strat)
    | strat <- [minBound..]
    ]

--------------------------------------------------------------------------------

newtype instance ARep V1 Inst.Constraint = AConstraint Inst.Constraint
  deriving stock (Show)

instance ARepIso V1 Inst.Constraint

instance Aeson.FromJSON (ARep V1 Inst.Constraint) where
  parseJSON = Aeson.withObject "Constraint" $ \o -> do
      constraintClass <- o .: "class"
      extRefModule    <- o .: "hsmodule"
      extRefName      <- o .: "hsname"
      let hsName :: Hs.Name Hs.NsTypeConstr
          hsName = fromARep' extRefName
          -- TODO https://github.com/well-typed/hs-bindgen/issues/423
          --
          -- At the moment, we only handle external references to types types.
          -- Later we may support external references to variables (e.g., in
          -- macros).
          constraintRef = Hs.ExtRef{
              moduleName = fromARep' extRefModule
            , name       = hsName
            }
      return $ AConstraint Inst.Constraint{
          clss = fromARep' constraintClass
        , ref  = constraintRef
        }
