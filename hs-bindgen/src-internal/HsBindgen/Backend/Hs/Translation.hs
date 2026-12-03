-- | Low-level translation of the C header to a Haskell module
module HsBindgen.Backend.Hs.Translation (
    generateDeclarations
  , Hs.InstanceMap
    -- * Predicting the output
  , callbackCategory
  , declCategories
  ) where

import Control.Monad.Reader qualified as Reader
import Control.Monad.State qualified as State hiding (MonadState)
import Data.List qualified as List
import Data.List.NonEmpty qualified as NonEmpty
import Data.Map.Strict qualified as Map
import Data.Maybe qualified as Maybe
import Data.Set qualified as Set
import Data.Text qualified as Text
import DeBruijn (Add (..), Idx (..), pattern I2)

import HsBindgen.Backend.Category
import HsBindgen.Backend.Global
import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Backend.Hs.CallConv
import HsBindgen.Backend.Hs.Haddock.Documentation qualified as HsDoc
import HsBindgen.Backend.Hs.Haddock.Translation
import HsBindgen.Backend.Hs.Name qualified as Hs
import HsBindgen.Backend.Hs.Origin qualified as Origin
import HsBindgen.Backend.Hs.Translation.ForeignImport qualified as Hs.ForeignImport
import HsBindgen.Backend.Hs.Translation.Function
import HsBindgen.Backend.Hs.Translation.Instances qualified as Hs
import HsBindgen.Backend.Hs.Translation.Monad (HsM)
import HsBindgen.Backend.Hs.Translation.Monad qualified as HsM
import HsBindgen.Backend.Hs.Translation.Newtype qualified as Hs
import HsBindgen.Backend.Hs.Translation.Structure
import HsBindgen.Backend.Hs.Translation.ToFromFunPtr qualified as ToFromFunPtr
import HsBindgen.Backend.Hs.Translation.Union
import HsBindgen.Backend.SHs.AST qualified as SHs
import HsBindgen.Backend.SHs.Translation qualified as SHs
import HsBindgen.Backend.UniqueSymbol
import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Config.Internal
import HsBindgen.Errors
import HsBindgen.Frontend.MacroFallback
import HsBindgen.Frontend.Pass.Final
import HsBindgen.Frontend.Pass.MangleNames.IsPass
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass (AuxTypes (..))
import HsBindgen.Frontend.Pass.TranslateTypes.SugarInfo (SugarInfos)
import HsBindgen.Frontend.Pass.TranslateTypes.TranslatedMacro (TranslatedMacro (..),
                                                               TranslatedMacroType (..))
import HsBindgen.Frontend.PrettyC qualified as PC
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.AddressStub
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.FunPtrInstance
import HsBindgen.IR.FunSig
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass
import HsBindgen.IR.Translation
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.NameHint

{-------------------------------------------------------------------------------
  Top-level
-------------------------------------------------------------------------------}

-- | Translate C declarations to Haskell declarations
--
-- Returns a pair:
--
-- 1. Per-declaration Haskell declarations, partitioned by binding category.
-- 2. The instance map, recording which types have which instances.
--
-- The instance map starts from the given one, so that the caller can translate
-- the declarations in several groups, as library mode does for its headers.
generateDeclarations ::
     UniqueId
  -> BaseModuleName
  -> SugarInfos
  -> Set BaseModuleName
     -- ^ The source peers of the types module: the base modules whose types
     -- modules it imports with @{-# SOURCE #-}@. Empty outside an import
     -- cycle (see 'callbackCategory').
  -> Hs.InstanceMap
  -> [FunPtrInstance] -- ^ In output order
  -> [C.Decl l Final]
  -> (ByCategory_ [Hs.Decl l], Hs.InstanceMap)
generateDeclarations uniqueId name sugars sourcePeers instanceMap0 insts =
      first (fmap reverse . foldl' partitionBindingCategories mempty)
    . generateDeclarations' env (callbackCategory sourcePeers) instanceMap0 insts
  where
    partitionBindingCategories ::
      ByCategory_ [a] -> WithCategory a  -> ByCategory_ [a]
    partitionBindingCategories xs (WithCategory cat decl) =
      over (lensForCategory cat) (decl :) xs

    supInsts :: Inst.SupportedInstances
    supInsts = def

    env :: HsM.Env
    env = HsM.initEnv uniqueId name supInsts sugars

-- | Internal. Top-level declaration with foreign import category.
data WithCategory a = WithCategory {
    _withCategoryCategory :: Category
  , _withCategoryDecl     :: a
  } deriving (Show)

-- | The category of the code behind callbacks
--
-- The conversions of a callback need the @FFIType@ equations of its argument
-- and result types. A types module with source peers sees their types through
-- boot files, which cannot carry these equations. So the conversions and the
-- @ToFunPtr@ and @FromFunPtr@ instances go to 'CCallback' when there are
-- source peers, and stay in 'CType' otherwise.
callbackCategory :: Set BaseModuleName -> Category
callbackCategory sourcePeers
  | Set.null sourcePeers = CType
  | otherwise            = CTerm CCallback

generateDeclarations' ::
     HsM.Env
  -> Category -- ^ The category of the code behind callbacks
  -> Hs.InstanceMap
  -> [FunPtrInstance]
  -> [C.Decl l Final]
  -> ([WithCategory (Hs.Decl l)], Hs.InstanceMap)
generateDeclarations' env callbackCat instanceMap0 insts decs =
    HsM.runHsM env instanceMap0 $ do
      let -- In the types module, to avoid orphan instances, or in the
          -- callback module (see 'callbackCategory')
          fFIStubsAndFunPtrInstances =
                   [ WithCategory callbackCat d
                   | inst <- insts
                   , d <- ToFromFunPtr.forInstance env.baseModuleName inst
                   ]
      hsDecls <- concat <$> mapM (generateDecs funPtrNewtypes) decs
      pure $ hsDecls ++ fFIStubsAndFunPtrInstances
  where
    funPtrNewtypes :: FunPtrNewtypes
    funPtrNewtypes = Set.fromList [
          name
        | FunPtrInstance{head = HeadNewtype name _} <- insts
        ]

-- | The newtypes with @ToFunPtr@ and @FromFunPtr@ instances
type FunPtrNewtypes = Set Hs.Identifier

{-------------------------------------------------------------------------------
  Declarations
------------------------------------------------------------------------------}

-- TODO <https://github.com/well-typed/hs-bindgen/issues/1758>
-- Take the 'PrescriptiveDeclSpec' into account.
generateDecs ::
     FunPtrNewtypes
  -> C.Decl l Final
  -> HsM [WithCategory (Hs.Decl l)]
generateDecs funPtrNewtypes decl =
    case decl.kind of
      C.DeclStruct struct -> withCategoryM CType $
        structDecs decl struct spec
      C.DeclUnion union -> withCategoryM CType $
        unionDecs decl union spec
      C.DeclEnum enum -> withCategoryM CType $
        enumDecs decl enum spec
      C.DeclUntaggedEnumConstant enumConst -> withCategoryM CType $ do
        untaggedEnumConstantDecs decl enumConst
      C.DeclTypedef typedef -> withCategoryM CType $
        case typedef.typ of
          C.TypedefFun _sig hs ->
            typedefDecs funPtrNewtypes
              (typedefOrigin decl typedef spec) (mkHaddocks decl)
              typedef.names typedef.instances hs
          C.TypedefFunIndirect _indirections _sig auxInsts (auxNames, auxTypes) ->
            typedefFunTypeIndirectionDecs funPtrNewtypes decl typedef
              auxNames auxTypes auxInsts spec
          C.TypedefOther typ ->
            typedefDecs funPtrNewtypes
              (typedefOrigin decl typedef spec) (mkHaddocks decl)
              typedef.names typedef.instances typ.hs
      C.DeclOpaque opaque -> withCategoryM CType $
        opaqueDecs decl spec opaque
      C.DeclFunction function -> do
        let funDeclsWith safety =
              functionDecs safety decl function spec
            -- Declare a function pointer. We can pass this 'FunPtr' to C
            -- functions that take a function pointer of the appropriate type.
            funPtrDecls = fst <$>
                addressStubDecs
                  decl
                  (C.typeOfFunction function)
                  function.addressStub
                  HaskellId
                  spec
        safes   <- withCategoryM (CTerm CSafe)   (funDeclsWith SHs.Safe)
        unsafes <- withCategoryM (CTerm CUnsafe) (funDeclsWith SHs.Unsafe)
        funPtrs <- withCategoryM (CTerm CFunPtr) funPtrDecls
        pure $ safes ++ unsafes ++ funPtrs
      C.DeclMacro macro -> withCategoryM CType $
        macroDecs decl macro spec
      C.DeclGlobal g -> withCategoryM (CTerm CGlobal) $
        global decl g spec
  where
    spec :: PrescriptiveDeclSpec
    spec = decl.ann

    withCategoryM :: Category -> HsM [a] -> HsM [WithCategory a]
    withCategoryM c = fmap (map (WithCategory c))

-- | The categories in which 'generateDecs' puts the declarations of a C
-- declaration
--
-- 'generateDecs' generates at least one declaration in each of these
-- categories, and none in any other. Library mode uses this to predict which
-- modules it writes, so the two functions must agree.
--
-- The @ToFunPtr@ and @FromFunPtr@ instances are not among them:
-- 'generateDeclarations' puts the instances it is given in 'callbackCategory'.
declCategories :: C.Decl l Final -> Set Category
declCategories decl =
    case decl.kind of
      C.DeclStruct{}               -> Set.singleton CType
      C.DeclUnion{}                -> Set.singleton CType
      C.DeclEnum{}                 -> Set.singleton CType
      C.DeclUntaggedEnumConstant{} -> Set.singleton CType
      C.DeclTypedef{}              -> Set.singleton CType
      C.DeclOpaque{}               -> Set.singleton CType
      C.DeclFunction{}             -> Set.fromList $
          map CTerm [CSafe, CUnsafe, CFunPtr]
      C.DeclMacro{}                -> Set.singleton CType
      C.DeclGlobal{}               -> Set.singleton (CTerm CGlobal)

{-------------------------------------------------------------------------------
  Opaque struct and opaque enum
-------------------------------------------------------------------------------}

opaqueDecs ::
     HasCallStack
  => C.Decl l Final
  -> PrescriptiveDeclSpec
  -> C.Opaque Final
  -> HsM [Hs.Decl l]
opaqueDecs decl spec opaque = do
    State.modify' $ #instanceMap %~ Map.insert ident insts
    return $
      Hs.checkInstances (show name) opaque.instances insts $
        mkDecl : staticSizeDecls
  where
    ident :: Hs.Identifier
    ident = decl.id.hsIdent

    name :: Hs.Name Hs.NsTypeConstr
    name = Hs.assertNs (Proxy @Hs.NsTypeConstr) ident.name

    mkDecl :: Hs.Decl l
    mkDecl = Hs.DeclEmpty Hs.EmptyData {
          name      = name
        , origin    = Origin.Decl{
              info = decl.info
            , id   = decl.id
            , kind = Origin.Opaque decl.id.cName.name.kind
            , spec = spec
            }
        , instances = insts
        , comment   = mkHaddocks decl
        }

    -- TODO: <https://github.com/well-typed/hs-bindgen/issues/1528>
    -- Do not generate a 'StaticSize' instance if it is omitted in a
    -- prescriptive binding specification.

    -- We generate a 'StaticSize' instance for C types with known size and
    -- alignment that are made /opaque/ in Haskell bindings by prescribing an
    -- @emptydata@ representation.  This makes it possible to allocate memory
    -- for such a type, necessary to support APIs that require users to manage
    -- the memory.
    (insts, staticSizeDecls)
      | Just (C.OpaqueSize sz al) <- opaque.size =
          ( Set.singleton Inst.StaticSize
          , [ Hs.DeclDefineInstance Hs.DefineInstance{
                  comment      = Nothing
                , instanceDecl =
                    Hs.InstanceStaticSize name Hs.StaticSizeInstance{
                        staticSizeOf    = sz
                      , staticAlignment = al
                      }
                }
            ]
          )
      | otherwise = (Set.empty, [])

{-------------------------------------------------------------------------------
  Enum
-------------------------------------------------------------------------------}

enumDecs ::
     HasCallStack
  => C.Decl l Final
  -> C.Enum Final
  -> PrescriptiveDeclSpec
  -> HsM [Hs.Decl l]
enumDecs decl enum spec = do
    env <- Reader.ask
    nt <- newtypeDec env
    pure $ Hs.checkInstances (show nt.name) enum.instances nt.instances $
      aux env nt
  where
    valueMap :: Map Integer (NonEmpty (C.FieldInfo Final, Hs.Name Hs.NsConstr))
    valueMap = Map.fromListWith (flip (<>)) [ -- preserve source order
        let name :: Hs.Name Hs.NsConstr
            name = Hs.assertNs (Proxy @Hs.NsConstr) constant.info.name.hsName
        in  (constant.value, NonEmpty.singleton (constant.info, name))
      | constant <- enum.constants
      ]

    valueNames :: Map Integer (NonEmpty String)
    valueNames = NonEmpty.map (Hs.nameToStr . snd) <$> valueMap

    mSeqBounds :: Maybe (Hs.Name Hs.NsConstr, Hs.Name Hs.NsConstr)
    mSeqBounds = do
      (minV, minNames) <- fmap (NonEmpty.map snd) <$> Map.lookupMin valueMap
      (maxV, maxNames) <- fmap (NonEmpty.map snd) <$> Map.lookupMax valueMap
      guard $ maxV - minV + 1 == fromIntegral (Map.size valueMap)
      return (NonEmpty.head minNames, NonEmpty.head maxNames)

    newtypeDec :: HsM.Env -> HsM Hs.Newtype
    newtypeDec env = do
        Hs.newtypeDec newtypeName newtypeIdent newtypeConstr newtypeField Hs.NoOverride
          newtypeOrigin newtypeComment candidateInsts knownInsts
      where
        newtypeIdent :: Hs.Identifier
        newtypeIdent = decl.id.hsIdent

        newtypeName :: Hs.Name Hs.NsTypeConstr
        newtypeName = Hs.assertNs (Proxy @Hs.NsTypeConstr) newtypeIdent.name

        newtypeConstr :: Hs.Name Hs.NsConstr
        newtypeConstr = enum.names.dataConstr

        newtypeField :: Hs.Field
        newtypeField = Hs.Field {
              name    = enum.names.field
            , typ     = enum.typ.hs
            , origin  = Origin.GeneratedField
            , comment = Nothing
            }

        newtypeOrigin :: Origin.Decl Origin.Newtype
        newtypeOrigin = Origin.Decl{
              info = decl.info
            , id   = decl.id
            , kind = Origin.Enum enum
            , spec = spec
            }

        newtypeComment :: Maybe HsDoc.Comment
        newtypeComment = mkHaddocks decl

        candidateInsts :: Set Inst.TypeClass
        candidateInsts = Hs.getCandidateInsts env.supportedInstances.enum

        knownInsts :: Set Inst.TypeClass
        knownInsts = Set.fromList $ catMaybes [
            Just Inst.CEnum
          , Just Inst.Generic
          , Just Inst.HasCField
          , Just Inst.HasField
          , Just Inst.HasFieldCompat
          , Just Inst.HasFieldPtr
          , Just Inst.Prim
          , Just Inst.Read
          , Just Inst.ReadRaw
          , Inst.SequentialCEnum <$ mSeqBounds
          , Just Inst.Show
          , Just Inst.StaticSize
          , Just Inst.Storable
          , Just Inst.WriteRaw
          ]

    -- everything in aux is state-dependent
    aux :: HsM.Env -> Hs.Newtype -> [Hs.Decl l]
    aux env nt =
        Hs.DeclNewtype nt
        : marshalDecls
        ++ primDecl
        : optDecls
        ++ cEnumInstanceDecls
        ++ Hs.hasFieldCompatDecs decl.id.hsIdent nt
        ++ Hs.hasFieldPtrDecs decl.id.hsIdent nt
        ++ valueDecls
        ++ completeDecl
      where
        -- Singleton field: 'InstanceCEnum' and its siblings rely on this
        -- struct having exactly one field (the underlying enum integer).
        hsStruct :: Hs.Struct
        hsStruct = Hs.Struct {
              name      = nt.name
            , constr    = nt.constr
            , fields    = [nt.field]
            , instances = nt.instances
            , origin    = Nothing
            , comment   = Nothing
            }

        marshalDecls :: [Hs.Decl l]
        marshalDecls = [
            Hs.DeclDefineInstance Hs.DefineInstance{
                comment      = Nothing
              , instanceDecl =
                  Hs.InstanceStaticSize hsStruct.name Hs.StaticSizeInstance{
                      staticSizeOf    = enum.sizeof
                    , staticAlignment = enum.alignment
                    }
              }
          , Hs.DeclDefineInstance Hs.DefineInstance{
                comment      = Nothing
              , instanceDecl =
                  Hs.InstanceReadRaw hsStruct Hs.ReadRawInstance{
                      readRaw = Hs.Lambda (NameHint "ptr") $
                        Hs.Ap (Hs.StructCon hsStruct) [ Hs.ReadRawByteOff IZ 0 ]
                    }
              }
          , Hs.DeclDefineInstance Hs.DefineInstance{
                comment      = Nothing
              , instanceDecl =
                  Hs.InstanceWriteRaw hsStruct Hs.WriteRawInstance{
                      writeRaw = Hs.Lambda (NameHint "ptr") $ Hs.Lambda (NameHint "s") $
                        Hs.ElimStruct IZ hsStruct.constr (toNameHint nt.field.name ::: VNil) (AS AZ) $
                          Hs.Seq [ Hs.WriteRawByteOff I2 0 IZ ]
                    }
              }
          , Hs.DeclDeriveInstance Hs.DeriveInstance{
                strategy = Hs.DeriveVia (Hs.EquivStorable (Hs.TypRef decl.id.hsIdent))
              , clss     = Inst.Storable
              , name     = nt.name
              , comment  = Nothing
              }
          ]

        primDecl :: Hs.Decl l
        primDecl = Hs.DeclDeriveInstance Hs.DeriveInstance{
              strategy = Hs.DeriveVia nt.field.typ
            , clss     = Inst.Prim
            , name     = nt.name
            , comment  = Nothing
            }

        optDecls :: [Hs.Decl l]
        optDecls = catMaybes [
            case Hs.getDeriveStrat supStrats of
              Nothing    -> Nothing
              Just strat -> Just $ Hs.DeclDeriveInstance Hs.DeriveInstance{
                  name     = nt.name
                , clss     = clss
                , strategy = strat
                , comment  = Nothing
                }
          | (clss, supStrats) <- Map.assocs env.supportedInstances.enum
          ]

        cEnumInstanceDecls :: [Hs.Decl l]
        cEnumInstanceDecls =
          let cEnumDecl = Hs.DeclDefineInstance Hs.DefineInstance{
                  comment      = Nothing
                , instanceDecl =
                    Hs.InstanceCEnum hsStruct $
                      Hs.CEnumInstance nt.field.typ valueNames (isJust mSeqBounds)
                }
              cEnumShowDecl = Hs.DeclDefineInstance Hs.DefineInstance{
                  comment      = Nothing
                , instanceDecl = Hs.InstanceCEnumShow hsStruct
                }
              cEnumReadDecl = Hs.DeclDefineInstance Hs.DefineInstance{
                  comment      = Nothing
                , instanceDecl = Hs.InstanceCEnumRead hsStruct
                }
              sequentialCEnumDecl = case mSeqBounds of
                Just (nameMin, nameMax) -> List.singleton $
                  Hs.DeclDefineInstance Hs.DefineInstance{
                      comment      = Nothing
                    , instanceDecl =
                        Hs.InstanceSequentialCEnum hsStruct $
                          Hs.SequentialCEnumInstance nameMin nameMax
                    }
                Nothing -> []
          in  cEnumDecl : sequentialCEnumDecl ++ [cEnumShowDecl, cEnumReadDecl]

        valueDecls :: [Hs.Decl l]
        valueDecls = [
              Hs.DeclPatSyn Hs.PatSyn{
                  name    = Hs.assertNs (Proxy @Hs.NsConstr) constant.info.name.hsName
                , typ     = Hs.TypRef decl.id.hsIdent
                , constr  = Just nt.constr
                , value   = constant.value
                , origin  = Origin.EnumConstant constant
                , comment = mkHaddocksFieldInfo decl.info constant.info
                }
            | constant <- enum.constants
            ]

        completeDecl :: [Hs.Decl l]
        completeDecl = Maybe.maybeToList $ do
          cSpec     <- spec.cSpec
          cEnumSpec <- cSpec.enum
          guard $ cEnumSpec == BindingSpec.CEnumClosed
          let pragma = Hs.CompletePragma{
                  patterns = [
                      Hs.assertNs (Proxy @Hs.NsConstr) constant.info.name.hsName
                    | constant <- enum.constants
                    ]
                }
          return $ Hs.DeclCompletePragma pragma

{-------------------------------------------------------------------------------
  Typedef
-------------------------------------------------------------------------------}

typedefOrigin ::
     C.Decl l Final
  -> C.Typedef Final
  -> PrescriptiveDeclSpec
  -> Origin.Decl Origin.Newtype
typedefOrigin decl typedef spec = Origin.Decl{
      info = decl.info
    , id   = decl.id
    , kind = Origin.Typedef typedef
    , spec = spec
    }

-- | Newtype for a typedef, or for the auxiliary type of a typedef
typedefDecs ::
     HasCallStack
  => FunPtrNewtypes
  -> Origin.Decl Origin.Newtype
  -> Maybe HsDoc.Comment
  -> NewtypeNames
  -> Set Inst.TypeClass -- ^ Instances computed by @ResolveInstances@
  -> Hs.Type            -- ^ The type the newtype wraps
  -> HsM [Hs.Decl l]
typedefDecs funPtrNewtypes origin comment names annotation hsType = do
    env <- Reader.ask
    nt <- newtypeDec env
    pure $ Hs.checkInstances (show nt.name) annotation nt.instances $
      aux env nt
  where
    newtypeDec :: HsM.Env -> HsM Hs.Newtype
    newtypeDec env = do
        Hs.newtypeDec newtypeName newtypeIdent newtypeConstr newtypeField Hs.NoOverride
          origin comment candidateInsts knownInsts
      where
        newtypeConstr :: Hs.Name Hs.NsConstr
        newtypeConstr = names.dataConstr

        newtypeField :: Hs.Field
        newtypeField = Hs.Field {
              name    = names.field
            , typ     = hsType
            , origin  = Origin.GeneratedField
            , comment = Nothing
            }

        candidateInsts :: Set Inst.TypeClass
        candidateInsts = Hs.getCandidateInsts env.supportedInstances.typedef

        knownInsts :: Set Inst.TypeClass
        knownInsts = Set.fromList $ catMaybes [
            Inst.FromFunPtr <$ guard hasFunPtrInstances
          , Just Inst.Generic
          , Just Inst.HasCField
          , Just Inst.HasField
          , Just Inst.HasFieldCompat
          , Just Inst.HasFieldPtr
          , Inst.ToFunPtr <$ guard hasFunPtrInstances
          ]

    newtypeName :: Hs.Name Hs.NsTypeConstr
    newtypeName = Hs.assertNs (Proxy @Hs.NsTypeConstr) newtypeIdent.name

    newtypeIdent :: Hs.Identifier
    newtypeIdent = origin.id.hsIdent

    -- The instances themselves are generated at the end of the module
    hasFunPtrInstances :: Bool
    hasFunPtrInstances = newtypeIdent `Set.member` funPtrNewtypes

    -- everything in aux is state-dependent
    aux :: HsM.Env -> Hs.Newtype -> [Hs.Decl l]
    aux env nt =
        Hs.DeclNewtype nt
        : optDecls
        ++ Hs.hasFieldCompatDecs newtypeIdent nt
        ++ Hs.hasFieldPtrDecs newtypeIdent nt
      where
        optDecls :: [Hs.Decl l]
        optDecls = catMaybes [
            case Hs.getDeriveStrat supStrats of
              Nothing    -> Nothing
              Just strat -> Just $ Hs.DeclDeriveInstance Hs.DeriveInstance{
                  name     = nt.name
                , clss     = clss
                , strategy = strat
                , comment  = Nothing
                }
          | (clss, supStrats) <- Map.assocs env.supportedInstances.typedef
          , clss `Set.member` nt.instances
          ]

-- | Typedef around function type indirection
--
-- For example, given
--
-- > typedef void (*f)(int x, int y);
--
-- We want to generate /two/ types:
--
-- > newtype F_Aux = F_Aux (FC.CInt -> FC.CInt -> IO ())
-- > newtype F     = F (Ptr.FunPtr F_Aux)
--
-- so that @F_Aux@ can be given @ToFunPtr@/@FromFunPtr@ instances.
typedefFunTypeIndirectionDecs ::
     HasCallStack
  => FunPtrNewtypes
  -> C.Decl l Final
  -> C.Typedef Final
  -> AuxNames
  -> AuxTypes
  -> Set Inst.TypeClass -- ^ Instances of the auxiliary newtype
  -> PrescriptiveDeclSpec
  -> HsM [Hs.Decl l]
typedefFunTypeIndirectionDecs
  funPtrNewtypes origDecl origTypedef auxNames auxTypes auxInsts origSpec =
    (++)
      <$> typedefDecs funPtrNewtypes auxOrigin
            (mkHaddocksAux origDecl) auxNames.newtypeNames auxInsts
            auxTypes.funType
      <*> typedefDecs funPtrNewtypes
            (typedefOrigin origDecl origTypedef origSpec)
            (mkHaddocks origDecl) origTypedef.names origTypedef.instances
            auxTypes.mainType
  where
    auxOrigin :: Origin.Decl Origin.Newtype
    auxOrigin = Origin.Decl{
          info = origDecl.info
        , id   = auxDeclIdPair
        , kind = Origin.Aux
        , spec = auxSpec
        }

    -- TODO <https://github.com/well-typed/hs-bindgen/issues/1379>
    -- The name of this auxiliary type should be configurable.
    auxDeclIdPair :: DeclIdPair
    auxDeclIdPair = DeclIdPair{
          cName  = origDecl.id.cName
          -- Still refer to the /original/ C decl...?
        , hsIdent = Hs.Identifier
            origDecl.id.hsIdent.baseModule
            (Hs.demoteNs auxNames.typeConstr)
        }

    -- TODO <https://github.com/well-typed/hs-bindgen/issues/1379>
    -- We should think about prescriptive binding specs for _Aux types.
    auxSpec :: PrescriptiveDeclSpec
    auxSpec = PrescriptiveDeclSpec{
          cSpec  = Nothing
        , hsSpec = Nothing
        }

{-------------------------------------------------------------------------------
  Macros
-------------------------------------------------------------------------------}

macroDecs ::
     C.Decl l Final
  -> TranslatedMacro Final l
  -> PrescriptiveDeclSpec
  -> HsM [Hs.Decl l]
macroDecs decl checkedMacro spec =
    case checkedMacro of
      TMacroType  ty       -> macroDecsTypedef decl ty spec
      TMacroValue val      -> pure $ macroVarDecs decl (Hs.MacroValueTranslated val)
      TMacroRaw   fallback -> pure $ macroVarDecs decl (Hs.MacroValueRaw fallback.raw)

macroDecsTypedef ::
     forall l. HasCallStack
  => C.Decl l Final
  -> TranslatedMacroType Final
  -> PrescriptiveDeclSpec
  -> HsM [Hs.Decl l]
macroDecsTypedef decl macroType spec = do
    env <- Reader.ask
    nt <- newtypeDec env
    pure $ Hs.checkInstances (show nt.name) macroType.instances nt.instances $
      aux env nt
  where
    newtypeDec :: HsM.Env -> HsM Hs.Newtype
    newtypeDec env = do
        Hs.newtypeDec newtypeName newtypeIdent newtypeConstr newtypeField (Hs.Override macroType.ffiType)
          newtypeOrigin newtypeComment candidateInsts knownInsts
      where
        newtypeIdent :: Hs.Identifier
        newtypeIdent = decl.id.hsIdent

        newtypeName :: Hs.Name Hs.NsTypeConstr
        newtypeName = Hs.assertNs (Proxy @Hs.NsTypeConstr) newtypeIdent.name

        newtypeConstr :: Hs.Name Hs.NsConstr
        newtypeConstr = macroType.names.dataConstr

        newtypeField :: Hs.Field
        newtypeField = Hs.Field{
            name    = macroType.names.field
          , typ     = macroType.typ
          , origin  = Origin.GeneratedField
          , comment = Nothing
          }

        newtypeOrigin :: Origin.Decl Origin.Newtype
        newtypeOrigin = Origin.Decl {
              info = decl.info
            , id   = decl.id
            , kind = Origin.Macro $ macroType
            , spec = spec
            }

        newtypeComment :: Maybe HsDoc.Comment
        newtypeComment = mkHaddocks decl

        candidateInsts :: Set Inst.TypeClass
        candidateInsts = Hs.getCandidateInsts env.supportedInstances.typedef

        knownInsts :: Set Inst.TypeClass
        knownInsts = Set.fromList [
              Inst.HasCField
            , Inst.HasField
            , Inst.HasFieldCompat
            , Inst.HasFieldPtr
            , Inst.Generic
            ]

    -- everything in aux is state-dependent
    aux :: HsM.Env -> Hs.Newtype -> [Hs.Decl l]
    aux env nt =
        Hs.DeclNewtype nt
        : optDecls
        ++ Hs.hasFieldCompatDecs decl.id.hsIdent nt
        ++ Hs.hasFieldPtrDecs decl.id.hsIdent nt
      where
        optDecls :: [Hs.Decl l]
        optDecls = catMaybes [
            case Hs.getDeriveStrat supStrats of
              Nothing    -> Nothing
              Just strat -> Just $ Hs.DeclDeriveInstance Hs.DeriveInstance{
                  name     = nt.name
                , clss     = clss
                , strategy = strat
                , comment  = Nothing
                }
          | (clss, supStrats) <- Map.assocs env.supportedInstances.typedef
          , clss `Set.member` nt.instances
          ]

{-------------------------------------------------------------------------------
  Globals
-------------------------------------------------------------------------------}

-- | === Global variables
--
-- For by-reference foreign imports, @capi@ vs @ccall@ makes no difference:
-- @ghc@ does not create a wrapper. For non-extern non-static globals however it
-- is important that the header is imported /somewhere/, otherwise the global
-- variable is not linked in; we therefore add an explicit import. It is
-- important that we don't import such headers more than once, but this is taken
-- care of in @csources@.
--
-- On Windows, simply generating a foreign import of a global variable's address
-- can lead to errors (see #898). For example, given a global @int
-- simpleGlobal@, the following foreign import might cause an error:
--
-- > foreign import capi safe "&simpleGlobal" simpleGlobal :: Ptr CInt
--
-- So, instead we generate a /stub/ function that simply returns the address of
-- the global variable ...
--
-- > /* get_simpleGlobal */
-- > __attribute__ ((const)) signed int *abc949ab (void) {
-- >   return &simpleGlobal;
-- > }
--
-- ... and then create a foreign import for the stub. Note that the name of the
-- stub function is mangled, though the original name of the stub function is
-- included in a comment before the stub.
--
-- > foreign import ccall unsafe "hs_bindgen_abc949ab" hs_bindgen_abc949ab :: IO (Ptr CInt)
--
-- Note that stub function also has a @const@ function attribute to emphasise
-- that the function always returns the same address throughout the lifetime of
-- the program. This means we could omit the 'IO' from the foreign import to
-- make it a pure foreign import. Instead, we make the foreign import impure and
-- we generate an additional pure Haskell function that safely unsafely runs the
-- 'IO'.
--
-- > {-# NOINLINE simpleGlobal #-}
-- > global :: Ptr CInt
-- > global = unsafePerformIO hs_bindgen_abc949ab
--
-- === Global /constant/ (i.e., @const@) variables
--
-- We generate bindings for these as we would generate bindings for non-constant
-- global variables.
--
-- However, if the type of the global constant has a 'Foreign.Storable.Storable' instance, we
-- also generate an additional \"getter\" function in Haskell land that returns
-- precisely the value of the constant rather than a /pointer/ to the value.
global ::
     forall l.
     C.Decl l Final
  -> C.Global Final
  -> PrescriptiveDeclSpec
  -> HsM [Hs.Decl l]
global decl g _spec = do
    insts <- getInsts
    -- Generate getter if the type is @const@-qualified. We inspect the /erased/
    -- type because we want to see through newtypes as well.
    --
    -- We must have a storable instance available without any constraints.
    --
    -- We are generating a binding for a global variable here. This binding must
    -- be marked NOINLINE, so that it will be evaluated at most once. /If/ we
    -- have a Storable instance, but that storable instance has a superclass
    -- constraint, then we could _in principle_ add that superclass constraint
    -- as a constraint to the type of the global, but this would then turn the
    -- global into a function instead.
    --
    -- TODO <https://github.com/well-typed/hs-bindgen/issues/993>
    -- We should check that the Storable instance has no superclass constraints.
    Hs.checkInstances (show decl.id.hsIdent.name) g.instances insts <$>
      if C.isErasedTypeConstQualified g.typ.c && Inst.Storable `elem` insts then do
        (stubDecs :: [Hs.Decl l], pureStubName :: Hs.TermName) <- getStubDecsWith GlobalUniqueId
        let constGetterOfType :: [Hs.Decl l]
            constGetterOfType = constGetter g.typ.hs decl pureStubName
        pure (stubDecs ++ constGetterOfType)
      -- Otherwise, do not generate a getter
      else do
        fst <$> getStubDecsWith HaskellId
  where
    getStubDecsWith :: RunnerNameSpec -> HsM ([Hs.Decl l], Hs.TermName)
    getStubDecsWith x =
      addressStubDecs decl g.typ.c g.addressStub x _spec

    getInsts :: HsM (Set Inst.TypeClass)
    getInsts = do
        st <- State.get
        pure $ Hs.getInstances
          st.instanceMap
          (Set.singleton Inst.Storable)
          [g.typ.hs]

-- | Getter for a constant (i.e., @const@) global variable
--
-- > simpleGlobal :: CInt
-- > simpleGlobal = unsafePerformIO (peek simpleGlobal)
--
-- We only generate a getter function if the type of the global constant has a
-- 'Foreign.Storable.Storable' instance. In such cases, a user of the generated bindings should
-- use the foreign import of the stub function instead. Most notably, arrays of
-- unknown size do not have a 'Foreign.Storable.Storable' instance.
constGetter ::
     Hs.Type
  -> C.Decl l Final
  -> Hs.TermName
  -> [Hs.Decl l]
constGetter ty decl pureStubName = singleton getterDecl
  where
    -- *** Getter ***
    --
    -- The "getter" peeks the value from the pointer
    getterDecl :: Hs.Decl l
    getterDecl = Hs.DeclVar $ Hs.Var {
          name    = Hs.ExportedName getterName
        , typ     = getterType
        , expr    = getterExpr
        , pragmas = [SHs.NOINLINE]
        , comment = Nothing
        }

    getterName = Hs.assertNs (Proxy @Hs.NsVar) decl.id.hsIdent.name
    getterType = SHs.translateType decl.id.hsIdent.baseModule ty
    getterExpr = SHs.eBindgenGlobal IO_unsafePerformIO
                `SHs.EApp` (SHs.eBindgenGlobal PtrConst_peek
                `SHs.EApp` SHs.EFree pureStubName)

data RunnerNameSpec =
      -- | The runner is public (i.e, "exported"), and we give it the human
      --   readable Haskell ID.
      HaskellId
      -- | The runner is internal (i.e., "not exported"), so we use a globally
      --   unique identifier containing a hash.
    | GlobalUniqueId

-- | Create a stub C function that returns the address of a given declaration,
-- and create a binding to that stub C function.
--
-- See 'global' and @globalConst@ for example uses.
--
-- This function returns a pair @(stubDecs, stubImportName)@:
--
-- * @stubDecs@: a list of declarations for the pure\/impure stub.
--
-- * @pureStubName@: the identifier of the /pure/ stub.
addressStubDecs ::
     C.Decl l Final   -- ^ The given declaration
  -> C.Type Final     -- ^ The type of the given declaration
  -> AddressStub      -- ^ Its address, as the stub returns it
  -> RunnerNameSpec
  -> PrescriptiveDeclSpec
  -> HsM ( [Hs.Decl l]
         , Hs.TermName
         )
addressStubDecs decl ty stub runnerNameSpec _spec = do
    env <- Reader.ask
    pure $ aux env
  where
    aux :: HsM.Env -> ([Hs.Decl l],  Hs.TermName)
    aux env = (foreignImport ++ runnerDecls, runnerName)
      where
        -- *** Stub (impure) ***
        stubImportType :: Hs.Type
        stubImportType = Hs.IO stub.typ

        stubSymbol :: UniqueSymbol
        stubSymbol = globallyUnique env.uniqueId env.baseModuleName $ "get_" ++ varName

        stubName :: Hs.TermName
        stubName = Hs.InternalName stubSymbol

        varName :: String
        varName = Text.unpack $ decl.id.cName.name.text

        -- | The C stub return type.
        --
        -- If that type references an untagged struct\/union\/enum, then the C type
        -- can not be pretty-printed because there is no name to refer to. In such
        -- cases we use @void *@ instead, or @const void *@ if the original type was
        -- additionally const-qualified.
        cStubType :: C.Type Final
        cStubType =
              C.TypePointers 1
            $ if referencesUntagged ty
              then if C.isErasedTypeConstQualified ty
                  then C.TypeQual C.QualConst C.TypeVoid
                  else C.TypeVoid
              else ty

        prettyStub :: String
        prettyStub = concat [
              "/* ", stubSymbol.source, " */\n"
            , PC.prettyFunDefn stubDecl ""
            ]

        stubDecl :: PC.FunDefn
        stubDecl =
            PC.withArgs [] $ \args' ->
              PC.FunDefn stubSymbol.unique cStubType C.HaskellPureFunction args' $
                PC.CSList $
                PC.CSStatement
                  (PC.ExpressionStatement $ PC.Return $ PC.Address $ PC.NamedVar varName)
                  PC.CSNil

        cWrapper :: CWrapper
        cWrapper = CWrapper {
              definition = prettyStub
            }

        foreignImport :: [Hs.Decl l]
        foreignImport =
            Hs.ForeignImport.foreignImportDec
              (Hs.ForeignImport.FunName stubSymbol)
              []
              Hs.ForeignImport.FunRes{
                  hsType  = stubImportType
                , ffiType = Hs.FFIResIO stub.ffiType
                }
              (uniqueCDeclName stubSymbol)
              (CallConvUserlandCapi cWrapper)
              (Origin.Global ty)
              -- These imports can be unsafe. We're binding to simple address stubs,
              -- so there are no callbacks into Haskell code. Moreover, they are
              -- short running code.
              SHs.Unsafe

        -- *** Stub (pure) ***

        runnerDecls :: [Hs.Decl l]
        runnerDecls = singleton runnerDecl

        runnerDecl :: Hs.Decl l
        runnerDecl = Hs.DeclVar $ Hs.Var {
              name    = runnerName
            , typ     = runnerType
            , expr    = runnerExpr
            , pragmas = [SHs.NOINLINE]
            , comment = mbComment <> mbUniqueSymbolComment
            }

        mbComment :: Maybe HsDoc.Comment
        mbComment = mkHaddocks decl

        mbUniqueSymbolComment :: Maybe HsDoc.Comment
        mbUniqueSymbolComment = case runnerName of
          Hs.ExportedName _ -> Nothing
          Hs.InternalName x -> Just $ HsDoc.uniqueSymbol x

        name :: Hs.SomeName
        name = decl.id.hsIdent.name

        uniquify :: Text -> UniqueSymbol
        uniquify = globallyUnique env.uniqueId env.baseModuleName . Text.unpack

        runnerName :: Hs.TermName
        runnerName = case runnerNameSpec of
            HaskellId      -> Hs.ExportedName $ Hs.assertNs (Proxy @Hs.NsVar) name
            GlobalUniqueId -> Hs.InternalName $ uniquify name.text

        runnerType = SHs.translateType decl.id.hsIdent.baseModule stub.typ
        runnerExpr = SHs.eBindgenGlobal IO_unsafePerformIO
                    `SHs.EApp` SHs.EFree stubName

-- | Does the C type reference an untagged struct\/union\/enum?
--
-- If so, then the C type can not be pretty-printed because there is no name to
-- refer to.
--
-- This function looks trough macro references. Macro invocations are expanded
-- by the C compiler, so whatever a macro invocation expands to (i.e., its
-- underlying type) should also not reference untagged structs\/unions\/enums.
referencesUntagged ::
     forall p. (
       HasCallStack
     , Id p ~ DeclIdPair
     , MacroId p ~ DeclIdPair
     , ExtBinding p ~ BindingSpec.ResolvedExtBinding
     , MacroUnderlying p ~ C.Type p
     )
  => C.Type p
  -> Bool
referencesUntagged = go
  where
    go :: C.Type p -> Bool
    go = \case
        C.TypePrim _pty -> False
        C.TypeComplex _pty -> False
        C.TypeRef ref ->
          -- a struct or union can be untagged
          (refDeclId ref).isUnnamed
        C.TypeEnum ref ->
          -- an enum can be untagged
          (refDeclId ref.name).isUnnamed
        C.TypeMacro ref -> case ref.name of
          -- the binding replaces the macro itself, which always has a name. We
          -- do not look through a macro that a binding replaces.
          RefExt{} -> False
          RefLocal macroId
            | macroId.cName.isUnnamed
            -> panicPure "macros can not be unnamed"
            -- NOTE: macros are expanded by the C preprocessor, so if
            -- pretty-print a macro name then we should make sure that it does
            -- not expand to a type that references an untagged type
            | go ref.underlying
            -> panicPure "macros can not expand to types that reference untagged types"
            | otherwise
            -> False
        C.TypeTypedef ref -> case ref.name of
          -- the binding replaces the typedef itself, which always has a name
          RefExt{} -> False
          RefLocal typedefId
            | typedefId.cName.isUnnamed
            -> panicPure "typedefs can not be unnamed"
            | otherwise
            -> False
        C.TypePointers _n ty -> go ty
        C.TypeConstArray _n ty -> go ty
        C.TypeIncompleteArray ty -> go ty
        C.TypeFun sig ->
          any goTypeFunArg sig.args || go sig.res
        C.TypeVoid -> False
        C.TypeBlock ty -> go ty
        C.TypeQual _qual ty -> go ty

    goTypeFunArg :: C.TypeFunArg p -> Bool
    goTypeFunArg arg = go arg.typ

    -- The C declaration that a reference refers to, also when an external
    -- binding replaces it
    refDeclId :: RefId p -> C.DeclId
    refDeclId = \case
        RefLocal declIdPair -> declIdPair.cName
        RefExt   ext        -> ext.cName

{-------------------------------------------------------------------------------
  Macro
-------------------------------------------------------------------------------}

macroVarDecs :: C.Decl l Final -> Hs.MacroValue l -> [Hs.Decl l]
macroVarDecs decl value = [
      Hs.DeclMacroValue Hs.MacroBinding{
          name    = Hs.assertNs (Proxy @Hs.NsVar) decl.id.hsIdent.name
        , value   = value
        , comment = mkHaddocks decl
        }
    ]

{-------------------------------------------------------------------------------
  Untagged Enum Constants
-------------------------------------------------------------------------------}

untaggedEnumConstantDecs ::
     HasCallStack
  => C.Decl l Final
  -> C.UntaggedEnumConstant Final
  -> HsM [Hs.Decl l]
untaggedEnumConstantDecs decl enumConstant = do
    pure aux
  where
    aux :: [Hs.Decl l]
    aux =
        let
          patSynName :: Hs.Name Hs.NsConstr
          patSynName =
            Hs.assertNs
              (Proxy @Hs.NsConstr)
              enumConstant.constant.info.name.hsName

          patSynType :: Hs.Type
          patSynType = enumConstant.typ.hs

          typeSigDecl :: Hs.Decl l
          typeSigDecl = Hs.DeclPatSyn Hs.PatSyn{
                name    = patSynName
              , typ     = patSynType
              , constr  = Nothing
              , value   = fromInteger enumConstant.constant.value
              , origin  = Origin.EnumConstant enumConstant.constant
              , comment = mkHaddocks decl
              }
        in  [typeSigDecl]
