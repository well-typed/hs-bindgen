module HsBindgen.Backend.Hs.Translation.Union (
    unionDecs
  ) where

import Data.Set qualified as Set

import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Backend.Hs.Haddock.Documentation qualified as HsDoc
import HsBindgen.Backend.Hs.Haddock.Translation
import HsBindgen.Backend.Hs.Origin qualified as Origin
import HsBindgen.Backend.Hs.Translation.Field
import HsBindgen.Backend.Hs.Translation.Newtype qualified as Hs
import HsBindgen.Frontend.Pass.Final
import HsBindgen.Frontend.Pass.MangleNames.IsPass qualified as MangleNames
import HsBindgen.Frontend.Pass.ResolveBindingSpecs.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.SugarInfo (SugarInfos)
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Translation
import HsBindgen.Language.Haskell qualified as Hs

unionDecs ::
     SugarInfos
  -> C.Decl l Final
  -> C.Union Final
  -> PrescriptiveDeclSpec
  -> [Hs.Decl l]
unionDecs sugars decl union spec =
    aux newtypeDec
  where
    newtypeIdent :: Hs.Identifier
    newtypeIdent = decl.id.hsIdent

    newtypeDec :: Hs.Newtype
    newtypeDec =
        Hs.newtypeDec sugars newtypeName newtypeConstr newtypeField Hs.NoOverride
          newtypeOrigin newtypeComment union.instances
      where
        newtypeName :: Hs.Name Hs.NsTypeConstr
        newtypeName = Hs.assertNs (Proxy @Hs.NsTypeConstr) newtypeIdent.name

        newtypeConstr :: Hs.Name Hs.NsConstr
        newtypeConstr = union.names.dataConstr

        newtypeField :: Hs.Field
        newtypeField = Hs.Field {
              name    = union.names.field
            , typ     = Hs.ByteArray
            , origin  = Origin.GeneratedField
            , comment = Nothing
            }

        newtypeOrigin :: Origin.Decl Origin.Newtype
        newtypeOrigin =  Origin.Decl {
              info = decl.info
            , id   = decl.id
            , kind = Origin.Union union
            , spec = spec
            }

        newtypeComment :: Maybe HsDoc.Comment
        newtypeComment = mkHaddocks decl

    aux :: Hs.Newtype -> [Hs.Decl l]
    aux nt =
        Hs.DeclNewtype nt : marshalDecls ++ isUnionDecl ++
        fieldDecls
      where
        marshalDecls :: [Hs.Decl l]
        marshalDecls = [
            Hs.DeclDeriveInstance Hs.DeriveInstance{
                strategy = Hs.DeriveStock
              , clss     = Inst.Generic
              , name     = nt.name
              , comment  = Nothing
              }
          , Hs.DeclDeriveInstance Hs.DeriveInstance{
                strategy = Hs.DeriveVia sba
              , clss     = Inst.StaticSize
              , name     = nt.name
              , comment  = Nothing
              }
          , Hs.DeclDeriveInstance Hs.DeriveInstance{
                strategy = Hs.DeriveVia sba
              , clss     = Inst.ReadRaw
              , name     = nt.name
              , comment  = Nothing
              }
          , Hs.DeclDeriveInstance Hs.DeriveInstance{
                strategy = Hs.DeriveVia sba
              , clss     = Inst.WriteRaw
              , name     = nt.name
              , comment  = Nothing
              }
          , Hs.DeclDeriveInstance Hs.DeriveInstance{
                strategy = Hs.DeriveVia (Hs.EquivStorable (Hs.TypRef newtypeIdent))
              , clss     = Inst.Storable
              , name     = nt.name
              , comment  = Nothing
              }
          ]

        sba :: Hs.Type
        sba =
            Hs.SizedByteArray
              (fromIntegral union.sizeof)
              (fromIntegral union.alignment)

        fieldDecls :: [Hs.Decl l]
        fieldDecls = flip concatMap (flattenFields union.fields) $ \field -> concat [
            hasFieldDecs       newtypeIdent decl.info nt field
          , hasFieldCompatDecs newtypeIdent decl.info nt field
          , hasFieldPtrDecs    newtypeIdent           nt field
          , hasCFieldDecs      newtypeIdent           nt field
          , hasCBitfieldDecs   newtypeIdent           nt field
          ]

        isUnionDecl :: [Hs.Decl l]
        isUnionDecl = [
              Hs.DeclDeriveInstance Hs.DeriveInstance{
                  strategy = Hs.DeriveVia sba
                , clss     = Inst.IsUnion
                , name     = nt.name
                , comment  = Nothing
                }
            | Inst.IsUnion `Set.member` nt.instances
            ]

{-------------------------------------------------------------------------------
  HasField
-------------------------------------------------------------------------------}

-- | Class instances for 'GHC.Records.HasField'
hasFieldDecs ::
     Hs.Identifier
  -> C.DeclInfo
  -> Hs.Newtype
  -> Field
  -> [Hs.Decl l]
hasFieldDecs newtypeIdent info union field =
    [ Hs.DeclDefineInstance $
        Hs.DefineInstance {
            comment = fieldComment
          , instanceDecl = Hs.InstanceHasField decl
          }
    | Inst.HasField `elem` union.instances
      -- @ResolveInstances@ records 'Inst.Storable' iff the field type has it
    , Inst.Storable `elem` getFieldInstances field
    ]
  where

    fieldComment :: Maybe HsDoc.Comment
    fieldComment = mkHaddocksFieldInfo info (getFieldInfo field)

    parentType :: Hs.Type
    parentType = Hs.TypRef newtypeIdent

    fieldName :: Hs.Name Hs.NsVar
    fieldName = Hs.assertNs (Proxy @Hs.NsVar) (getFieldInfo field).name.hsName

    fieldType :: Hs.Type
    fieldType = (getFieldTyp field).hs

    decl :: Hs.HasFieldInstance
    decl = Hs.HasFieldInstance {
          parentType = parentType
        , fieldName  = fieldName
        , fieldType  = fieldType
        , impl       = impl
        }

    impl, implUnion :: Hs.HasFieldImpl
    impl = case field of
        -- Unions are not translated to Haskell record datatypes. Therefore
        -- regular and implicit fields are not translated to Haskell record
        -- datatype fields either. Instead of getting @HasField@ instances for
        -- free we have to define custom instances.
        RegularField  _ -> implUnion
        ImplicitField _ -> implUnion
        -- Indirect fields are not translated to Haskell record datatype fields, so
        -- they get custom @HasField@ instances composed from existing @HasField@
        -- instances
        IndirectField impField indField -> implIndirect impField indField

    implUnion = case getFieldWidth field of
      Nothing       -> Hs.HasFieldImplUnion
      Just bitWidth ->
        -- For non-bit-fields, the field offset is in terms of bytes. For
        -- bit-fields, the field offset is in terms of bits. So, no need to do
        -- any conversion.
        let bitOffset = getFieldOffset field in
        Hs.HasFieldImplUnionBits { bitOffset = bitOffset, bitWidth = bitWidth }

    implIndirect :: C.ImplicitField Final -> C.IndirectField Final -> Hs.HasFieldImpl
    implIndirect impField indField  = Hs.HasFieldImplIndirect {
          nameTopToAnon = Hs.assertNs (Proxy @Hs.NsVar) impField.info.name.hsName
        , nameAnonToTarget = Hs.assertNs (Proxy @Hs.NsVar) indField.ann.fieldNameInAnon.hsName
        }

-- | Class instances for 'GHC.Records.Compat.HasField'
hasFieldCompatDecs ::
     Hs.Identifier
  -> C.DeclInfo
  -> Hs.Newtype
  -> Field
  -> [Hs.Decl l]
hasFieldCompatDecs newtypeIdent info union field =
   [ Hs.DeclDefineInstance $
        Hs.DefineInstance {
            comment = fieldComment
          , instanceDecl = Hs.InstanceHasFieldCompat decl
          }
    | Inst.HasFieldCompat `elem` union.instances
      -- @ResolveInstances@ records 'Inst.Storable' iff the field type has it
    , Inst.Storable `elem` getFieldInstances field
    ]
  where

    fieldComment :: Maybe HsDoc.Comment
    fieldComment = mkHaddocksFieldInfo info (getFieldInfo field)

    parentType :: Hs.Type
    parentType = Hs.TypRef newtypeIdent

    fieldName :: Hs.Name Hs.NsVar
    fieldName = Hs.assertNs (Proxy @Hs.NsVar) (getFieldInfo field).name.hsName

    fieldType :: Hs.Type
    fieldType = (getFieldTyp field).hs

    decl :: Hs.HasFieldCompatInstance
    decl = Hs.HasFieldCompatInstance {
          parentType = parentType
        , fieldName  = fieldName
        , fieldType  = fieldType
        , impl       = impl
        }

    impl, implUnion :: Hs.HasFieldCompatImpl
    impl = case field of
        -- Unions are not translated to Haskell record datatypes. Therefore
        -- regular and implicit fields are not translated to Haskell record
        -- datatype fields either. Instead of getting @HasField@ instances for
        -- free we have to define custom instances.
        RegularField  _ -> implUnion
        ImplicitField _ -> implUnion
        -- Indirect fields are not translated to Haskell record datatype fields, so
        -- they get custom @HasField@ instances composed from existing @HasField@
        -- instances
        IndirectField impField indField -> implIndirect impField indField

    implUnion = case getFieldWidth field of
      Nothing       -> Hs.HasFieldCompatImplUnion
      Just bitWidth ->
        -- For non-bit-fields, the field offset is in terms of bytes. For
        -- bit-fields, the field offset is in terms of bits. So, no need to do
        -- any conversion.
        let bitOffset = getFieldOffset field in
        Hs.HasFieldCompatImplUnionBits { bitOffset = bitOffset, bitWidth = bitWidth }

    implIndirect :: C.ImplicitField Final -> C.IndirectField Final -> Hs.HasFieldCompatImpl
    implIndirect impField indField  = Hs.HasFieldCompatImplIndirect {
          nameTopToAnon = Hs.assertNs (Proxy @Hs.NsVar) impField.info.name.hsName
        , nameAnonToTarget = Hs.assertNs (Proxy @Hs.NsVar) indField.ann.fieldNameInAnon.hsName
        }

-- | Class instances for 'GHC.Records.HasField' for the pointer manipulation API
hasFieldPtrDecs :: Hs.Identifier -> Hs.Newtype -> Field -> [Hs.Decl l]
hasFieldPtrDecs newtypeIdent union field =
    [ Hs.DeclDefineInstance $
        Hs.DefineInstance {
            comment      = Nothing
          , instanceDecl = Hs.InstanceHasFieldPtr decl
          }
    | Inst.HasFieldPtr `elem` union.instances
    ]
  where
    parentType :: Hs.Type
    parentType = Hs.TypRef newtypeIdent

    fieldName :: Hs.Name Hs.NsVar
    fieldName = Hs.assertNs (Proxy @Hs.NsVar) (getFieldInfo field).name.hsName

    fieldType :: Hs.Type
    fieldType = (getFieldTyp field).hs

    decl :: Hs.HasFieldPtrInstance
    decl = Hs.HasFieldPtrInstance {
          parentType = parentType
        , fieldName  = fieldName
        , fieldType  = fieldType
        , deriveVia  =
            case getFieldWidth field of
              Nothing -> Hs.ViaHasCField
              Just _  -> Hs.ViaHasCBitfield
        }

-- | Class instances for 'HsBindgen.Runtime.HasCField.HasCField'
hasCFieldDecs :: Hs.Identifier -> Hs.Newtype -> Field -> [Hs.Decl l]
hasCFieldDecs newtypeIdent union field = case getFieldWidth field of
    Just _w -> []
    Nothing ->
      [ Hs.DeclDefineInstance $
          Hs.DefineInstance {
              comment      = Nothing
            , instanceDecl = Hs.InstanceHasCField decl
            }
      | Inst.HasCField `elem` union.instances
      ]
  where
    parentType :: Hs.Type
    parentType = Hs.TypRef newtypeIdent

    fieldName :: Hs.Name Hs.NsVar
    fieldName = Hs.assertNs (Proxy @Hs.NsVar) (getFieldInfo field).name.hsName

    fieldType :: Hs.Type
    fieldType = (getFieldTyp field).hs

    decl :: Hs.HasCFieldInstance
    decl = Hs.HasCFieldInstance {
          parentType  = parentType
        , fieldName   = fieldName
        , cFieldType  = fieldType
        , fieldOffset = getFieldOffset field `div` 8
        }

-- | Class instances for 'HsBindgen.Runtime.HasCBitfield.HasCBitfield'
hasCBitfieldDecs :: Hs.Identifier -> Hs.Newtype -> Field -> [Hs.Decl l]
hasCBitfieldDecs newtypeIdent union field = case getFieldWidth field of
    Nothing -> []
    Just w ->
      [ Hs.DeclDefineInstance $
          Hs.DefineInstance {
              comment      = Nothing
            , instanceDecl = Hs.InstanceHasCBitfield $ decl w
            }
      | Inst.HasCBitfield `elem` union.instances
      ]
  where
    parentType :: Hs.Type
    parentType = Hs.TypRef newtypeIdent

    fieldName :: Hs.Name Hs.NsVar
    fieldName = Hs.assertNs (Proxy @Hs.NsVar) (getFieldInfo field).name.hsName

    fieldType :: Hs.Type
    fieldType = (getFieldTyp field).hs

    decl :: Int -> Hs.HasCBitfieldInstance
    decl w = Hs.HasCBitfieldInstance {
          parentType    = parentType
        , fieldName     = fieldName
        , cBitfieldType = fieldType
        , bitOffset     = getFieldOffset field
        , bitWidth      = w
        }
