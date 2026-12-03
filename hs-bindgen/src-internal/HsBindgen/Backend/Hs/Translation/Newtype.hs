{- HLINT ignore "Use asks" -}

module HsBindgen.Backend.Hs.Translation.Newtype (
    newtypeDec
  , FFITypeOverride (..)
  , hasFieldCompatDecs
  , hasFieldPtrDecs
  ) where

import Control.Monad.Reader qualified as Reader

import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Backend.Hs.Haddock.Documentation qualified as HsDoc
import HsBindgen.Backend.Hs.Origin qualified as Origin
import HsBindgen.Backend.Hs.Translation.Monad (HsM)
import HsBindgen.Backend.Hs.Translation.Monad qualified as HsM
import HsBindgen.Frontend.Pass.TranslateTypes.FFIType qualified as FFIType
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.Language.Haskell qualified as Hs

-- | Smart constructor for creating a 'Hs.Newtype'
--
-- The FFI type of the newtype is recorded iff it has a @HasFFIType@ instance.
newtypeDec ::
     Hs.Name Hs.NsTypeConstr
  -> Hs.Name Hs.NsConstr
  -> Hs.Field
  -> FFITypeOverride
  -> Origin.Decl Origin.Newtype
  -> Maybe HsDoc.Comment
  -> Set Inst.TypeClass -- ^ Instances
  -> HsM Hs.Newtype
newtypeDec name constr field override orig comment insts = do
    env <- Reader.ask
    pure Hs.Newtype {
        name      = name
      , constr    = constr
      , ffiType   = ffiType env
      , field     = field
      , origin    = orig
      , instances = insts
      , comment   = comment
      }
  where
    ffiType :: HsM.Env -> Maybe (Hs.ExtRef Hs.NsTypeConstr)
    ffiType env = do
        guard $ Inst.HasFFIType `elem` insts
        ffi <- withOverride override (FFIType.toFFIType env.sugars field.typ)
        pure $ Hs.ffiExtRef ffi

data FFITypeOverride =
    NoOverride
  | Override (Maybe Hs.FFIType)

withOverride :: FFITypeOverride -> Maybe Hs.FFIType -> Maybe Hs.FFIType
withOverride = \case
    NoOverride       -> id
    Override ffiType -> const ffiType

{-------------------------------------------------------------------------------
  HasField
-------------------------------------------------------------------------------}

-- | Class instances for 'GHC.Records.Compat.HasField'
--
-- Given a generated newtype (for a @typedef@, @enum@, or macro type):
--
-- > newtype MyType = MyType { unwrapMyType :: CInt }
--
-- GHC automatically generates 'GHC.Records.HasField' instances for the
-- @unwrapMyType@ field.
--
-- 'hasFieldCompatDecs' will generate roughly the following class instances:
--
-- > instance GHC.Records.Compat.HasField "unwrapMyType" MyType CInt
--
hasFieldCompatDecs :: Hs.Identifier -> Hs.Newtype -> [Hs.Decl l]
hasFieldCompatDecs ident nt =
    [ Hs.DeclDefineInstance $
        Hs.DefineInstance {
              comment      = Nothing
            , instanceDecl = Hs.InstanceHasFieldCompat hasFieldCompatDecl
            }
    | Inst.HasFieldCompat `elem` nt.instances
    ]
  where
    parentType :: Hs.Type
    parentType = Hs.TypRef ident

    hasFieldCompatDecl :: Hs.HasFieldCompatInstance
    hasFieldCompatDecl = Hs.HasFieldCompatInstance {
          parentType  = parentType
        , fieldName   = nt.field.name
        , fieldType   = nt.field.typ
        , impl = Hs.HasFieldCompatImplRecord {
              otherFields = []
            , constr = nt.constr
            }
        }

-- | Class instances for 'GHC.Records.HasField' for the pointer manipulation API
--
-- Given a generated newtype (for a @typedef@, @enum@, or macro type):
--
-- > newtype MyType = MyType { unwrapMyType :: CInt }
--
-- 'hasFieldPtrDecs' will generate roughly the following class instances:
--
-- > instance HasCField "unwrapMyType" MyType where
-- >   type CFieldType "unwrapMyType" MyType = CInt
-- > instance GHC.Records.HasField "unwrapMyType" (Ptr MyType) (Ptr CInt)
--
hasFieldPtrDecs :: Hs.Identifier -> Hs.Newtype -> [Hs.Decl l]
hasFieldPtrDecs ident nt = concat [
      [ Hs.DeclDefineInstance $
          Hs.DefineInstance {
              comment      = Nothing
            , instanceDecl = Hs.InstanceHasFieldPtr hasFieldPtrDecl
            }
      | Inst.HasFieldPtr `elem` nt.instances
      ]
    , [ Hs.DeclDefineInstance $
          Hs.DefineInstance {
              comment      = Nothing
            , instanceDecl = Hs.InstanceHasCField hasCFieldDecl
            }
      | Inst.HasCField `elem` nt.instances
      ]
    ]
  where
    parentType :: Hs.Type
    parentType = Hs.TypRef ident

    hasFieldPtrDecl :: Hs.HasFieldPtrInstance
    hasFieldPtrDecl = Hs.HasFieldPtrInstance{
          parentType = parentType
        , fieldName  = nt.field.name
        , fieldType  = nt.field.typ
        , deriveVia  = Hs.ViaHasCField
        }

    hasCFieldDecl :: Hs.HasCFieldInstance
    hasCFieldDecl = Hs.HasCFieldInstance{
          parentType  = parentType
        , fieldName   = nt.field.name
        , cFieldType  = nt.field.typ
        , fieldOffset = 0
        }
