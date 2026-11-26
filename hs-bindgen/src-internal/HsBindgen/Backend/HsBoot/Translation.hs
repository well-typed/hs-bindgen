-- | Boot files of types modules
--
-- GHC compiles an import cycle through boot files. A module that imports
-- another with @{-# SOURCE #-}@ reads the boot file of the other module, not
-- the module itself. Library mode gives a boot file to every types module in an
-- import cycle.
module HsBindgen.Backend.HsBoot.Translation (
    -- * HsBoot
    HsBoot(..)
    -- * Translation
  , translateHsBoot
  ) where

import Data.Set qualified as Set

import HsBindgen.Backend.Extensions (requiredHsBootExtensions)
import HsBindgen.Backend.Hs.AST qualified as Hs
import HsBindgen.Backend.Hs.Name qualified as Hs
import HsBindgen.Backend.HsBoot.AST
import HsBindgen.Backend.HsModule.Translation (GhcPragma, HsModule (..),
                                               ImportAcc, ImportListItem,
                                               extensionPragma, importListItems,
                                               resolvePragmas,
                                               resolveTypeClassImports,
                                               resolveTypeImports)
import HsBindgen.Backend.SHs.AST
import HsBindgen.Config.Prelims (QualifiedStyle)
import HsBindgen.Instances qualified as Inst
import HsBindgen.Language.Haskell qualified as Hs

{-------------------------------------------------------------------------------
  HsBoot
-------------------------------------------------------------------------------}

-- | Boot file of a Haskell module
--
-- A boot file has no export list: it exports what it declares.
data HsBoot = HsBoot {
      pragmas        :: [GhcPragma]
    , name           :: Hs.ModuleName
    , imports        :: [ImportListItem]
    , qualifiedStyle :: QualifiedStyle
    , decls          :: [HsBootDecl]
    }

{-------------------------------------------------------------------------------
  Translation
-------------------------------------------------------------------------------}

-- | The boot file of a types module
--
-- The boot file takes the name and the qualified style of the module, so the
-- two agree. A boot file has no fields, so the field naming strategy does not
-- matter.
translateHsBoot :: HsModule -> HsBoot
translateHsBoot typesModule = HsBoot{
      pragmas        = resolvePragmas typesModule.qualifiedStyle [] $
                         Set.map extensionPragma
                           (foldMap requiredHsBootExtensions decs)
    , name           = typesModule.name
    , imports        = resolveHsBootImports typesModule.name decs
    , qualifiedStyle = typesModule.qualifiedStyle
    , decls          = decs
    }
  where
    decs :: [HsBootDecl]
    decs = concatMap typesHsBootDecls typesModule.decls

-- | What the boot file of a types module declares
--
-- A module that imports the types module with @{-# SOURCE #-}@ sees only the
-- boot file, and needs three things from it:
--
-- * the name of a type, to write a type such as @Ptr A@;
-- * that an instance exists, to write its own instances: the @ReadRaw@
--   instance of a struct with a field of type @B@ needs @ReadRaw B@;
-- * the type of a value, to use a macro of another header in its cycle:
--   @#define B_LIMIT (A_MAGIC + 1)@ needs the type of @a_MAGIC@.
--
typesHsBootDecls :: SDecl -> [HsBootDecl]
typesHsBootDecls = \case
    DTypSyn typSyn ->
      [HsBootTypSyn typSyn.name typSyn.typ]
    DRecord record ->
      HsBootData record.typ : derived record.typ record.deriv
    DNewtype newtyp ->
      HsBootData newtyp.name : derived newtyp.name newtyp.deriv
    DEmptyData empty ->
      [HsBootData empty.name]
    DInst inst
      | [TCon name] <- inst.args, null inst.super ->
          [HsBootInstance inst.clss name]
      | otherwise ->
          []
    DDerivingInstance deriv
      | TApp (TClass clss) (TCon name) <- deriv.typ ->
          [HsBootInstance clss name]
      | otherwise ->
          []
    DForeignImport _ ->
      []
    DBinding binding -> case binding.name of
      Hs.ExportedName _ ->
        [HsBootSig binding.name binding.parameters binding.result]
      Hs.InternalName _ ->
        []
    DPatternSynonym _ ->
      []
    DCompletePragma _ ->
      []
  where
    derived ::
         Hs.Name Hs.NsTypeConstr
      -> [(Hs.Strategy ClosedType, [Inst.TypeClass])]
      -> [HsBootDecl]
    derived name deriv = [
          HsBootInstance clss name
        | (_strategy, classes) <- deriv
        , clss <- classes
        ]

{-------------------------------------------------------------------------------
  Auxiliary: Import resolution
-------------------------------------------------------------------------------}

-- | Resolve the imports of a boot file
--
-- Only types modules have boot files. Their imports are the qualified modules
-- that the boot file's declarations refer to, as for a normal module. Unlike a
-- normal module, a boot file imports the other modules of its import cycle
-- normally, not through their boot files. A type synonym that refers to a
-- peer's type therefore closes the cycle: the flexible array member of
-- @struct A { int n; struct B *items[]; }@ makes the boot file of @Lib.A@
-- import @Lib.B@, which imports @Lib.A@ with @{-# SOURCE #-}@.
resolveHsBootImports :: Hs.ModuleName -> [HsBootDecl] -> [ImportListItem]
resolveHsBootImports currentModule ds =
    let acc = mconcat $ map resolveHsBootDeclImports ds
    in  Set.toAscList $ importListItems currentModule Set.empty acc

-- | Resolve imports in a declaration of a boot file
resolveHsBootDeclImports :: HsBootDecl -> ImportAcc
resolveHsBootDeclImports = \case
    HsBootData _name ->
      mempty
    HsBootTypSyn _name typ ->
      resolveTypeImports typ
    HsBootInstance clss _name ->
      resolveTypeClassImports clss
    HsBootSig _name params result -> mconcat [
        foldMap (resolveTypeImports . (.typ)) params
      , resolveTypeImports result.typ
      ]
