{-# LANGUAGE MagicHash #-}

module HsBindgen.Backend.Extensions (
    requiredExtensions,
    requiredHsBootExtensions,
) where

import Data.Set qualified as Set
import Language.Haskell.TH qualified as TH

import HsBindgen.Backend.Hs.AST (Strategy (..))
import HsBindgen.Backend.Hs.CallConv (CallConv (..))
import HsBindgen.Backend.HsBoot.AST
import HsBindgen.Backend.SHs.AST
import HsBindgen.Backend.SHs.AST.Expr (FBind (FBind))
import HsBindgen.Config.Prelims (FieldNamingStrategy (..))
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst

-- | Which GHC language extensions this declarations needs.
requiredExtensions :: FieldNamingStrategy -> SDecl -> Set TH.Extension
requiredExtensions fieldNaming = \case
    DTypSyn typSyn -> mconcat [
        typeExtensions typSyn.typ
      ]
    DInst inst -> mconcat . concat $ [
        [ext TH.MultiParamTypeClasses | length inst.args >= 2]
      , [ext TH.FlexibleInstances     | not (all isFlatInstanceArg inst.args)]
      , [ext TH.TypeFamilies          | not (null inst.types)]
      , [typeClassExtensions inst.clss]
      , map typeExtensions inst.args
      , map typeExtensions inst.super
      , concat [ map typeExtensions tyVars ++ [typeExtensions tySyn]
               | (_, tyVars, tySyn) <- inst.types ]
      , map (exprExtensions . snd) inst.decs
      ]
    DRecord record -> mconcat [
        recordExtensions record
      , nestedDeriving record.deriv
      , omitFieldPrefixesExtensions fieldNaming
      , Set.singleton TH.DeriveGeneric
      ]
    DNewtype newtyp -> mconcat [
        nestedDeriving newtyp.deriv
      , typeExtensions newtyp.field.typ
      , omitFieldPrefixesExtensions fieldNaming
      , Set.singleton TH.DeriveGeneric
      ]
    DEmptyData{} -> mconcat [
        ext TH.EmptyDataDecls
      ]
    DDerivingInstance deriv -> mconcat [
        Set.fromList [
            TH.DerivingStrategies
          , TH.StandaloneDeriving
          ]
      , strategyExtensions deriv.strategy
      , typeExtensions deriv.typ
      ]
    DForeignImport foreignImport -> mconcat [
        ext TH.ForeignFunctionInterface
      , callConvExtensions foreignImport.callConv
      , foldMap (typeExtensions . (.typ)) foreignImport.parameters
      , typeExtensions foreignImport.result.typ
      ]
    DBinding binding -> mconcat [
        foldMap (typeExtensions . (.typ)) binding.parameters
      , typeExtensions (binding.result.typ)
      , exprExtensions binding.body
      ]
    DPatternSynonym{} -> mconcat [
        ext TH.PatternSynonyms
      ]
    DCompletePragma{} -> mempty
  where
    ext :: TH.Extension -> Set TH.Extension
    ext = Set.singleton

-- | Which GHC language extensions this declaration of a boot file needs.
--
-- Abstract data types and instance heads such as @instance C T@ are part of
-- Haskell 2010, unlike the deriving clauses and instance bodies that their
-- declarations in the module need.
requiredHsBootExtensions :: HsBootDecl -> Set TH.Extension
requiredHsBootExtensions = \case
    HsBootData _name           -> mempty
    HsBootTypSyn _name typ     -> typeExtensions typ
    HsBootInstance _clss _name -> mempty
    HsBootSig _name params res -> mconcat [
        foldMap (typeExtensions . (.typ)) params
      , typeExtensions res.typ
      ]

-- | Check whether an instance argument has the shape @T a1 ... an@ (type
-- constructor applied to type variables). Anything else requires
-- @FlexibleInstances@.
--
-- We don't check that the type variables are distinct: @FlexibleInstances@
-- removes that restriction too, so over-emitting on non-distinct-vars
-- instances is harmless.
isFlatInstanceArg :: SType ctx -> Bool
isFlatInstanceArg = \case
    TCon _            -> True
    TGlobal _         -> True
    TApp f (TBound _) -> isFlatInstanceArg f
    TApp f (TFree _)  -> isFlatInstanceArg f
    _                 -> False

-- | Extensions for deriving clauses that are part of the datatype declaration
nestedDeriving :: [(Strategy ClosedType, [Inst.TypeClass])] -> Set TH.Extension
nestedDeriving deriv =
       Set.singleton TH.DerivingStrategies
    <> mconcat [
          strategyExtensions s <> foldMap typeClassExtensions gs
        | (s, gs) <- deriv
        ]

recordExtensions :: Record -> Set TH.Extension
recordExtensions record = foldMap fieldExtensions record.fields

-- | Extensions required when using 'OmitFieldPrefixes' or the
-- "--omit-field-prefixes" flag.
--
-- Note that 'OmitFieldPrefixes' /also/ requires @NoFieldSelectors@, but that
-- is a /disabled/ extension (the negation of the default-on @FieldSelectors@)
-- and so cannot be represented in the positive 'TH.Extension' set. It is emitted
-- as a module pragma directly; see 'fieldNamingPragmas' in
-- "HsBindgen.Backend.HsModule.Translation".
omitFieldPrefixesExtensions :: FieldNamingStrategy -> Set TH.Extension
omitFieldPrefixesExtensions = \case
    AddFieldPrefixes  -> mempty
    OmitFieldPrefixes -> Set.singleton TH.DuplicateRecordFields

fieldExtensions :: Field -> Set TH.Extension
fieldExtensions field = typeExtensions field.typ

typeClassExtensions :: Inst.TypeClass -> Set TH.Extension
typeClassExtensions = \case
    Inst.HasCField      -> Set.singleton TH.MagicHash
    Inst.HasCBitfield   -> Set.singleton TH.MagicHash
    Inst.HasField       -> Set.singleton TH.UndecidableInstances
    Inst.HasFieldCompat -> Set.singleton TH.UndecidableInstances
    Inst.HasFieldPtr    -> Set.singleton TH.UndecidableInstances
    Inst.HasFFIType     -> Set.singleton TH.UndecidableInstances
    Inst.Prim           -> Set.fromList [TH.MagicHash, TH.UnboxedTuples]
    _ -> mempty

exprExtensions :: SExpr ctx -> Set TH.Extension
exprExtensions = \case
    EGlobal{} -> mempty
    EBound{} -> mempty
    EFree{} -> mempty
    ERef{} -> mempty
    ECon{} -> mempty
    EIntegral{} -> mempty
    EUnboxedIntegral{} -> mempty
    ECChar {} -> mempty
    EString {} -> mempty
    ECString {} -> mempty
    EFloat{} -> mempty
    EDouble{} -> mempty
    EApp f x -> exprExtensions f <> exprExtensions x
    EInfix _op x y ->
      exprExtensions x <> exprExtensions y
    ELam _mPat body -> exprExtensions body
    EUnusedLam body -> exprExtensions body
    ECase x alts -> mconcat $
        exprExtensions x
      : [ case alt of
            SAlt _con _add _hints body ->
              exprExtensions body
            SAltNoConstr _hints body ->
              exprExtensions body
            SAltUnboxedTuple _add _hints body ->
              Set.fromList [TH.UnboxedTuples, TH.MagicHash] <> exprExtensions body
        | alt <- alts
        ]
    EUnit -> mempty
    EBoxedTup{} -> mempty
    EUnboxedTup{} -> Set.fromList [TH.UnboxedTuples, TH.MagicHash]
    EList xs -> foldMap exprExtensions xs
    ETypeApp f t -> Set.singleton TH.TypeApplications <> exprExtensions f <> typeExtensions t
    ERecCon _con fbinds -> foldMap fBindExtensions fbinds

fBindExtensions :: FBind ctx -> Set TH.Extension
fBindExtensions (FBind _label expr) = exprExtensions expr

-- Note: We don't recognise whether we need RankNTypes.
-- We probably don't generate such types
typeExtensions :: SType ctx -> Set TH.Extension
typeExtensions = \case
    TGlobal{}   -> Set.empty
    TClass cls  -> typeClassExtensions cls
    TCon _      -> Set.empty
    TFree _     -> Set.singleton TH.FlexibleContexts -- include like in 'predicateExtensions'
    TFun a b    -> typeExtensions a <> typeExtensions b
    TLit _      -> Set.singleton TH.DataKinds
    TStrLit _   -> Set.singleton TH.DataKinds
    TRef{}      -> Set.empty
    TBound _    -> Set.empty
    TApp f b    -> typeExtensions f <> typeExtensions b
    TUnit       -> Set.empty
    TBoxedTup{} -> Set.empty
    TEq         -> Set.singleton TH.TypeOperators
    TForall _names _add preds b ->
        -- Note: GHC doesn't require ExplicitForAll for type signatures
        Set.singleton TH.ExplicitForAll <>
        foldMap typeExtensions preds <>
        foldMap predicateExtensions preds <>
        typeExtensions b
    TList t     -> typeExtensions t

-- | Whether type constraints need extra language extensions.
--
-- For now, we over-approximate this by always requiring FlexibleContexts
predicateExtensions :: SType ctx' -> Set TH.Extension
predicateExtensions _ = Set.singleton TH.FlexibleContexts

strategyExtensions :: Strategy ClosedType -> Set TH.Extension
strategyExtensions = \case
    DeriveNewtype -> Set.singleton TH.GeneralizedNewtypeDeriving
    DeriveStock   -> Set.empty
    DeriveVia t   -> Set.insert TH.DerivingVia (typeExtensions t)

-- | Language extensions required by a calling convention.
--
-- Only GHC's standard @capi@ calling convention requires @CApiFFI@; the
-- @ccall@-based conventions (including our userland CAPI) do not.
callConvExtensions :: CallConv -> Set TH.Extension
callConvExtensions = \case
    CallConvGhcCapi{}      -> Set.singleton TH.CApiFFI
    CallConvUserlandCapi{} -> Set.empty
    CallConvGhcCCall{}     -> Set.empty
