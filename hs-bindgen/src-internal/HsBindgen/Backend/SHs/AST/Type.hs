{-# LANGUAGE MagicHash #-}

-- | Simplified HS abstract syntax tree for types
--
-- TODO <https://github.com/well-typed/hs-bindgen/issues/1761>
-- We should mark this module as intended for qualified import and avoid
-- unnecessarily prefixes.
module HsBindgen.Backend.SHs.AST.Type (
    ClosedType
  , SType (.., TApps)
  , tBindgenGlobal
    -- * Plus2
  , Plus2 (..)
  , applyPlus2
  ) where

import DeBruijn (Add, Ctx, EmptyCtx, Idx)

import HsBindgen.Backend.Global
import HsBindgen.Backend.Level
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Pass (DeclRef)
import HsBindgen.Language.Haskell qualified as Hs
import HsBindgen.NameHint

{-------------------------------------------------------------------------------
  Type
-------------------------------------------------------------------------------}

type ClosedType = SType EmptyCtx

tBindgenGlobal :: BindgenGlobalType -> SType ctx
tBindgenGlobal = TGlobal . bindgenGlobalType

-- | Simple types
type SType :: Ctx -> Star
data SType ctx =
    TGlobal (Global LvlType)
  | TClass Inst.TypeClass
  | TCon (Hs.Name Hs.NsTypeConstr)
  | TFun (SType ctx) (SType ctx)
  | TLit Natural
  | TStrLit String
  | TRef (DeclRef (Hs.ExtRef Hs.NsTypeConstr) Hs.Identifier)
    -- ^ A type that prints qualified with the module that defines it
    --
    -- A 'HsBindgen.IR.Pass.RefLocal' type belongs to another base module of
    -- this @hs-bindgen@ run. A 'HsBindgen.IR.Pass.RefExt' type comes from
    -- outside the @hs-bindgen@ run: it is the type or the FFI type of a
    -- binding specification. A type of the base module being generated is a
    -- bare 'TCon' instead.
  | TBound (Idx ctx)
  | TFree (Hs.Name Hs.NsVar)
  | TApp (SType ctx) (SType ctx)
  | TUnit
  | TBoxedTup Plus2
  | TEq
  | forall n ctx'. TForall (Vec n NameHint) (Add n ctx ctx') [SType ctx'] (SType ctx')
  | TList (SType ctx)

infixl 9 `TApp`

deriving stock instance Show (SType ctx)

{-# COMPLETE
    TGlobal
  , TClass
  , TCon
  , TFun
  , TLit
  , TStrLit
  , TRef
  , TBound
  , TFree
  , TApps
  , TUnit
  , TBoxedTup
  , TEq
  , TForall
  , TList
  #-}

pattern TApps :: SType ctx -> [SType ctx] -> SType ctx
pattern TApps f xs <- (unwrapTApps -> Just (f, xs))
  where TApps f xs = wrapTApps f xs

wrapTApps :: SType ctx -> [SType ctx] -> SType ctx
wrapTApps f xs = foldl TApp f xs

unwrapTApps :: SType ctx -> Maybe (SType ctx, [SType ctx])
unwrapTApps = \case
    TApp f x -> Just $ go [x] f
    _        -> Nothing
  where
    go acc (TApp f x) = go (x : acc) f
    go acc t          = (t, acc)

{-------------------------------------------------------------------------------
  Plus2
-------------------------------------------------------------------------------}

-- | Natural number larger equal 2.
newtype Plus2 = Plus2 Natural
  deriving stock (Show, Eq, Ord)

applyPlus2 :: Plus2 -> Natural
applyPlus2 (Plus2 n) = n+2
