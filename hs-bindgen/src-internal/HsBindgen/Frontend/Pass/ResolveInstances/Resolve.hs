-- | Instance resolution by intersection
--
-- A Haskell type @T@ has a transitive instance (e.g., @Eq@) only if every type
-- it is built from has it as well. This only affects dependencies that @T@
-- needs the shape of ('HsBindgen.Frontend.Analysis.DeclUseGraph.NeedsShape'),
-- and does not affect dependencies that @T@ needs the name of only
-- ('HsBindgen.Frontend.Analysis.DeclUseGraph.NeedsNameOnly').
--
-- We walk the Haskell type, stop at those 'NeedsNameOnly' dependencies, and
-- intersect the candidate instances with the instances of each type we meet.
--
-- Intended for qualified import.
--
-- > import HsBindgen.Frontend.Pass.ResolveInstances.Resolve qualified as Resolve
module HsBindgen.Frontend.Pass.ResolveInstances.Resolve (
    Candidates
  , getCandidateInsts
  , resolveCandidates
  , getInstances
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import HsBindgen.BindingSpec
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.Hs qualified as Hs

{-------------------------------------------------------------------------------
  Candidates
-------------------------------------------------------------------------------}

-- | Candidate instances, each with the classes it needs of the types it is
-- built from (see 'Inst.dependencyNeeds')
type Candidates = Map Inst.TypeClass (Set Inst.TypeClass)

-- | Get candidate instances for instance resolution
--
-- This function returns all instances that /may/ be generated/derived for a
-- type, and that depend on instances of the types it is built from.
getCandidateInsts ::
     Map Inst.TypeClass Inst.SupportedStrategies
  -> Candidates
getCandidateInsts supInsts = Map.fromList [
      (clss, needs)
    | (clss, supStrats) <- Map.assocs supInsts
    , isJust supStrats.defStrategy
    , Just needs <- [Inst.dependencyNeeds clss supStrats.dependency]
    ]

-- | Restrict the candidate instances to those whose needs the given types and
-- the types they are built from meet (see 'getInstances')
resolveCandidates :: forall m.
     Monad m
  => (Hs.TypeRef -> m (Set Inst.TypeClass)) -- ^ Instances of a referenced type
  -> Candidates
  -> [Hs.Type]                              -- ^ Types we need the shape of
  -> m (Set Inst.TypeClass)
resolveCandidates lookupRef candidates hsTypes = do
    insts <- getInstances lookupRef (Set.unions candidates) hsTypes
    pure $ Map.keysSet $ Map.filter (`Set.isSubsetOf` insts) candidates

{-------------------------------------------------------------------------------
  Resolution
-------------------------------------------------------------------------------}

-- | Restrict the candidate instances to those of the given types and the types
-- they are built from (see the module header)
--
-- Looks up every 'NeedsShape' dependency, even after no candidate instance
-- remains; this is so that lookup failures are always reported.
getInstances :: forall m.
     Monad m
  => (Hs.TypeRef -> m (Set Inst.TypeClass)) -- ^ Instances of a referenced type
  -> Set Inst.TypeClass                     -- ^ Candidate instances
  -> [Hs.Type]                              -- ^ Types we need the shape of
  -> m (Set Inst.TypeClass)
getInstances lookupRef = aux
  where
    aux :: Set Inst.TypeClass -> [Hs.Type] -> m (Set Inst.TypeClass)
    aux acc [] = pure acc
    aux acc (hsType:hsTypes) = case hsType of
        Hs.PrimType primType ->
          aux (acc /\ getHsPrimTypeInsts primType) hsTypes
        Hs.TypRef ref -> do
          instances <- lookupRef ref
          aux (acc /\ instances) hsTypes
        Hs.ConstArray _n hsType' ->
          -- TODO: instance resolution for 'IsArray' is currently
          -- special-cased because for 'IsArray' instances we don't have to
          -- check all dependencies. See issue #1739.
          (if Inst.IsArray `Set.member` acc
            then Set.insert Inst.IsArray
            else id) <$>
          -- constrain by ConstantArray item type in next step
          aux (acc /\ cArrayInsts) (hsType' : hsTypes)
        Hs.IncompleteArray hsType' ->
          -- TODO: instance resolution for 'IsArray' is currently
          -- special-cased because for 'IsArray' instances we don't have to
          -- check all dependencies. See issue #1739.
          (if Inst.IsArray `Set.member` acc
            then Set.insert Inst.IsArray
            else id) <$>
          -- constrain by Array item type in next step
          aux (acc /\ arrayInsts) (hsType' : hsTypes)
        Hs.PtrArrayElem{} -> aux (acc /\ ptrInsts) hsTypes
        Hs.PtrConstArrayElem{} -> aux (acc /\ ptrInsts) hsTypes
        Hs.Ptr{} -> aux (acc /\ ptrInsts) hsTypes
        Hs.FunPtr{} -> aux (acc /\ ptrInsts) hsTypes
        Hs.PtrConst{} -> aux (acc /\ ptrInsts) hsTypes
        -- A function type needs the name of its argument and result types only
        -- ('NeedsNameOnly')
        Hs.IO{} -> aux (acc /\ ioInsts) hsTypes
        Hs.Fun{} -> aux (acc /\ funInsts) hsTypes
        Hs.ExtBinding _ref _cTypeSpec hsTypeSpec ->
          aux (acc /\ hsTypeSpecInsts hsTypeSpec) hsTypes
        Hs.ByteArray{} ->
          aux (acc /\ Set.fromList [Inst.Eq, Inst.Ord, Inst.Show]) hsTypes
        Hs.SizedByteArray{} ->
          aux (acc /\ Set.fromList [Inst.Eq, Inst.Show]) hsTypes
        Hs.Block{} ->
          aux (blockInsts /\ acc) hsTypes
        Hs.ComplexType primType -> aux (acc /\ getHsPrimTypeInsts primType) hsTypes
        Hs.StrLit{} -> aux Set.empty hsTypes
        -- TODO <https://github.com/well-typed/hs-bindgen/issues/1572>
        -- Instances for 'WithFlam'.
        Hs.WithFlam{} -> aux Set.empty hsTypes
        Hs.EquivStorable{} -> aux Set.empty hsTypes
        Hs.IsStructViaReadRaw{} -> aux Set.empty hsTypes

    (/\) :: Ord a => Set a -> Set a -> Set a
    (/\) = Set.intersection

    ioInsts :: Set Inst.TypeClass
    ioInsts = Set.empty

    funInsts :: Set Inst.TypeClass
    funInsts = Set.empty

    blockInsts :: Set Inst.TypeClass
    blockInsts = Set.singleton Inst.HasFFIType

    ptrInsts :: Set Inst.TypeClass
    ptrInsts = Set.fromList [
        Inst.Eq
      , Inst.HasFFIType
      , Inst.Ord
      , Inst.ReadRaw
      , Inst.Show
      , Inst.StaticSize
      , Inst.Storable
      , Inst.WriteRaw
      ]

    cArrayInsts :: Set Inst.TypeClass
    cArrayInsts = Set.fromList [
        Inst.Eq
      , Inst.ReadRaw
      , Inst.Show
      , Inst.StaticSize
      , Inst.Storable
      , Inst.WriteRaw
      ]

    arrayInsts :: Set Inst.TypeClass
    arrayInsts = Set.fromList [
        Inst.Eq
      , Inst.Show
      ]

    hsTypeSpecInsts :: HsTypeSpec -> Set Inst.TypeClass
    hsTypeSpecInsts hsTypeSpec = Set.fromAscList [
        cls
      | (cls, Require{}) <- Map.toAscList hsTypeSpec.instances
      ]

getHsPrimTypeInsts :: Hs.PrimType -> Set Inst.TypeClass
getHsPrimTypeInsts = \case
    Hs.PrimVoid    -> voidInsts
    Hs.PrimUnit    -> unitInsts
    Hs.PrimInt     -> integralInsts
    Hs.PrimCChar   -> integralInsts
    Hs.PrimCSChar  -> integralInsts
    Hs.PrimCUChar  -> integralInsts
    Hs.PrimCShort  -> integralInsts
    Hs.PrimCUShort -> integralInsts
    Hs.PrimCInt    -> integralInsts
    Hs.PrimCUInt   -> integralInsts
    Hs.PrimCLong   -> integralInsts
    Hs.PrimCULong  -> integralInsts
    Hs.PrimCLLong  -> integralInsts
    Hs.PrimCULLong -> integralInsts
    Hs.PrimCBool   -> integralInsts
    Hs.PrimCFloat  -> floatingInsts
    Hs.PrimCDouble -> floatingInsts
  where
    floatingInsts :: Set Inst.TypeClass
    floatingInsts = Set.fromList [
        Inst.Enum
      , Inst.Eq
      , Inst.Floating
      , Inst.Fractional
      , Inst.HasFFIType
      , Inst.Num
      , Inst.Ord
      , Inst.Prim
      , Inst.Read
      , Inst.ReadRaw
      , Inst.Real
      , Inst.RealFloat
      , Inst.RealFrac
      , Inst.Show
      , Inst.StaticSize
      , Inst.Storable
      , Inst.WriteRaw
      ]

    integralInsts :: Set Inst.TypeClass
    integralInsts = Set.fromList [
        Inst.Bitfield
      , Inst.Bits
      , Inst.Bounded
      , Inst.Enum
      , Inst.Eq
      , Inst.FiniteBits
      , Inst.HasFFIType
      , Inst.Integral
      , Inst.Ix
      , Inst.Num
      , Inst.Ord
      , Inst.Prim
      , Inst.Read
      , Inst.ReadRaw
      , Inst.Real
      , Inst.Show
      , Inst.StaticSize
      , Inst.Storable
      , Inst.WriteRaw
      ]

    unitInsts :: Set Inst.TypeClass
    unitInsts = Set.fromList [
        Inst.Eq
      , Inst.Generic
      , Inst.HasFFIType
      , Inst.Ord
      , Inst.Read
      , Inst.ReadRaw
      , Inst.Show
      , Inst.StaticSize
      , Inst.Storable
      , Inst.WriteRaw
      ]

    voidInsts :: Set Inst.TypeClass
    voidInsts = Set.fromList [
        Inst.Eq
      , Inst.Generic
      , Inst.Ix
      , Inst.Ord
      , Inst.Read
      , Inst.Show
      ]
