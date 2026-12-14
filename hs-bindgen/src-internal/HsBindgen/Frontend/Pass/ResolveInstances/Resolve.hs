-- | Instance resolution by intersection
--
-- The instances of a Haskell type are the candidate instances that every type
-- it contains /by value/ has as well. The walk over the Haskell type stops at
-- pointers and function types, and knows the instances of primitive types,
-- arrays, pointers, byte arrays and external bindings; it looks up the
-- instances of a referenced type ('Hs.TypRef', 'Hs.TypAux') with the given
-- functions.
--
-- Intended for qualified import.
--
-- > import HsBindgen.Frontend.Pass.ResolveInstances.Resolve qualified as Resolve
module HsBindgen.Frontend.Pass.ResolveInstances.Resolve (
    getCandidateInsts
  , getInstances
  ) where

import Data.Map.Strict qualified as Map
import Data.Set qualified as Set

import HsBindgen.BindingSpec
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.Hs qualified as Hs
import HsBindgen.IR.Translation (DeclIdPair)

{-------------------------------------------------------------------------------
  Candidates
-------------------------------------------------------------------------------}

-- | Get candidate instances for instance resolution
--
-- This function returns all instances that /may/ be generated/derived for a
-- type.
getCandidateInsts ::
     Map Inst.TypeClass Inst.SupportedStrategies
  -> Set Inst.TypeClass
getCandidateInsts supInsts = Set.fromList $ catMaybes [
      clss <$ supStrats.defStrategy
    | (clss, supStrats) <- Map.assocs supInsts
    , supStrats.dependency == Inst.Dependent
    ]

{-------------------------------------------------------------------------------
  Resolution
-------------------------------------------------------------------------------}

-- | Restrict the candidate instances to those every type contains by value
--
-- Looks up every referenced type contained by value, also once no candidate
-- remains, so that whether a lookup fails does not depend on the candidates.
getInstances :: forall m.
     Monad m
  => (DeclIdPair    -> m (Set Inst.TypeClass)) -- ^ Instances of a referenced type
  -> (Hs.Identifier -> m (Set Inst.TypeClass)) -- ^ Instances of an auxiliary type
  -> Set Inst.TypeClass                        -- ^ Candidate instances
  -> [Hs.Type]                                 -- ^ Types contained by value
  -> m (Set Inst.TypeClass)
getInstances lookupRef lookupAux = aux
  where
    aux :: Set Inst.TypeClass -> [Hs.Type] -> m (Set Inst.TypeClass)
    aux acc [] = pure acc
    aux acc (hsType:hsTypes) = case hsType of
        Hs.PrimType primType ->
          aux (acc /\ getHsPrimTypeInsts primType) hsTypes
        Hs.TypRef ref -> do
          instances <- lookupRef ref
          aux (acc /\ instances) hsTypes
        Hs.TypAux ident -> do
          instances <- lookupAux ident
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
        -- The argument and result types of a function are not contained by
        -- value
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
