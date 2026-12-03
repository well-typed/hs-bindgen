-- | Instance resolution by intersection
--
-- The instances of a Haskell type are the candidate instances that every type
-- it contains /by value/ has as well. The walk over the Haskell type stops at
-- pointers, and knows the instances of primitive types, arrays, pointers, byte
-- arrays and external bindings; it looks up the instances of a referenced type
-- ('Hs.TypRef') with the given function.
--
-- The backend uses this module; "HsBindgen.Frontend.Pass.ResolveInstances"
-- will use it too.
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
import HsBindgen.Language.Haskell qualified as Hs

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
-- Looks up a referenced type only while some candidate remains.
getInstances :: forall m.
     Monad m
  => (Hs.Name Hs.NsTypeConstr -> m (Set Inst.TypeClass))
     -- ^ Instances of a referenced type
  -> Set Inst.TypeClass -- ^ Candidate instances
  -> [Hs.Type]          -- ^ Types contained by value
  -> m (Set Inst.TypeClass)
getInstances lookupRef = aux
  where
    aux :: Set Inst.TypeClass -> [Hs.Type] -> m (Set Inst.TypeClass)
    aux acc [] = pure acc
    aux acc (hsType:hsTypes)
      | Set.null acc = pure acc
      | otherwise = case hsType of
          Hs.PrimType primType ->
            aux (acc /\ getHsPrimTypeInsts primType) hsTypes
          Hs.TypRef name -> do
            instances <- lookupRef name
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
          Hs.IO t  -> aux (acc /\ ioInsts) (t : hsTypes)
          Hs.Fun arg res -> aux (acc /\ funInsts) (arg : res : hsTypes)
          Hs.ExtBinding _ref _cTypeSpec hsTypeSpec ->
            let acc' = acc /\ hsTypeSpecInsts hsTypeSpec
            in  aux acc' hsTypes
          Hs.ByteArray{} ->
            let acc' = acc /\ Set.fromList [Inst.Eq, Inst.Ord, Inst.Show]
            in  aux acc' hsTypes
          Hs.SizedByteArray{} ->
            let acc' = acc /\ Set.fromList [Inst.Eq, Inst.Show]
            in  aux acc' hsTypes
          Hs.Block{} ->
            aux (blockInsts /\ acc) (hsTypes)
          Hs.ComplexType primType -> aux (acc /\ getHsPrimTypeInsts primType) hsTypes
          Hs.StrLit{} -> pure Set.empty
          -- TODO <https://github.com/well-typed/hs-bindgen/issues/1572>
          -- Instances for 'WithFlam'.
          Hs.WithFlam{} -> pure Set.empty
          Hs.EquivStorable{} -> pure Set.empty
          Hs.IsStructViaReadRaw{} -> pure Set.empty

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
