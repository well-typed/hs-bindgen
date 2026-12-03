-- | The dependencies of declarations and types: the edges of the
-- "HsBindgen.Frontend.Analysis.DeclUseGraph"
--
-- Intended for unqualified import.
module HsBindgen.Frontend.Analysis.Deps (
    depsOfDecl
  , depsOfDeclWith
    -- * Structs and unions
  , depsOfStruct
  , depsOfUnion
  , depsOfField
  , depsOfRegularField
    -- * Types
  , depsOfType
    -- * Parsed macros
  , depsOfDeclParsedMacro
  ) where

import HsBindgen.Frontend.Analysis.DeclUseGraph (Dependency (..))
import HsBindgen.Frontend.MacroFallback
import HsBindgen.Frontend.Pass.ReparseMacroExpansions.IsPass
import HsBindgen.Frontend.Pass.TypecheckMacros.IsPass
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass
import HsBindgen.Macro.Interface qualified as Macro

{-------------------------------------------------------------------------------
  Get all dependencies
-------------------------------------------------------------------------------}

-- | The dependencies of a declaration, given those of its macro body
depsOfDeclWith ::
     forall l p. IsPass p
  => (MacroBody p l -> [(Id p, Dependency)])
  -> C.DeclKind l p
  -> [(Id p, Dependency)]
depsOfDeclWith depsOfMacro = \case
    (C.DeclStruct struct)          -> depsOfStruct struct
    (C.DeclUnion union)            -> depsOfUnion union
    (C.DeclEnum enum)              -> depsOfType (cType (Proxy @p) enum.typ)
    (C.DeclUntaggedEnumConstant c) -> depsOfType (cType (Proxy @p) c.typ)
    (C.DeclTypedef ty)             -> depsOfTypedef ty
    C.DeclOpaque{}                 -> []
    (C.DeclMacro m)                -> depsOfMacro m
    (C.DeclFunction function)      -> depsOfType (C.typeOfFunction function)
    (C.DeclGlobal global)          -> depsOfType (cType (Proxy @p) global.typ)

{-------------------------------------------------------------------------------
  Dependencies of declarations with parsed macros only
-------------------------------------------------------------------------------}

-- | For parsed macros that have not been typechecked yet, we need to resolve
--   names, using all available declaration IDs
--
-- A macro whose names could not be resolved has no dependencies.
depsOfDeclParsedMacro ::
     forall l p.
     ( IsPass p
     , MacroBody p ~ PendingMacro Macro.Resolved
     , Id p ~ C.DeclId )
  => C.DeclKind l p
  -> [(Id p, Dependency)]
depsOfDeclParsedMacro = depsOfDeclWith $ \macro -> case macro.handling of
    Handled resolved -> resolved.deps
    Unhandled _      -> []

{-------------------------------------------------------------------------------
  Dependencies of declaration after @ReparseMacroExpansions@
-------------------------------------------------------------------------------}

-- | Get all dependencies of a declaration in the 'ReparseMacroExpansions' pass
--
-- Disclaimer: For a specific declaration, we can only determine the full set of
-- dependencies after we have reparsed this declaration, because it may contain
-- macro expansions. This step happens in the @ReparseMacroExpansions@ pass.
--
-- Before reparsing, the dependencies of declarations with macro expansions can
-- only refer to the /underlying types/ of the expanded macros.
--
depsOfDecl ::
     C.DeclKind l ReparseMacroExpansions
  -> [(C.DeclId, Dependency)]
depsOfDecl = depsOfDeclTcMacro

depsOfDeclTcMacro ::
     C.DeclKind l ReparseMacroExpansions
  -> [(C.DeclId, Dependency)]
depsOfDeclTcMacro = depsOfDeclWith typecheckedMacroDeps

-- | Dependencies of typechecked macro declarations
--
-- A fallback macro has no dependencies.
typecheckedMacroDeps ::
     TypecheckedMacro ReparseMacroExpansions l
  -> [(C.DeclId, Dependency)]
typecheckedMacroDeps = \case
    MacroType  typ -> typ.deps
    MacroValue val -> val.deps
    MacroRaw   _   -> []

{-------------------------------------------------------------------------------
  Structs and unions
-------------------------------------------------------------------------------}

depsOfStruct :: IsPass p => C.Struct p -> [(Id p, Dependency)]
depsOfStruct struct = concat [
      concatMap depsOfField struct.fields
    , foldMap   depsOfRegularField (C.flamStructField struct.flam)
    ]

depsOfUnion :: IsPass p => C.Union p -> [(Id p, Dependency)]
depsOfUnion union = concatMap depsOfField union.fields

-- | Dependencies of struct or union field
depsOfField ::
     forall p. IsPass p
  => C.Field p
  -> [(Id p, Dependency)]
depsOfField = C.elimField depsOfRegularField depsOfImplicitField

depsOfRegularField ::
     forall p. IsPass p
  => C.RegularField p
  -> [(Id p, Dependency)]
depsOfRegularField field = depsOfType (cType (Proxy @p) field.typ)

depsOfImplicitField ::
     forall p. IsPass p
  => C.ImplicitField p
  -> [(Id p, Dependency)]
depsOfImplicitField field = depsOfType (cType (Proxy @p) field.typ)
    ++ concatMap depsOfIndirectField field.indirect

depsOfIndirectField ::
     forall p. IsPass p
  => C.IndirectField p
  -> [(Id p, Dependency)]
depsOfIndirectField field = depsOfType (cType (Proxy @p) field.typ)

{-------------------------------------------------------------------------------
  Typedefs
-------------------------------------------------------------------------------}

depsOfTypedef :: forall p. IsPass p => C.Typedef p -> [(Id p, Dependency)]
depsOfTypedef typedef = depsOfType (C.typedefType typedef.typ)

{-------------------------------------------------------------------------------
  Types
-------------------------------------------------------------------------------}

-- | The declarations this type depends on (direct dependencies only)
depsOfType :: forall p.
     PassMacro p
  => C.Type p
  -> [(Id p, Dependency)]
depsOfType = \case
    -- Primitive types
    C.TypePrim _    -> []
    C.TypeComplex _ -> []
    C.TypeVoid      -> []

    -- Interesting cases
    C.TypeRef ref        -> [(ref                           , NeedsShape)]
    C.TypeEnum ref       -> [(ref.name                      , NeedsShape)]
    C.TypeMacro ref      -> [(macroIdId (Proxy @p) ref.name , NeedsShape)]
    C.TypeTypedef ref    -> [(ref.name                      , NeedsShape)]
    C.TypePointers _ t   -> nameOnly (depsOfType t)

    -- TODO <https://github.com/well-typed/hs-bindgen/issues/1467>
    -- We could in /principle/ use extBindingId here to implement this case
    -- properly. However, one of the use cases of 'depsOfType' is in a check
    -- whether a type is defined in the current module; 'extBindingId' currently
    -- omits the module, so this could result in potentially incorrect
    -- conclusions (if there happens to be a /another/ type of the same name).
    -- TypeExtBinding extBinding -> [(NeedsShape, extBindingId (Proxy @p) extBinding)]
    C.TypeExtBinding _extBinding -> []

    -- A block is a pointer, and a function type has no layout (see
    -- 'Dependency')
    C.TypeBlock t -> nameOnly (depsOfType t)
    C.TypeFun sig -> nameOnly (bifoldMap depsOfTypeFunArg depsOfType sig)

    -- Recurse
    C.TypeConstArray _    t -> depsOfType t
    C.TypeIncompleteArray t -> depsOfType t
    C.TypeQual _          t -> depsOfType t
  where
    nameOnly :: [(Id p, Dependency)] -> [(Id p, Dependency)]
    nameOnly = map (second (const NeedsNameOnly))

depsOfTypeFunArg ::
     PassMacro p
  => C.TypeFunArg p
  -> [(Id p, Dependency)]
depsOfTypeFunArg arg = depsOfType arg.typ
