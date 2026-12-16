-- | Plan a library: place declarations in units, then plan the output
--
-- Library mode turns each C header under a @--library@ directory into a
-- /unit/: everything the @hs-bindgen@ run generates for that header. Only
-- headers that the @hs-bindgen@ run parses count, that is, the root headers and
-- the headers they include. A unit has one base module, derived from the header
-- path ('baseModuleFromPath'), such as @Lib.Geo.Point@. The base module is the
-- name of the family of modules that the unit can write, and it is the scope in
-- which name mangling checks the unit's Haskell names for clashes (see
-- 'Hs.Identifier').
-- A unit can write
--
-- * one module per binding category: the types module, which has the name of
--   the base module, @Lib.Geo.Point@, and its sub-modules @Lib.Geo.Point.Safe@,
--   @.Unsafe@, @.FunPtr@, @.Global@ and @.Callback@;
-- * a boot file for the types module;
-- * a binding specification file.
--
-- The /vendor declarations/ form one unit, with the base module
-- @Lib.Vendor@. They are the declarations of headers outside every library
-- directory, and the declarations without a header, such as the macros of
-- @--hash-define@. The unit holds those that the selection keeps, usually
-- because program slicing pulls in what the library uses.
--
-- One more module can be generated: the global callback module, such as
-- @Lib.Callback@. It holds the @ToFunPtr@ and @FromFunPtr@ instances of the raw
-- function types that mention a type the @hs-bindgen@ run generates, such as
-- @Ptr S -> IO ()@ for a field @void (*f)(struct s *)@ (see
-- "HsBindgen.Frontend.Pass.FunPtrInstances"). Two headers can use the same raw
-- function type, and one
-- shared module defines each instance only once. Function types that mention
-- no such type get no instance here.
-- @hs-bindgen-runtime@ provides instances for the common ones.
--
-- Library mode plans in two steps.
--
-- 1. 'placeDecls' runs before name mangling. It decides the unit of each
--    declaration, and derives the base module of each unit. Name mangling
--    needs nothing else.
-- 2. 'planLibrary' runs on the translation unit after the final selection. It
--    decides which declarations each unit gets, which units form import
--    cycles, which get boot files, and which files the @hs-bindgen@ run
--    writes. It then rejects the plan if two units have the same base module,
--    or two files the same path. The backend has not run yet, so a rejected
--    @hs-bindgen@ run writes nothing.
--
-- Intended for qualified import.
module HsBindgen.Library (
    planLibrary
  ) where

import Data.Foldable (toList)
import Data.List.NonEmpty qualified as NonEmpty
import Data.Maybe (catMaybes)
import Data.Set (Set)
import Data.Set qualified as Set

import HsBindgen.Backend (Bindings (..))
import HsBindgen.Backend.Category (Category)
import HsBindgen.Backend.Hs.Translation (declCategories)
import HsBindgen.Backend.Plan (BindingPlan (..))
import HsBindgen.BindingSpec qualified as BindingSpec
import HsBindgen.Frontend.Placement
import HsBindgen.Output

{-------------------------------------------------------------------------------
  Plan
-------------------------------------------------------------------------------}

-- | Plan the units and output files of a library
--
-- Takes the translation unit after the final selection. Each declaration that
-- is active there goes to the unit of its header, or to the unit of the vendor
-- declarations. The user's category choice decides which of its bindings are
-- written.
--
-- Fails if two units have the same base module (see 'checkModuleNames'), or
-- two output files the same path (see 'checkOutputPaths').
--
-- For example, with @--library lib --module Lib --enable-program-slicing@:
--
-- > // lib/a.h
-- > struct a { struct b *b; };
-- > int a_size(struct a *p);
-- >
-- > // lib/b.h
-- > struct b { struct a *a; };
-- >
-- > // lib/c.h, with vendor/v.h outside every library directory
-- > #include "v.h"
-- > struct c { struct v *v; };
--
-- * Program slicing selects the vendor declaration @struct v@, because
--   @struct c@ uses it. It goes to the vendor module @Lib.Vendor@, which
--   @Lib.C@ imports.
-- * The types of @Lib.A@ and @Lib.B@ refer to each other. Each module imports
--   the other with a @SOURCE@ import, so both get a boot file.
-- * The @hs-bindgen@ run writes @Lib\/A.hs@, @Lib\/A.hs-boot@,
--   @Lib\/A\/Safe.hs@, @Lib\/A\/Unsafe.hs@, @Lib\/A\/FunPtr.hs@,
--   @Lib\/B.hs@, @Lib\/B.hs-boot@, @Lib\/C.hs@ and @Lib\/Vendor.hs@.
planLibrary ::
     forall l.
     Maybe BindingSpec.Format
  -> ByUnit Library (Bindings l)
  -> Either PlanError [UnitPlan l]
planLibrary bindingSpecFormat bindings = do
    let planUnit :: Unit Library -> Bindings l -> Maybe (UnitPlan l)
        planUnit unit unitBindings = do
            outputs <- NonEmpty.nonEmpty $
              unitOutputs
                bindingSpecFormat
                plan.baseModule
                unit
                plan.sourcePeers
                categories
                plan.squashedIn
            pure UnitPlan {
                unit     = unit
              , bindings = unitBindings
              , outputs  = outputs
              }
          where
            plan = unitBindings.plan
            categories :: Set Category
            categories = Set.filter (categoryIncluded plan.categoryChoice)
                       $ foldMap declCategories plan.decls
                      <> Set.fromList [
                             plan.callbackCategory
                           | not (null plan.instances)
                           ]

        units :: [UnitPlan l]
        units = catMaybes (toList (mapWithUnit planUnit bindings))

    -- No two units with the same base module, and no two files with the
    -- same path
    checkModuleNames units
    checkOutputPaths (planOutputs units)
    pure units
