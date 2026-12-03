module HsBindgen.Frontend.Pass.ResolveInstances (
    resolveInstances
  ) where

import Data.Set qualified as Set

import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.ResolveInstances.IsPass
import HsBindgen.Frontend.Pass.TranslateTypes.IsPass (TranslateTypes)
import HsBindgen.Frontend.Pass.TranslateTypes.TranslatedMacro
import HsBindgen.Frontend.TranslationUnit qualified as C
import HsBindgen.Imports
import HsBindgen.Instances qualified as Inst
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Pass

{-------------------------------------------------------------------------------
  Top-level
-------------------------------------------------------------------------------}

type In  = TranslateTypes
type Out = ResolveInstances

-- | Resolve the instances of the active declarations
--
-- For now, every instance set is empty: the backend still resolves instances
-- itself, and does not read the sets.
resolveInstances :: forall l. C.TranslationUnit l In -> C.TranslationUnit l Out
resolveInstances unit = unit{C.db = db'}
  where
    db' :: DeclDB.DeclDB l Out
    db' =
      runIdentity $
        DeclDB.traverseActive DeclDB.AnyOrder
          (pure . DeclDB.Advanced . processDecl)
          unit.db

{-------------------------------------------------------------------------------
  Declarations
-------------------------------------------------------------------------------}

processDecl :: C.Decl l In -> C.Decl l Out
processDecl decl =
    C.coercePassDeclWith (processDeclKind decl.kind) decl.ann decl

processDeclKind :: C.DeclKind l In -> C.DeclKind l Out
processDeclKind = \case
    C.DeclStruct               struct   -> C.DeclStruct   $ processStruct  struct
    C.DeclUnion                union    -> C.DeclUnion    $ processUnion   union
    C.DeclTypedef              typedef  -> C.DeclTypedef  $ processTypedef typedef
    C.DeclEnum                 enum     -> C.DeclEnum     $ processEnum    enum
    C.DeclUntaggedEnumConstant cnst     -> C.DeclUntaggedEnumConstant $ coercePass cnst
    C.DeclOpaque               opaque   -> C.DeclOpaque   $ processOpaque  opaque
    C.DeclMacro                macro    -> C.DeclMacro    $ processMacro   macro
    C.DeclFunction             function -> C.DeclFunction $ coercePass     function
    C.DeclGlobal               global   -> C.DeclGlobal   $ processGlobal  global

processStruct :: C.Struct In -> C.Struct Out
processStruct struct = C.Struct{
      sizeof    = struct.sizeof
    , alignment = struct.alignment
    , fields    = map processField struct.fields
    , flam      = C.mapFlamField processRegularField struct.flam
    , instances = noInstances
    , ann       = struct.ann
    }

processUnion :: C.Union In -> C.Union Out
processUnion union = C.Union{
      sizeof    = union.sizeof
    , alignment = union.alignment
    , fields    = map processField union.fields
    , instances = noInstances
    , ann       = union.ann
    }

processField :: C.Field In -> C.Field Out
processField = C.mapField processRegularField processImplicitField

processRegularField :: C.RegularField In -> C.RegularField Out
processRegularField field = C.RegularField{
      info      = coercePass field.info
    , typ       = coercePass field.typ
    , offset    = field.offset
    , width     = field.width
    , instances = noInstances
    , ann       = field.ann
    }

processImplicitField :: C.ImplicitField In -> C.ImplicitField Out
processImplicitField field = C.ImplicitField{
      info      = coercePass field.info
    , typRef    = coercePass field.typRef
    , offset    = field.offset
    , indirect  = map coercePass field.indirect
    , instances = noInstances
    , ann       = field.ann
    }

processTypedef :: C.Typedef In -> C.Typedef Out
processTypedef typedef = C.Typedef{
      typ       = processTypedefType typedef.typ
    , instances = noInstances
    , ann       = typedef.ann
    }

processTypedefType :: C.TypedefType In -> C.TypedefType Out
processTypedefType = \case
    C.TypedefFun sig ann ->
      C.TypedefFun (C.coerceTypeFunSig sig) ann
    C.TypedefFunIndirect indirections sig _insts ann ->
      C.TypedefFunIndirect indirections (C.coerceTypeFunSig sig) noInstances ann
    C.TypedefOther typ ->
      C.TypedefOther (coercePass typ)

processEnum :: C.Enum In -> C.Enum Out
processEnum enum = C.Enum{
      typ       = coercePass enum.typ
    , sizeof    = enum.sizeof
    , alignment = enum.alignment
    , constants = map coercePass enum.constants
    , instances = noInstances
    , ann       = enum.ann
    }

processMacro :: TranslatedMacro In l -> TranslatedMacro Out l
processMacro = \case
    TMacroType  macroType -> TMacroType $ TranslatedMacroType{
        typ       = macroType.typ
      , ffiType   = macroType.ffiType
      , instances = noInstances
      , ann       = macroType.ann
      }
    TMacroValue val -> TMacroValue $ coercePass val
    TMacroRaw   raw -> TMacroRaw raw

processOpaque :: C.Opaque In -> C.Opaque Out
processOpaque opaque = C.Opaque{
      size      = opaque.size
    , instances = noInstances
    }

processGlobal :: C.Global In -> C.Global Out
processGlobal global = C.Global{
      typ       = coercePass global.typ
    , instances = noInstances
    , ann       = global.ann
    }

{-------------------------------------------------------------------------------
  Internal auxiliary
-------------------------------------------------------------------------------}

noInstances :: Set Inst.TypeClass
noInstances = Set.empty
