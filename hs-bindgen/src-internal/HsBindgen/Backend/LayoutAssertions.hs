-- | Assert the memory layout of the generated types in C
--
-- The bindings contain sizes, alignments and field offsets as literals. The
-- assertions compare these literals with what the C compiler computes, so that
-- bindings generated for another platform, or for another version of the header,
-- fail to compile.
--
-- Intended for unqualified import.
module HsBindgen.Backend.LayoutAssertions (
    LayoutAssertions(..)
  , SkippedAssertions(..)
  , TypedefAlignment(..)
  , layoutAssertions
  ) where

import Data.Either (partitionEithers)
import Data.Map.Strict qualified as Map
import Data.Text qualified as Text
import Text.SimplePrettyPrint ((><))
import Text.SimplePrettyPrint qualified as PP

import HsBindgen.Backend.Hs.CallConv (CWrapper (..))
import HsBindgen.Frontend.DeclDB (DeclDB)
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Translation (DeclIdPair (..), ScopedNamePair (..))
import HsBindgen.Util.Tracer

data LayoutAssertions = LayoutAssertions{
      -- | They must follow the root header in the C translation unit, in this
      -- order: pragmas surround the assertions
      assertions :: [CWrapper]
      -- | Does not include unnamed types and bit-fields: they are common, and C
      -- never lets us assert their layout
    , skipped    :: [C.WithLocationInfo SkippedAssertions]
    }

-- | Assertions that we skip because they might not compile, or might fail even
-- if the bindings are right
data SkippedAssertions =
    -- | All assertions about a type: the preprocessor would expand its name
    SkippedTypeIsMacro C.DeclName
    -- | All assertions about a type: there may be a typedef of this name without
    -- bindings, so we do not know if C has the tag
  | SkippedTypedefNotActive C.DeclName
    -- | All assertions about a type: the typedef of this name is opaque in the
    -- bindings, so we do not know if C has the tag
  | SkippedTypedefOpaque C.DeclName
    -- | The alignment of a type that only its typedef can name in C, but the
    -- typedef lowers it
  | SkippedAlignment TypedefAlignment
    -- | All assertions about a field: the preprocessor would expand its name
  | SkippedFieldIsMacro C.ScopedName
    -- | All assertions about a field: C compilers reject a use of it (clang
    -- accepts @__builtin_offsetof@, gcc does not)
  | SkippedFieldUnavailable C.ScopedName
  deriving stock (Show, Eq)

-- | A typedef that lowers the alignment of its type
data TypedefAlignment = TypedefAlignment{
      typedef          :: C.DeclName
      -- | In bytes
    , typedefAlignment :: Int
      -- | In bytes; the bindings use this one
    , typeAlignment    :: Int
    }
  deriving stock (Show, Eq)

instance PrettyForTrace SkippedAssertions where
  prettyForTrace = \case
      SkippedTypeIsMacro name -> PP.hsep [
          "Skipped all layout assertions: there is also a macro"
        , PP.singleQuotes $ PP.text name.text
        ]
      SkippedTypedefNotActive name -> PP.hsep [
          "Skipped all layout assertions: there are no bindings for"
        , prettyForTrace name >< ","
        , "which may be the only name of the type in C"
        ]
      SkippedTypedefOpaque name -> PP.hsep [
          "Skipped all layout assertions: the bindings have a separate, opaque type for"
        , prettyForTrace name >< ","
        , "which may be the only name of the type in C"
        ]
      SkippedAlignment typedefAlignment -> PP.hsep [
          "Skipped the assertion of the alignment: it is"
        , PP.show typedefAlignment.typeAlignment
        , "in the bindings, but"
        , PP.show typedefAlignment.typedefAlignment
        , "for the typedef"
        , prettyForTrace typedefAlignment.typedef
        ]
      SkippedFieldIsMacro field -> PP.hsep [
          "Skipped the layout assertions of the field"
        , prettyForTrace field >< ":"
        , "there is also a macro of this name"
        ]
      SkippedFieldUnavailable field -> PP.hsep [
          "Skipped the layout assertions of the field"
        , prettyForTrace field >< ":"
        , "it is unavailable"
        ]

instance IsTrace SafeLevel SkippedAssertions where
  getDefaultLogLevel = const SafeNotice
  getSource          = const HsBindgen
  getTraceId         = const "skipped-layout-assertions"

-- | Assertions for the given declarations
layoutAssertions ::
     DeclDB l Final -- ^ Only needed to find the C names
  -> [C.Decl l Final]
  -> LayoutAssertions
layoutAssertions db decls = LayoutAssertions{
      assertions = ignoreDeprecations $ map renderAssertion asserted
    , skipped    = skipped
    }
  where
    (skipped, asserted) = partitionEithers $ concat [
          map (first $ C.WithLocationInfo $ location decl) $
            declAssertions db squashedTypedefs decl
        | decl <- decls
        ]

    -- We squash at most one typedef into each type (see
    -- "HsBindgen.Frontend.Analysis.Typedefs").
    squashedTypedefs :: Map C.DeclId SquashedTypedef
    squashedTypedefs = Map.fromList [
          ( target.c
          , SquashedTypedef{
                name      = declId.name
              , alignment = target.typedefAlignment
              }
          )
        | (declId, DeclDB.Squashed _ target) <- DeclDB.toList db
        ]

    location :: C.Decl l Final -> C.LocationInfo
    location decl = C.declIdLocationInfo decl.id.declId [decl.info.loc]

-- | A typedef squashed into a type
--
-- No macro has its name: it would conflict with the typedef, which we then do
-- not squash.
data SquashedTypedef = SquashedTypedef{
      name      :: C.DeclName
      -- | In bytes; see 'C.alignment' of t'C.Typedef'
    , alignment :: Maybe Int
    }

declAssertions ::
     forall l.
     DeclDB l Final
  -> Map C.DeclId SquashedTypedef -- ^ By the type they are squashed into
  -> C.Decl l Final
  -> [Either SkippedAssertions Assertion]
declAssertions db squashedTypedefs decl = case declLayout decl.kind of
    Nothing     -> []
    Just layout -> case typeNameC db squashedTypedef decl.id.declId of
      NoTypeName       -> []
      SkipType skipped -> [Left skipped]
      TypeName typ     ->
           Right (Assertion (TypeSize typ) layout.sizeof)
        :  alignmentAssertion typ layout.alignment
        :  concatMap (fieldAssertions typ) layout.fields
  where
    squashedTypedef :: Maybe SquashedTypedef
    squashedTypedef = Map.lookup decl.id.declId squashedTypedefs

    -- The alignment in the bindings is the larger one of the type and its
    -- squashed typedef (see "HsBindgen.Frontend.Pass.MangleNames"). If it is
    -- that of the typedef, the tag may have a lower one in C.
    alignmentAssertion ::
         C.DeclName
      -> Int -- ^ Alignment in the bindings
      -> Either SkippedAssertions Assertion
    alignmentAssertion typ alignment = case squashedTypedef of
        Just SquashedTypedef{name = name, alignment = Just typedefAlignment}
          | typedefAlignment == alignment ->
              Right $ Assertion (TypeAlignment name) alignment
          | name == typ ->
              Left $ SkippedAlignment TypedefAlignment{
                  typedef          = name
                , typedefAlignment = typedefAlignment
                , typeAlignment    = alignment
                }
        _otherwise ->
          Right $ Assertion (TypeAlignment typ) alignment

    fieldAssertions ::
         C.DeclName -> FieldLayout -> [Either SkippedAssertions Assertion]
    fieldAssertions typ field
      | isMacro db field.name.text = [Left $ SkippedFieldIsMacro field.name]
      | otherwise = case field.availability of
          C.FieldUnavailable -> [Left $ SkippedFieldUnavailable field.name]
          C.FieldAvailable   -> map Right $
               Assertion (FieldOffset typ field.name) field.offset
            :  map (Assertion (FieldSize typ field.name)) (toList field.sizeof)

{-------------------------------------------------------------------------------
  Layout
-------------------------------------------------------------------------------}

data Layout = Layout{
      sizeof    :: Int
    , alignment :: Int
    , fields    :: [FieldLayout]
    }

data FieldLayout = FieldLayout{
      name         :: C.ScopedName
      -- | Offset in bytes
    , offset       :: Int
      -- | 'Nothing' if @sizeof@ does not accept the type of the field
    , sizeof       :: Maybe Int
    , availability :: C.FieldAvailability
    }

declLayout :: C.DeclKind l Final -> Maybe Layout
declLayout = \case
    C.DeclStruct struct -> Just Layout{
        sizeof    = struct.sizeof
      , alignment = struct.alignment
      , fields    =
             concatMap fieldLayouts struct.fields
          ++ foldMap regularFieldLayout (C.flamStructField struct.flam)
      }
    C.DeclUnion union -> Just Layout{
        sizeof    = union.sizeof
      , alignment = union.alignment
      , fields    = concatMap fieldLayouts union.fields
      }
    C.DeclEnum enum -> Just Layout{
        sizeof    = enum.sizeof
      , alignment = enum.alignment
      , fields    = []
      }
    C.DeclOpaque opaque -> do
      size <- opaque.size
      pure Layout{
          sizeof    = size.sizeof
        , alignment = size.alignment
        , fields    = []
        }
    C.DeclTypedef{}              -> Nothing
    C.DeclUntaggedEnumConstant{} -> Nothing
    C.DeclMacro{}                -> Nothing
    C.DeclFunction{}             -> Nothing
    C.DeclGlobal{}               -> Nothing

-- | An implicit field has no name in C, but its indirect fields do
fieldLayouts :: C.Field Final -> [FieldLayout]
fieldLayouts = \case
    C.FieldRegular  field -> regularFieldLayout field
    C.FieldImplicit field -> concatMap indirectFieldLayout field.indirect

regularFieldLayout :: C.RegularField Final -> [FieldLayout]
regularFieldLayout field =
    fieldLayout field.info field.offset field.width field.size field.availability

indirectFieldLayout :: C.IndirectField Final -> [FieldLayout]
indirectFieldLayout field =
    fieldLayout field.info field.offset field.width field.size field.availability

-- | None for a bit-field: C has neither @offsetof@ nor @sizeof@ for it
fieldLayout ::
     C.FieldInfo Final
  -> Int       -- ^ Offset in bits
  -> Maybe Int -- ^ Width in bits
  -> Maybe Int -- ^ Size in bytes
  -> C.FieldAvailability
  -> [FieldLayout]
fieldLayout info offset width size availability = case width of
    Just _  -> []
    Nothing -> [
        FieldLayout{
            name         = info.name.cName
          , offset       = offset `div` 8
          , sizeof       = size
          , availability = availability
          }
      ]

{-------------------------------------------------------------------------------
  C names
-------------------------------------------------------------------------------}

-- | How to refer to a type in C
data TypeNameC =
    -- | The type has no name in C
    NoTypeName
    -- | The type has a name in C, but we cannot use it
  | SkipType SkippedAssertions
  | TypeName C.DeclName

-- | How to refer to the type in C
--
-- We treat @typedef struct {..} foo@ like @typedef struct foo {..} foo@ (see
-- "HsBindgen.Frontend.Pass.FillUnnamedIds.ChooseNames"), but only the latter
-- declares a @struct foo@. The name @foo@ is right for both.
--
-- We treat the struct of @typedef const struct {..} foo@ as unnamed, but the
-- typedef names it.
typeNameC ::
     DeclDB l Final
  -> Maybe SquashedTypedef -- ^ Squashed into the type
  -> C.DeclId
  -> TypeNameC
typeNameC db squashedTypedef declId
    | declId.isUnnamed            = maybe NoTypeName (TypeName . (.name)) squashedTypedef
      -- A tag and its typedef have the same text.
    | isMacro db declId.name.text = SkipType $ SkippedTypeIsMacro declId.name
    | otherwise = case declId.name.kind of
        C.NameKindOrdinary -> ownName
        C.NameKindMacro    -> NoTypeName
        C.NameKindTagged{} -> taggedNameC
  where
    ownName :: TypeNameC
    ownName = TypeName declId.name

    taggedNameC :: TypeNameC
    taggedNameC = case lookupName db ordinary of
        Nothing -> ownName
        Just (DeclDB.Squashed _ target)
          | target.c == declId -> TypeName ordinary
          | otherwise          -> ownName
        Just (DeclDB.Active decl) -> case decl.kind of
          -- A typedef that a binding specification made opaque. It does not say
          -- whether it was a typedef of this type.
          C.DeclOpaque{} -> SkipType $ SkippedTypedefOpaque ordinary
          -- Not a typedef of this very type: that is always squashed, as it has
          -- the same name (see "HsBindgen.Frontend.Analysis.Typedefs").
          _otherwise     -> ownName
        Just (DeclDB.External replaced _) -> case replaced of
          DeclDB.ReplacedDecl info  -> notActive info
          DeclDB.ReplacedConflict{} -> skipNotActive
        Just (DeclDB.NotSelected info _) -> notActive info
        Just (DeclDB.Unusable unusable) -> case unusable of
          DeclDB.UnusableDecl info _ -> notActive info
          DeclDB.UnusableConflict{}  -> skipNotActive

    notActive :: C.DeclInfo -> TypeNameC
    notActive info = case info.declaredAs of
        -- The entry does not say whether it is a typedef of this type.
        C.DeclaredTypedef -> skipNotActive
        C.DeclaredOther   -> ownName

    -- Also for a conflict, which does not say what is in conflict. It may be a
    -- typedef of this type, as in @typedef struct {..} foo; typedef foo foo@.
    skipNotActive :: TypeNameC
    skipNotActive = SkipType $ SkippedTypedefNotActive ordinary

    ordinary :: C.DeclName
    ordinary = C.DeclName{
          text = declId.name.text
        , kind = C.NameKindOrdinary
        }

-- | Is there a macro with this name?
--
-- The preprocessor would expand the name in an assertion, even if the macro is
-- only defined after the type.
isMacro :: DeclDB l Final -> Text -> Bool
isMacro db text =
    isJust $ lookupName db C.DeclName{text = text, kind = C.NameKindMacro}

lookupName :: DeclDB l Final -> C.DeclName -> Maybe (DeclDB.Entry l Final)
lookupName db name =
    DeclDB.lookupEntry C.DeclId{name = name, isUnnamed = False} db

{-------------------------------------------------------------------------------
  Assertions
-------------------------------------------------------------------------------}

data Assertion = Assertion{
      property :: Property
      -- | The value in the bindings, in bytes
    , expected :: Int
    }

-- | What the C compiler computes
data Property =
    TypeSize      C.DeclName
  | TypeAlignment C.DeclName
  | FieldOffset   C.DeclName C.ScopedName
  | FieldSize     C.DeclName C.ScopedName

renderAssertion :: Assertion -> CWrapper
renderAssertion assertion = CWrapper{
      definition = Text.unpack $ mconcat [
          "_Static_assert("
        , propertyExpr assertion.property
        , " == "
        , Text.pack (show assertion.expected)
        , ", \"hs-bindgen: the "
        , describeProperty assertion.property
        , " differs from the bindings;"
        , " regenerate them for this platform and header\");\n"
        ]
    }

-- | Checking the layout of a deprecated type or field is not a use of it
--
-- We emit no pragmas without assertions: they alone would give the module a C
-- translation unit (see 'HsBindgen.Backend.Hs.CallConv.getCWrappersSource').
-- Clang knows the @GCC@ pragmas, too.
ignoreDeprecations :: [CWrapper] -> [CWrapper]
ignoreDeprecations = \case
    []         -> []
    assertions -> concat [
        [ pragma "push"
        , pragma "ignored \"-Wdeprecated-declarations\""
        ]
      , assertions
      , [pragma "pop"]
      ]
  where
    pragma :: String -> CWrapper
    pragma arg = CWrapper{
          definition = "#pragma GCC diagnostic " ++ arg ++ "\n"
        }

-- | C expression for the property
--
-- @__builtin_offsetof@ does not need @stddef.h@.
propertyExpr :: Property -> Text
propertyExpr = \case
    TypeSize typ ->
      "sizeof(" <> C.renderDeclNameC typ <> ")"
    TypeAlignment typ ->
      "_Alignof(" <> C.renderDeclNameC typ <> ")"
    FieldOffset typ field ->
      "__builtin_offsetof(" <> C.renderDeclNameC typ <> ", " <> field.text <> ")"
    FieldSize typ field ->
      "sizeof(((" <> C.renderDeclNameC typ <> " *)0)->" <> field.text <> ")"

describeProperty :: Property -> Text
describeProperty = \case
    TypeSize typ ->
      "size of '" <> C.renderDeclNameC typ <> "'"
    TypeAlignment typ ->
      "alignment of '" <> C.renderDeclNameC typ <> "'"
    FieldOffset typ field ->
      "offset of '" <> field.text <> "' in '" <> C.renderDeclNameC typ <> "'"
    FieldSize typ field ->
      "size of '" <> field.text <> "' in '" <> C.renderDeclNameC typ <> "'"
