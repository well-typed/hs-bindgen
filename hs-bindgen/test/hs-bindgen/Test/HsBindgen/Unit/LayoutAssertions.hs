module Test.HsBindgen.Unit.LayoutAssertions (tests) where

import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (isPrefixOf, stripPrefix)
import Data.Text qualified as Text
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import HsBindgen
import HsBindgen.Artefact (FrontendPass (..))
import HsBindgen.Backend (BackendMsg (..))
import HsBindgen.Backend.Category (ByCategory (..), Choice (..))
import HsBindgen.Backend.Hs.CallConv (CWrapper (..))
import HsBindgen.Backend.LayoutAssertions
import HsBindgen.Config.Internal
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Predicate
import HsBindgen.Frontend.TranslationUnit (TranslationUnit (..))
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Translation (DeclIdPair (..))
import HsBindgen.Util.Tracer

import Test.Common.HsBindgen.Trace.Predicate
import Test.HsBindgen.Golden.Infra.TestCase
import Test.HsBindgen.Resources

{-------------------------------------------------------------------------------
  Tests
-------------------------------------------------------------------------------}

tests :: IO TestResources -> TestTree
tests getTestResources = testGroup "Test.HsBindgen.Unit.LayoutAssertions" [
      testCase "rendering" $ do
        actual <- run getTestResources $ header ["struct s { int x; };"]
        actual.assertions @?= [
            "#pragma GCC diagnostic push\n"
          , "#pragma GCC diagnostic ignored \"-Wdeprecated-declarations\"\n"
          , "_Static_assert(sizeof(struct s) == 4, \"hs-bindgen:\
            \ the size of 'struct s' differs from the bindings;\
            \ regenerate them for this platform and header\");\n"
          , "_Static_assert(_Alignof(struct s) == 4, \"hs-bindgen:\
            \ the alignment of 'struct s' differs from the bindings;\
            \ regenerate them for this platform and header\");\n"
          , "_Static_assert(__builtin_offsetof(struct s, x) == 0, \"hs-bindgen:\
            \ the offset of 'x' in 'struct s' differs from the bindings;\
            \ regenerate them for this platform and header\");\n"
          , "_Static_assert(sizeof(((struct s *)0)->x) == 4, \"hs-bindgen:\
            \ the size of 'x' in 'struct s' differs from the bindings;\
            \ regenerate them for this platform and header\");\n"
          , "#pragma GCC diagnostic pop\n"
          ]
    , testGroup "declarations" $ map (testConditions getTestResources) [
          Test "struct"
            (header ["struct s { char c; double d; };"])
            [ "sizeof(struct s) == 16"
            , "_Alignof(struct s) == 8"
            , "__builtin_offsetof(struct s, c) == 0"
            , "sizeof(((struct s *)0)->c) == 1"
            , "__builtin_offsetof(struct s, d) == 8"
            , "sizeof(((struct s *)0)->d) == 8"
            ]
        , Test "union"
            (header ["union u { char c; int i[3]; };"])
            [ "sizeof(union u) == 12"
            , "_Alignof(union u) == 4"
            , "__builtin_offsetof(union u, c) == 0"
            , "sizeof(((union u *)0)->c) == 1"
            , "__builtin_offsetof(union u, i) == 0"
            , "sizeof(((union u *)0)->i) == 12"
            ]
        , Test "enum"
            (header ["enum e { A, B };"])
            ["sizeof(enum e) == 4", "_Alignof(enum e) == 4"]
        , Test "opaque with a known size"
            ( header ["struct s { int x; };", "typedef struct s t;", "void f(struct s *);"]
                & #prescriptive .~ Just (emptyData ["struct s", "t"])
            )
            [ "sizeof(struct s) == 4"
            , "_Alignof(struct s) == 4"
            , "sizeof(t) == 4"
            , "_Alignof(t) == 4"
            ]
        ]
    , testGroup "fields" $ map (testConditions getTestResources) [
          Test "bit-field"
            (header ["struct s { int a : 3; int : 5; int b; };"])
            [ "sizeof(struct s) == 8"
            , "_Alignof(struct s) == 4"
            , "__builtin_offsetof(struct s, b) == 4"
            , "sizeof(((struct s *)0)->b) == 4"
            ]
        , Test "flexible array member"
            (header ["struct s { int len; char data[]; };"])
            [ "sizeof(struct s) == 4"
            , "_Alignof(struct s) == 4"
            , "__builtin_offsetof(struct s, len) == 0"
            , "sizeof(((struct s *)0)->len) == 4"
            , "__builtin_offsetof(struct s, data) == 4"
            ]
        , Test "indirect"
            ( header [
                  "struct s {"
                , "  int x;"
                , "  struct { int y; int bits : 3; union { int i; float f; }; };"
                , "};"
                ]
            )
            [ "sizeof(struct s) == 16"
            , "_Alignof(struct s) == 4"
            , "__builtin_offsetof(struct s, x) == 0"
            , "sizeof(((struct s *)0)->x) == 4"
            , "__builtin_offsetof(struct s, y) == 4"
            , "sizeof(((struct s *)0)->y) == 4"
            , "__builtin_offsetof(struct s, i) == 12"
            , "sizeof(((struct s *)0)->i) == 4"
            , "__builtin_offsetof(struct s, f) == 12"
            , "sizeof(((struct s *)0)->f) == 4"
            ]
          -- C compilers accept uses of the fields of the member.
        , Test "unavailable anonymous member"
            (header ["struct s { __attribute__((unavailable)) struct { char c; }; };"])
            (oneChar "struct s")
        ]
    , testGroup "C names" $ map (testConditions getTestResources) [
          Test "unnamed"
            (header ["struct s { struct { char c; } named; };"])
            [ "sizeof(struct s) == 1"
            , "_Alignof(struct s) == 1"
            , "__builtin_offsetof(struct s, named) == 0"
            , "sizeof(((struct s *)0)->named) == 1"
            ]
        , Test "typedef of an unnamed type"
            ( header [
                  "typedef struct { char c; } s;"
                , "typedef union { char c; } u;"
                , "typedef enum { A } e;"
                ]
            )
            ( ["sizeof(e) == 4", "_Alignof(e) == 4"]
              ++ oneChar "s"
              ++ oneChar "u"
            )
        , Test "const typedef of an unnamed type"
            ( header [
                  "typedef const struct { char c; } s;"
                , "typedef struct { char c; } const t;"
                , "typedef const union { char c; } u;"
                , "typedef const enum { A } e;"
                , "typedef enum { B } const f;"
                ]
            )
            ( concat [
                  ["sizeof(e) == 4", "_Alignof(e) == 4"]
                , ["sizeof(f) == 4", "_Alignof(f) == 4"]
                , oneChar "s"
                , oneChar "t"
                , oneChar "u"
                ]
            )
        , Test "const typedef raises the alignment"
            ( header [
                  "typedef const struct { char c; } s __attribute__((aligned(16)));"
                , "typedef const enum { A } e __attribute__((aligned(16)));"
                ]
            )
            ( ["sizeof(e) == 4", "_Alignof(e) == 16"]
              ++ oneCharAligned "s" "s" 16
            )
        , Test "const typedef of an unnamed type that is also a macro"
            (header ["typedef const struct { char c; } s;", "#define s s"])
            -- The typedef conflicts with the macro, so we do not squash it, and
            -- nothing else names the struct.
            []
        , Test "typedef of the same name"
            (header ["typedef struct s { char c; } s;"])
            (oneChar "s")
        , Test "typedef of another name"
            (header ["typedef struct s { char c; } t;"])
            (oneCharAligned "struct s" "t" 1)
        , Test "typedef of another name raises the alignment"
            (header ["typedef struct s { char c; } t __attribute__((aligned(16)));"])
            (oneCharAligned "struct s" "t" 16)
        , Test "typedef of another name lowers the alignment"
            ( header [
                  "typedef struct __attribute__((aligned(4))) s { char c; } t"
                , "  __attribute__((aligned(2)));"
                ]
            )
            [ "sizeof(struct s) == 4"
            , "_Alignof(struct s) == 4"
            , "__builtin_offsetof(struct s, c) == 0"
            , "sizeof(((struct s *)0)->c) == 1"
            ]
        , Test "typedef of another name that is also a macro"
            ( header [
                  "typedef struct s { char c; } t __attribute__((aligned(16)));"
                , "#define t t"
                ]
            )
            -- The typedef conflicts with the macro, so we do not squash it.
            (oneChar "struct s")
        , Test "typedef of the same alignment"
            (header ["typedef struct { char c; } __attribute__((aligned(1))) s;"])
            (oneChar "s")
        , Test "typedef raises the alignment"
            (header ["typedef struct { char c; } s __attribute__((aligned(16)));"])
            (oneCharAligned "s" "s" 16)
        , Test "same name as a typedef of another struct"
            ( header [
                  "typedef struct r { char c; } s;"
                , "struct s { char c; };"
                ]
                -- Without this, both structs would get the Haskell name @S@.
                & #prescriptive .~ Just (specFile "Example" $ rename "struct s" "Other")
            )
            (oneCharAligned "struct r" "s" 1 ++ oneChar "struct s")
        , Test "same name as a function"
            (header ["struct s { char c; };", "int s(struct s *);"])
            (oneChar "struct s")
        , Test "same name as a deselected function"
            ( header ["struct s { char c; };", "int s(struct s *);"]
                & #selection .~ deselect "^s$"
            )
            (oneChar "struct s")
        , Test "same name as an external function"
            ( header ["struct s { char c; };", "int s(struct s *);"]
                & #external .~ Just (specFile "External" $ replace "s")
            )
            (oneChar "struct s")
        , Test "same name as a function that fails to parse"
            (header ["struct s { char c; };", "int s(struct s *, ...);"])
            (oneChar "struct s")
        , Test "same name as a global that fails to parse"
            (header ["struct s { char c; };", "extern long double s;"])
            (oneChar "struct s")
        ]
    , testGroup "no assertions" $ map (testNoAssertions getTestResources) [
          Test "opaque without a known size"
            (header ["struct s;", "void f(struct s *);"])
            ["f", "struct s"]
        , Test "neither struct, union, enum nor opaque"
            ( header [
                  "#define MACRO_VALUE 1"
                , "#define MACRO_TYPE int"
                , "typedef int typedef_int;"
                , "enum { UNTAGGED };"
                , "int function(void);"
                , "extern int global;"
                ]
            )
            [ "MACRO_TYPE"
            , "MACRO_VALUE"
            , "UNTAGGED"
            , "function"
            , "global"
            , "typedef_int"
            ]
        ]
    , testGroup "skipped" $ map (testSkipped getTestResources) [
          SkipTest "typedef omitted"
            ( header ["typedef struct { char c; } s;"]
                & #prescriptive .~ Just (specFile "Example" $ omit "s")
            )
            []
            [SkippedTypedefNotActive typedefS]
        , SkipTest "typedef external"
            ( header ["typedef struct { char c; } s;"]
                & #external .~ Just (specFile "External" $ replace "s")
            )
            []
            [SkippedTypedefNotActive typedefS]
        , SkipTest "typedef unusable"
            ( header [
                  "typedef struct s { char c; } s __attribute__((unavailable));"
                ]
            )
            []
            [SkippedTypedefNotActive typedefS]
        , SkipTest "typedef conflicting"
            (header ["typedef struct { char c; } s;", "typedef s s;"])
            []
            [SkippedTypedefNotActive typedefS]
        , SkipTest "typedef opaque and deselected"
            ( header ["typedef struct { char c; } s;"]
                & #prescriptive .~ Just (emptyData ["s"])
                & #selection    .~ deselect "^s$"
            )
            []
            [SkippedTypedefNotActive typedefS]
        , SkipTest "typedef opaque"
            ( header ["typedef struct { char c; } s;"]
                & #prescriptive .~ Just (emptyData ["s"])
            )
            -- For the typedef; we skip those for the struct.
            ["sizeof(s) == 1", "_Alignof(s) == 1"]
            [SkippedTypedefOpaque typedefS]
        , SkipTest "macro with the name of a tag"
            (header ["struct s { char c; };", "#define s 1"])
            []
            [SkippedTypeIsMacro structS]
        , SkipTest "macro with the name of a typedef"
            (header ["typedef struct { char c; } s;", "#define s s"])
            []
            [SkippedTypeIsMacro structS]
        , SkipTest "macro with the name of a field"
            ( header [
                  "struct s { char c; char d; char e; };"
                , "#define d 1"
                , "#define e"
                ]
            )
            [ "sizeof(struct s) == 3"
            , "_Alignof(struct s) == 1"
            , "__builtin_offsetof(struct s, c) == 0"
            , "sizeof(((struct s *)0)->c) == 1"
            ]
            [ SkippedFieldIsMacro $ C.ScopedName "d"
            , SkippedFieldIsMacro $ C.ScopedName "e"
            ]
        , SkipTest "unavailable field"
            ( header [
                  "#define INT int"
                , "struct s {"
                , "  char c;"
                , "  char d __attribute__((unavailable));"
                , "  INT reparsed __attribute__((unavailable));"
                , "  int bits : 3 __attribute__((unavailable));"
                , "  char flam[] __attribute__((unavailable));"
                , "};"
                ]
            )
            [ "sizeof(struct s) == 12"
            , "_Alignof(struct s) == 4"
            , "__builtin_offsetof(struct s, c) == 0"
            , "sizeof(((struct s *)0)->c) == 1"
            ]
            [ SkippedFieldUnavailable $ C.ScopedName "d"
            , SkippedFieldUnavailable $ C.ScopedName "reparsed"
            , SkippedFieldUnavailable $ C.ScopedName "flam"
            ]
        , SkipTest "unavailable indirect field"
            ( header [
                  "#define INT int"
                , "struct s {"
                , "  struct {"
                , "    char c;"
                , "    char d __attribute__((unavailable));"
                , "    union { INT reparsed __attribute__((unavailable)); };"
                , "  };"
                , "};"
                ]
            )
            [ "sizeof(struct s) == 8"
            , "_Alignof(struct s) == 4"
            , "__builtin_offsetof(struct s, c) == 0"
            , "sizeof(((struct s *)0)->c) == 1"
            ]
            [ SkippedFieldUnavailable $ C.ScopedName "d"
            , SkippedFieldUnavailable $ C.ScopedName "reparsed"
            ]
        , SkipTest "unavailable field that is also a macro"
            ( header [
                  "struct s { char c; char d __attribute__((unavailable)); };"
                , "#define d 1"
                ]
            )
            [ "sizeof(struct s) == 2"
            , "_Alignof(struct s) == 1"
            , "__builtin_offsetof(struct s, c) == 0"
            , "sizeof(((struct s *)0)->c) == 1"
            ]
            [SkippedFieldIsMacro $ C.ScopedName "d"]
        , SkipTest "typedef lowers the alignment"
            (header ["typedef struct s { int x; } s __attribute__((aligned(2)));"])
            [ "sizeof(s) == 4"
            , "__builtin_offsetof(s, x) == 0"
            , "sizeof(((s *)0)->x) == 4"
            ]
            [loweredAlignment]
        , SkipTest "const typedef lowers the alignment"
            (header ["typedef const struct { int x; } s __attribute__((aligned(2)));"])
            [ "sizeof(s) == 4"
            , "__builtin_offsetof(s, x) == 0"
            , "sizeof(((s *)0)->x) == 4"
            ]
            [loweredAlignment]
        ]
    , testGroup "option" [
          testCase "assert" $ do
            actual <- runOption getTestResources macroField $
              #assertLayout .~ AssertLayout
            actual.wrappers @?= 5
            actual.notices  @?= [SkippedFieldIsMacro $ C.ScopedName "x"]
        , testCase "do not assert" $ do
            actual <- runOption getTestResources macroField $
              #assertLayout .~ DoNotAssertLayout
            actual.wrappers @?= 0
            actual.notices  @?= []
        , testCase "assert without types" $ do
            actual <- runOption getTestResources macroField $
                ( #assertLayout .~ AssertLayout )
              . ( #categoryChoice % #cType .~ ExcludeCategory )
            actual.wrappers @?= 0
            actual.notices  @?= []
        ]
    ]
  where
    -- Two assertions, for the size and the alignment, between three pragmas; and
    -- one skipped field
    macroField :: Input
    macroField = header ["struct s { int x; };", "#define x 1"]

    typedefS, structS :: C.DeclName
    typedefS = C.DeclName{text = "s", kind = C.NameKindOrdinary}
    structS  = C.DeclName{text = "s", kind = C.NameKindTagged C.TagKindStruct}

    loweredAlignment :: SkippedAssertions
    loweredAlignment = SkippedAlignment TypedefAlignment{
          typedef          = typedefS
        , typedefAlignment = 2
        , typeAlignment    = 4
        }

    -- The conditions for a type with only the field @char c@
    oneChar :: String -> [String]
    oneChar typ = oneCharAligned typ typ 1

    -- The same, with the name and the value for the alignment
    oneCharAligned :: String -> String -> Int -> [String]
    oneCharAligned typ alignedTyp alignment = [
          "sizeof(" ++ typ ++ ") == 1"
        , "_Alignof(" ++ alignedTyp ++ ") == " ++ show alignment
        , "__builtin_offsetof(" ++ typ ++ ", c) == 0"
        , "sizeof(((" ++ typ ++ " *)0)->c) == 1"
        ]

{-------------------------------------------------------------------------------
  Input
-------------------------------------------------------------------------------}

data Input = Input{
      header       :: [String]
      -- | Prescriptive binding specification
    , prescriptive :: Maybe [String]
      -- | External binding specification
    , external     :: Maybe [String]
    , selection    :: Boolean SelectionPredicate
    }
  deriving stock (Generic)

header :: [String] -> Input
header ls = Input{
      header       = ls
    , prescriptive = Nothing
    , external     = Nothing
    , selection    = def
    }

-- | Select everything but the declarations whose C name matches
deselect :: Regex -> Boolean SelectionPredicate
deselect = BNot . BIf . SelectDecl . DeclNameMatches

headerName :: FilePath
headerName = "layout.h"

specFile :: String -> [String] -> [String]
specFile hsModule entries = [
      "version:"
    , "  hs_bindgen: 1.0.0.0"
    , "  binding_specification: '2.0'"
    , "hsmodule: " ++ hsModule
    ] ++ entries

emptyData :: [String] -> [String]
emptyData cNames = specFile "Example" $
       ["ctypes:"]
    ++ concat [
           [ "- headers: " ++ headerName
           , "  cname: " ++ cName
           , "  hsname: " ++ hsName
           ]
         | (cName, hsName) <- names
         ]
    ++ ["hstypes:"]
    ++ concat [
           ["- hsname: " ++ hsName, "  representation: emptydata"]
         | (_, hsName) <- names
         ]
  where
    names :: [(String, String)]
    names = zip cNames $ map (("Opaque" ++) . show) [1 :: Int ..]

omit :: String -> [String]
omit cName = [
      "ctypes:"
    , "- omit:"
    , "    headers: " ++ headerName
    , "    cname: " ++ cName
    ]

rename :: String -> String -> [String]
rename cName hsName = [
      "ctypes:"
    , "- headers: " ++ headerName
    , "  cname: " ++ cName
    , "  hsname: " ++ hsName
    ]

replace :: String -> [String]
replace cName = [
      "ctypes:"
    , "- headers: " ++ headerName
    , "  cname: " ++ cName
    , "  hsname: External"
    , "hstypes:"
    , "- hsname: External"
    ]

{-------------------------------------------------------------------------------
  Execution
-------------------------------------------------------------------------------}

data Test = Test{
      name     :: TestName
    , input    :: Input
      -- | See 'testConditions' and 'testNoAssertions'
    , expected :: [String]
    }

data SkipTest = SkipTest{
      name     :: TestName
    , input    :: Input
      -- | See 'testConditions'
    , expected :: [String]
    , skipped  :: [SkippedAssertions]
    }

-- | Expect these conditions, without @_Static_assert@, the message, and the
-- pragmas around the assertions
testConditions :: IO TestResources -> Test -> TestTree
testConditions getTestResources test =
    testSkipped getTestResources SkipTest{
        name     = test.name
      , input    = test.input
      , expected = test.expected
      , skipped  = []
      }

testSkipped :: IO TestResources -> SkipTest -> TestTree
testSkipped getTestResources test = testCase test.name $ do
    actual <- run getTestResources test.input
    map condition (filter (not . isPragma) actual.assertions) @?= test.expected
    actual.skipped @?= test.skipped
  where
    isPragma :: String -> Bool
    isPragma = ("#pragma" `isPrefixOf`)

    condition :: String -> String
    condition str = case stripPrefix "_Static_assert(" str of
        Just rest -> untilMessage rest
        Nothing   -> str

    untilMessage :: String -> String
    untilMessage = \case
        str | ", \"hs-bindgen:" `isPrefixOf` str -> ""
        c : cs                                   -> c : untilMessage cs
        []                                       -> ""

-- | Expect these active declarations, but neither assertions nor skipped ones
--
-- Without active declarations, a test for the absence of assertions would
-- always pass.
testNoAssertions :: IO TestResources -> Test -> TestTree
testNoAssertions getTestResources test = testCase test.name $ do
    actual <- run getTestResources test.input
    actual.active     @?= test.expected
    actual.assertions @?= []
    actual.skipped    @?= []

data Actual = Actual{
      -- | C names of the active declarations
      active     :: [String]
    , assertions :: [String]
    , skipped    :: [SkippedAssertions]
    }

-- | The assertions for all active declarations, sorted by name
run :: IO TestResources -> Input -> IO Actual
run getTestResources input = withInput input $ \test ->
    runTestHsBindgenSuccess (const $ pure ()) getTestResources test $ do
      unit <- FrontendPassA FinalPass
      let decls  = DeclDB.active DeclDB.AnyOrder unit.db
          result = layoutAssertions unit.db decls
      pure Actual{
          active     = map (Text.unpack . C.renderDeclNameC . (.id.declId.name)) decls
        , assertions = map (.definition) result.assertions
        , skipped    = map (.msg) result.skipped
        }

data ActualOption = ActualOption{
      -- | Number of C wrappers, assertions included
      wrappers :: Int
      -- | Reported at level 'Notice'
    , notices  :: [SkippedAssertions]
    }

-- | The bindings with the given backend configuration
runOption ::
     IO TestResources
  -> Input
  -> (BackendConfig -> BackendConfig)
  -> IO ActualOption
runOption getTestResources input onBackend = withInput input $ \test -> do
    noticesRef <- newIORef []
    let report :: Report SafeTraceMsg
        report level trace _str = case trace of
            SafeBackendMsg (BackendSkippedAssertions skipped) | level == Notice ->
              modifyIORef' noticesRef (skipped.msg :)
            _otherwise ->
              pure ()

        tracerConfig :: TracerConfig SafeLevel SafeTraceMsg
        tracerConfig = def{
              outputConfig = OutputConfigCustom OutputCustom{
                  report    = report
                , ansiColor = DisableAnsiColor
                }
            }
    result <-
      runTestHsBindgenWith
        tracerConfig
        (const $ pure ())
        getTestResources
        (test & #onBackend .~ onBackend)
        SingleHeaderMode
        RealRun
        (sum . map (length . fst) . toList <$> getFinalDecls)
    case result of
      Left err       -> assertFailure $ show err
      Right wrappers -> do
        notices <- reverse <$> readIORef noticesRef
        pure ActualOption{wrappers = wrappers, notices = notices}

-- | Write the input to a temporary directory
withInput :: Input -> (TestCase -> IO a) -> IO a
withInput input k =
    withSystemTempDirectory "hs-bindgen-test" $ \tmpDir -> do
      let writeLines :: FilePath -> [String] -> IO FilePath
          writeLines file ls = do
            writeFile (tmpDir </> file) $ unlines ls
            pure $ tmpDir </> file
      void $ writeLines headerName input.header
      prescriptive <- traverse (writeLines "prescriptive.yaml") input.prescriptive
      external     <- traverse (writeLines "external.yaml") input.external
      k $ defaultTest "layout"
        & #inputDir         .~ tmpDir
        & #cStandard        .~ c11
        & #tracePredicate   .~ tolerateAll
        & #specPrescriptive .~ prescriptive
        & #specExternal     .~ toList external
        & #onFrontend       .~ ( #selectionPredicate .~ input.selection )
