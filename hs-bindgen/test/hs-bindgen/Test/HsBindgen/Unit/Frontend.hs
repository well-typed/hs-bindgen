module Test.HsBindgen.Unit.Frontend (tests) where

import Data.List
import Data.List.NonEmpty qualified as NE
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import Test.Tasty
import Test.Tasty.HUnit

import Clang.HighLevel.Types (SingleLoc)
import Clang.Version

import HsBindgen.Boot
import HsBindgen.Cache
import HsBindgen.Config.Internal
import HsBindgen.Errors
import HsBindgen.Frontend
import HsBindgen.Frontend.DeclDB qualified as DeclDB
import HsBindgen.Frontend.Pass.Final (Final)
import HsBindgen.Frontend.Pass.Parse.IsPass
import HsBindgen.Frontend.Pass.Parse.Result
import HsBindgen.Frontend.Placement
import HsBindgen.Frontend.TranslationUnit (TranslationUnit (..))
import HsBindgen.Imports
import HsBindgen.IR.C qualified as C
import HsBindgen.IR.Translation (DeclIdPair (..), ScopedNamePair (..))
import HsBindgen.Macro
import HsBindgen.Macro qualified as Macro
import HsBindgen.Macro.Syntax (MacroInvocation (..))
import HsBindgen.TraceMsg
import HsBindgen.Util.Tracer

import Test.Common.HsBindgen.Trace.Predicate
import Test.HsBindgen.Resources

{-------------------------------------------------------------------------------
  Tests
-------------------------------------------------------------------------------}

tests :: IO TestResources -> TestTree
tests getTestResources = testGroup "Test.HsBindgen.Unit.Frontend" [
      testGroup "Parse" [
          testParseSourceOrder getTestResources
        , testParseReparseInvocations getTestResources
        , testParseEachDeclOnce getTestResources
        , testParseFieldSizes getTestResources
        ]
    , testGroup "Final" [
          testFinalTypedefAlignments getTestResources
        ]
    ]

{-------------------------------------------------------------------------------
  Parse pass tests
-------------------------------------------------------------------------------}

testParseSourceOrder :: IO TestResources -> TestTree
testParseSourceOrder getTestResources =
  testWhenClangVersion (>= (20, 1, 0)) "ParseSourceOrder" $ do
    results <-
      execFrontend
        getTestResources
        c89
        ["test-artefacts" </> "headers" </> "golden" </> "macros" </> "parse"]
        "elaborate.h"
        getParseResults
    -- The Clang driver may add @-D@ options of its own, such as
    -- @-D__GCC_HAVE_DWARF2_CFI_ASM=1@.
    let notFromCommandLine :: ParseResult CExpr Parse -> Bool
        notFromCommandLine result = case getParseResultMaybeDecl result of
          Just decl | C.FromCommandLine <- decl.info.origin -> False
          _otherwise                                        -> True
    declNamesWithSourceOrderIndex <- forM (filter notFromCommandLine results) $ \result ->
      case getParseResultMaybeDecl result of
        Nothing   -> assertFailure $ "parse failed: " ++ show result
        Just decl -> do
          case decl.info.sourceOrderIndex of
            Nothing ->
              panicPure $
                "no source-order index for declaration " ++ show decl.id
            Just idx ->
              pure (show $ prettyForTrace decl.id, idx)
    -- 'getParseResults' returns declarations in sequence order (libclang's
    -- visitation order: macros first, then the rest).
    let declNamesSequenceOrderActual :: [String]
        declNamesSequenceOrderActual = map fst declNamesWithSourceOrderIndex
        declNamesSequenceOrderExpected :: [String]
        declNamesSequenceOrderExpected = [
             "'macro OUTER_A'"
           , "'macro INNER_A'"
           , "'macro INNER_B'"
           , "'macro OUTER_B'"
           , "'macro OUTER_C'"
           , "'outer_int'"
           , "'inner_int'"
           ]
    assertEqual "sequence order"
      declNamesSequenceOrderExpected
      declNamesSequenceOrderActual
    -- Sorting by the source-order index recovers source order.
    let declNamesSourceOrderActual :: [String]
        declNamesSourceOrderActual =
          map fst $ sortOn snd declNamesWithSourceOrderIndex
        declNamesSourceOrderExpected :: [String]
        declNamesSourceOrderExpected = [
            "'macro OUTER_A'"
          , "'outer_int'"
          , "'macro INNER_A'"
          , "'macro INNER_B'"
          , "'inner_int'"
          , "'macro OUTER_B'"
          , "'macro OUTER_C'"
          ]
    assertEqual "source order"
      declNamesSourceOrderExpected
      declNamesSourceOrderActual

-- | The macro invocations recorded for reparsing a declaration are exactly
-- those written in its source range
testParseReparseInvocations :: IO TestResources -> TestTree
testParseReparseInvocations getTestResources =
  testCase "ParseReparseInvocations" $ do
    results <-
      execFrontend
        getTestResources
        c89
        ["test-artefacts" </> "headers" </> "golden" </> "macros" </> "reparse"]
        "end_in_macro_arg.h"
        getParseResults
    let invocationsActual :: [(String, [Text])]
        invocationsActual = [
            (show $ prettyForTrace decl.id, sort names)
          | Just decl  <- map getParseResultMaybeDecl results
          , Just names <- [reparseInvocations decl.kind]
          ]
        invocationsExpected :: [(String, [Text])]
        invocationsExpected = [
            ("'f'"  , ["PARAMS", "T", "T"])
          , ("'g'"  , ["PARAMS", "U"])
            -- @ID(;)@ starts right after the declaration
          , ("'arr'", ["T"])
          ]
    forM_ invocationsExpected $ \(declName, expected) ->
      assertEqual declName (Just expected) (lookup declName invocationsActual)
  where
    reparseInvocations :: C.DeclKind CExpr Parse -> Maybe [Text]
    reparseInvocations = \case
      C.DeclFunction function -> Just $ reparseInfoNames function.ann
      C.DeclGlobal   global   -> Just $ reparseInfoNames global.ann
      _otherwise              -> Nothing

    reparseInfoNames :: ReparseInfo tokens -> [Text]
    reparseInfoNames = \case
      ReparseNeeded _ invocations -> map (.name) (toList invocations)
      ReparseNotNeeded            -> []

-- | Each declaration yields one parse result, returned by the traversal of its
-- semantic parent: a variable or function returns no nested declarations
testParseEachDeclOnce :: IO TestResources -> TestTree
testParseEachDeclOnce getTestResources =
  testCase "ParseEachDeclOnce" $ do
    results <-
      execFrontendWith
        tolerateAll
        getTestResources
        c11
        ["test-artefacts" </> "headers"]
        "parse_each_decl_once.h"
        getParseResults
    let keys :: [(C.PrelimDeclId, SingleLoc C.DeclPath)]
        keys = [
            (parseResultId r, (parseResultInfo r).loc)
          | r <- results
          ]
        duplicates :: [(C.PrelimDeclId, SingleLoc C.DeclPath)]
        duplicates = [ k | k :| _:_ <- NE.group (sort keys) ]
    assertEqual "duplicate parse results" [] duplicates
    -- The top-level traversal returns the tags defined in a variable or
    -- function, except those in the parameter list of the function itself.
    let namedTags :: [C.DeclName]
        namedTags = [
            name
          | C.PrelimDeclIdNamed name <- map parseResultId results
          , C.NameKindTagged _ <- [name.kind]
          ]
        unnamedTags :: [C.NameKind]
        unnamedTags = [
            unnamedId.kind
          | C.PrelimDeclIdUnnamed unnamedId <- map parseResultId results
          ]
    assertEqual "named tags"
      (sort [
          "enum e"
        , "struct rs"
        , "struct s"
        , "struct s2"
        , "struct s3"
        , "struct t"
        , "struct w"
        , "struct z"
        ])
      (sort namedTags)
    -- The types of @anon_v@, @uv@, @s2.in@ and @s3.in@
    assertEqual "unnamed tags"
      (sort $
          C.NameKindTagged C.TagKindUnion
        : replicate 3 (C.NameKindTagged C.TagKindStruct))
      (sort unnamedTags)
    -- Only a struct or union encloses a declaration.
    let enclosedByVarOrFun :: [(C.PrelimDeclId, C.PrelimDeclId)]
        enclosedByVarOrFun = [
            (decl.id, enc)
          | Just decl <- map getParseResultMaybeDecl results
          , C.EnclosingRef enc <- decl.enclosing
          , C.prelimDeclIdNameKind enc == C.NameKindOrdinary
          ]
    assertEqual "enclosed by a variable or function" [] enclosedByVarOrFun

-- | The size of a field, from @Parse@ to the last pass
testParseFieldSizes :: IO TestResources -> TestTree
testParseFieldSizes getTestResources = testCase "ParseFieldSizes" $
    withSystemTempDirectory "hs-bindgen-test" $ \tmpDir -> do
      writeFile (tmpDir </> "field_sizes.h") $ unlines [
          "#define INT int"
        , "typedef char bytes[];"
        , "struct a_rec {"
        , "  int bits : 3;"
        , "  short array[5];"
        , "  INT macro;"
        , "  struct { double indirect; int indirect_bits : 2; };"
        , "};"
        , "struct b_flam { int len; char data[]; };"
        , "struct c_typedef_flam { int len; bytes data; };"
        ]
      unit <-
        execFrontend getTestResources c11 [tmpDir] "field_sizes.h" $
          getCached . (.final)
      assertEqual "field sizes" expected [
          (decl.id.declId.name.text, structFieldSizes struct)
        | (_, DeclDB.Active decl) <- DeclDB.toList unit.db
        , not decl.id.declId.isUnnamed
        , C.DeclStruct struct <- [decl.kind]
        ]
  where
    expected :: [(Text, [(Text, Maybe Int)])]
    expected = [
          ("a_rec", [
              ("bits"         , Nothing)
            , ("array"        , Just 10)
            , ("macro"        , Just 4)
            , ("indirect"     , Just 8)
            , ("indirect_bits", Nothing)
            ])
        , ("b_flam"        , [("len", Just 4), ("data", Nothing)])
        , ("c_typedef_flam", [("len", Just 4), ("data", Nothing)])
        ]

    structFieldSizes :: C.Struct Final -> [(Text, Maybe Int)]
    structFieldSizes struct =
        concatMap fieldSizes struct.fields
          ++ map regularSize (toList $ C.flamStructField struct.flam)

    fieldSizes :: C.Field Final -> [(Text, Maybe Int)]
    fieldSizes = \case
        C.FieldRegular  field -> [regularSize field]
        C.FieldImplicit field -> map indirectSize field.indirect

    regularSize :: C.RegularField Final -> (Text, Maybe Int)
    regularSize field = (field.info.name.cName.text, field.size)

    indirectSize :: C.IndirectField Final -> (Text, Maybe Int)
    indirectSize field = (field.info.name.cName.text, field.size)

{-------------------------------------------------------------------------------
  Tests of the final translation unit
-------------------------------------------------------------------------------}

-- | The database has the alignment of each typedef, squashed or not
testFinalTypedefAlignments :: IO TestResources -> TestTree
testFinalTypedefAlignments getTestResources =
  testCase "FinalTypedefAlignments" $
    withSystemTempDirectory "hs-bindgen-test" $ \tmpDir -> do
      writeFile (tmpDir </> "typedef_alignments.h") $ unlines [
          "#define INT int"
        , "typedef int a_active;"
        , "typedef int b_active_aligned __attribute__((aligned(16)));"
        , "typedef INT c_active_macro;"
        , "typedef struct incomplete d_squashed_incomplete;"
        , "typedef struct { int x; } e_squashed;"
        , "typedef struct { int x; } f_squashed_aligned __attribute__((aligned(16)));"
        ]
      unit <-
        execFrontend getTestResources c11 [tmpDir] "typedef_alignments.h" $
          getCached . (.final)
      assertEqual "typedef alignments" expected [
          (declId.name.text, alignment)
        | (declId, entry) <- DeclDB.toList unit.db
        , Just alignment  <- [typedefAlignment entry]
        ]
  where
    expected :: [(Text, Maybe Int)]
    expected = [
          ("a_active"             , Just 4)
        , ("b_active_aligned"     , Just 16)
        , ("c_active_macro"       , Just 4)
        , ("d_squashed_incomplete", Nothing)
        , ("e_squashed"           , Just 4)
        , ("f_squashed_aligned"   , Just 16)
        ]

    -- 'Nothing' if the entry is not a typedef
    typedefAlignment :: DeclDB.Entry l Final -> Maybe (Maybe Int)
    typedefAlignment = \case
        DeclDB.Active decl
          | C.DeclTypedef typedef <- decl.kind -> Just typedef.alignment
        DeclDB.Squashed _ target               -> Just target.typedefAlignment
        _otherwise                             -> Nothing

{-------------------------------------------------------------------------------
  Auxiliary functions
-------------------------------------------------------------------------------}

testWhenClangVersion ::
     ((Int, Int, Int) -> Bool)
  -> TestName
  -> Assertion
  -> TestTree
testWhenClangVersion p name assertion
    | isRunnable = testCase  name assertion
    | otherwise  = testGroup name []
  where
    isRunnable :: Bool
    isRunnable = case runtimeClangVersion of
      ClangVersion version  -> p version
      ClangVersionUnknown _ -> False

execFrontend ::
     IO TestResources
  -> CStandard
  -> [FilePath]  -- ^ Include directories
  -> FilePath    -- ^ Header
  -> (FrontendArtefact Single CExpr -> IO a)
  -> IO a
execFrontend = execFrontendWith defaultTracePredicate

execFrontendWith ::
     TracePredicate Level TraceMsg
  -> IO TestResources
  -> CStandard
  -> [FilePath]  -- ^ Include directories
  -> FilePath    -- ^ Header
  -> (FrontendArtefact Single CExpr -> IO a)
  -> IO a
execFrontendWith predicate getTestResources cStdStr incDirs header k =
    withTracePredicate noReport predicate $ \tracer -> do
      clangArgs <- getTestClangArgsConfig cStdStr incDirs <$> getTestResources
      let bootConfig     = BootConfig clangArgs def def
          frontendConfig = def
          backendConfig  = def{ uniqueId = UniqueId "test" }
          config         = BindgenConfig bootConfig frontendConfig backendConfig
          bootTracer     = contramap TraceBoot tracer
          frontendTracer = contramap TraceFrontend tracer
      bootArtefact     <- runBoot bootTracer (pure . Macro.cExpr) config
                            [C.DirectiveHashInclude header]
      frontendArtefact <- runFrontend frontendTracer frontendConfig
        SingleHeaderMode bootArtefact
      k frontendArtefact
  where
    noReport :: a -> IO ()
    noReport = const $ pure ()

getParseResults :: FrontendArtefact Single CExpr -> IO [ParseResult CExpr Parse]
getParseResults = getCached . (.parse)
