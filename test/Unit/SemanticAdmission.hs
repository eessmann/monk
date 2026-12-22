{-# LANGUAGE OverloadedStrings #-}

module Unit.SemanticAdmission
  ( unitSemanticAdmissionTests,
  )
where

import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Data.Text.IO qualified as TIO
import Monk.Translation
import ShellSupport
  ( RunResult (..),
    Shell (..),
    prepareEnv,
    runShell,
    shouldRunIntegration,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit as H
import Test.Tasty.QuickCheck as QC

unitSemanticAdmissionTests :: TestTree
unitSemanticAdmissionTests =
  testGroup
    "Semantic admission"
    [ testGroup "exact" (map exactFixtureTest exactFixtures),
      testGroup "rejected" (map rejectedFixtureTest rejectedFixtures),
      testGroup "positive controls" (map exactFixtureTest positiveFixtures),
      testGroup
        "Fish control names reject before materialization"
        [ H.testCase (toString source) $ do
            result <- translateBashScript strictConfig "function-name.bash" source
            case result of
              Left (MkTranslationFailure diagnostics) ->
                H.assertBool
                  "expected a located function-name rejection"
                  (any (\diagnostic -> diagnosticCode diagnostic == MkDiagnosticCode "monk.semantic.function-name" && isJust (diagnosticRange diagnostic)) diagnostics)
              Right translation -> H.assertFailure ("invalid function name admitted: " <> toString (renderTranslation translation))
        | source <- ["and() { :; }; and", "and() { :; }; :", "function time { :; }; time", "function time { :; }; :", "begin() { :; }; begin"]
        ],
      testGroup "whole-artifact rejections" [rejectedFeature mode feature reason | (mode, feature, reason) <- rejectedFeatures],
      testGroup "whole-artifact admissions" [admittedFeature mode feature | (mode, feature) <- admittedFeatures],
      testGroup
        "the native fast path declares its requirements in startup order"
        [ declaresExactly "printf" "printf 'one\\n'" [native NativeWrite],
          declaresExactly "literal echo" "echo one" [native NativeWrite],
          declaresExactly "external command" "/bin/echo one" [RequiresCommand "/bin/echo", native NativeExec],
          declaresExactly "output and external commands" "printf 'one\\n'; /bin/echo two; /bin/cat /dev/null" [RequiresCommand "/bin/cat", RequiresCommand "/bin/echo", native NativeExec, native NativeWrite],
          declaresExactly "no native operation" ":" []
        ],
      QC.testProperty "generated feature combinations report the first violated rule" $
        QC.forAll (QC.elements [Standalone, Sourceable]) $ \mode ->
          QC.forAll (QC.sublistOf [minBound .. maxBound]) $ \features -> QC.ioProperty $ do
            result <- translateFeatures mode (featureSource features)
            pure $ case (expectedRejection mode features, result) of
              (Just reason, Left failure) -> rejections failure QC.=== [rejection reason]
              (Nothing, Right translation) -> translationExecutionStrategy translation QC.=== expectedStrategy features
              (expected, _) -> QC.counterexample ("expected " <> show expected <> ", got " <> either show (const "an admitted artifact") result) False
    ]

-- | The plan features that decide admission, in the order they are written.
data Feature = Arrays | Directories | Traps | Sessions | LaunchName | SessionName
  deriving stock (Show, Eq, Enum, Bounded)

-- | Sourceable entries lose arrays, sessions and undeclared names during
-- normalization, at the offending source. The rest are whole-artifact rules.
data Reason = LaunchBinding | DirectoryTrap | SessionBinding | ArrayContext | SessionContext | UndeclaredWrite
  deriving stock (Show, Eq)

-- | Codes and messages are the published contract of each rule.
rejection :: Reason -> (Text, Text)
rejection = \case
  LaunchBinding -> ("monk.semantic.launch-binding", "Source bindings may not overlap private standalone launch metadata")
  DirectoryTrap -> ("monk.semantic.directory-trap-signal", "Directory operations combined with EXIT/ERR traps require shared stdio error-state ownership across signal callbacks")
  SessionBinding -> ("monk.semantic.session-binding", "Source bindings may not overlap the private session transport")
  ArrayContext -> ("monk.semantic.array-context", "Owned arrays currently require standalone execution")
  SessionContext -> ("monk.semantic.session-context", "Owned jobs require standalone execution")
  UndeclaredWrite -> ("monk.semantic.undeclared-binding-write", "Sourceable writes require a declared writable scalar binding")

rejectedFeatures :: [(EntryMode, Text, Reason)]
rejectedFeatures =
  [ (Standalone, "MONK_LAUNCH_ORIGINAL=x", LaunchBinding),
    (Standalone, "printf '%s\\n' \"$MONK_LAUNCH_WRAPPER\"", LaunchBinding),
    (Standalone, "MONK_LAUNCH_WRAPPER=x; items=(a b); trap 'printf done' EXIT; pwd", LaunchBinding),
    (Sourceable, "printf '%s\\n' \"$MONK_LAUNCH_ORIGINAL\"", LaunchBinding),
    (Standalone, "trap 'printf done' EXIT; pwd", DirectoryTrap),
    (Standalone, "visit() { pwd; }; trap 'printf done' ERR; visit", DirectoryTrap),
    (Standalone, "MONK_SESSION_TOKEN=x; trap 'printf done' EXIT; pwd", DirectoryTrap),
    (Sourceable, "items=(a b)", ArrayContext),
    (Sourceable, "( items=(a b) )", ArrayContext),
    (Sourceable, "trap 'printf done' EXIT", SessionContext),
    (Sourceable, "(exit 3) & wait", SessionContext),
    (Sourceable, "printf text 3>&1", SessionContext),
    (Sourceable, "MONK_SESSION_TOKEN=x", UndeclaredWrite)
  ]
    <> [ (Standalone, name <> "=x; (exit 3) & wait", SessionBinding)
       | name <- ["MONK_SESSION_SOCKET", "MONK_SESSION_TOKEN", "MONK_SESSION_REPLY", "MONK_SESSION_FDS"]
       ]

admittedFeatures :: [(EntryMode, Text)]
admittedFeatures =
  [ (Standalone, "items=(a b)"),
    (Standalone, "trap 'printf done' EXIT"),
    (Standalone, "(exit 3) & wait"),
    (Standalone, "pwd"),
    (Sourceable, "pwd"),
    (Standalone, "MONK_SESSION_TOKEN=x"),
    (Standalone, "MONK_LAUNCH_OTHER=x")
  ]

rejectedFeature :: EntryMode -> Text -> Reason -> TestTree
rejectedFeature mode source reason = H.testCase (show mode <> ": " <> toString source) $ do
  result <- translateFeatures mode source
  case result of
    Left failure -> rejections failure @?= [rejection reason]
    Right translation -> H.assertFailure ("admitted a rejected artifact:\n" <> toString (renderTranslation translation))

admittedFeature :: EntryMode -> Text -> TestTree
admittedFeature mode source = H.testCase (show mode <> ": " <> toString source) $ do
  result <- translateFeatures mode source
  whenLeft_ result $ \failure -> H.assertFailure ("rejected an admissible artifact: " <> show failure)

rejections :: TranslationFailure -> [(Text, Text)]
rejections failure = [(diagnosticCodeText (diagnosticCode diagnostic), diagnosticMessage diagnostic) | diagnostic <- toList (failureDiagnostics failure)]

-- | Whole-artifact rules apply in a fixed order, normalization in source order.
expectedRejection :: EntryMode -> [Feature] -> Maybe Reason
expectedRejection Sourceable features = listToMaybe (mapMaybe located features)
  where
    located = \case
      Arrays -> Just ArrayContext
      Directories -> Nothing
      Traps -> Just SessionContext
      Sessions -> Just SessionContext
      LaunchName -> Just UndeclaredWrite
      SessionName -> Just UndeclaredWrite
expectedRejection Standalone features
  | LaunchName `elem` features = Just LaunchBinding
  | Traps `elem` features && Directories `elem` features = Just DirectoryTrap
  | SessionName `elem` features && expectedStrategy features == SupervisedExecution = Just SessionBinding
  | otherwise = Nothing

expectedStrategy :: [Feature] -> ExecutionStrategy
expectedStrategy features = if any (`elem` features) [Traps, Sessions] then SupervisedExecution else DirectExecution

featureSource :: [Feature] -> Text
featureSource features = T.intercalate "; " (":" : map statement features)
  where
    statement = \case
      Arrays -> "items=(a b)"
      Directories -> "pwd"
      Traps -> "trap 'printf done' EXIT"
      Sessions -> "(exit 3) & wait"
      LaunchName -> "MONK_LAUNCH_ORIGINAL=x"
      SessionName -> "MONK_SESSION_FDS=x"

-- | Permissive contracts, so nothing but the feature under test can reject. A
-- sourceable caller declares launch metadata only when the source reads it.
translateFeatures :: EntryMode -> Text -> IO (Either TranslationFailure TranslationResult)
translateFeatures mode source = translateBashScript config "admission.bash" source
  where
    declared = M.fromList [(name, ScalarBinding InputBinding GlobalBinding UnexportedBinding) | name <- ["MONK_LAUNCH_ORIGINAL"], ("$" <> name) `T.isInfixOf` source]
    config = case mode of
      Standalone -> strictConfig {directoryContract = StableDirectoryContract}
      Sourceable -> strictConfig {entryMode = Sourceable, callerContract = emptyCallerContract {callerVariables = declared, callerAmbientEffects = NoRelevantAmbientEffects, callerDirectory = Just (MkDirectoryPermissions ReadWriteDirectory ReadWriteDirectory ReadWriteDirectory ReadWriteDirectory)}}

native :: NativeOperation -> RuntimeProgram
native operation = RequiresNativeRuntime 2 Bash53Signed64Fish46 (S.singleton operation)

-- | The exact ordered requirements after the launch and base Fish profile.
declaresExactly :: String -> Text -> [RuntimeProgram] -> TestTree
declaresExactly name source expected = H.testCase name $ do
  result <- translateFeatures Standalone source
  case result of
    Left failure -> H.assertFailure ("strict translation failed: " <> show failure)
    Right translation -> map requirementProgram (translationRuntimeRequirements translation) @?= [native NativeLaunch, RequiresFishFeature Fish46] <> expected

data SemanticFixture = MkSemanticFixture
  { sfName :: String,
    sfPath :: FilePath
  }

exactFixtures :: [SemanticFixture]
exactFixtures =
  [ MkSemanticFixture "untaken option branch" "test/fixtures/semantic/untaken-option.bash",
    MkSemanticFixture "uncalled option function" "test/fixtures/semantic/uncalled-option-function.bash",
    MkSemanticFixture "multi-character IFS" "test/fixtures/semantic/ifs-set.bash",
    MkSemanticFixture "embedded quoted argv" "test/fixtures/semantic/quoted-argv-adjacent.bash",
    MkSemanticFixture "lazy case pattern" "test/fixtures/semantic/case-unreached-effect.bash",
    MkSemanticFixture "case fallthrough" "test/fixtures/semantic/case-fallthrough.bash",
    MkSemanticFixture "integer intermediate division" "test/fixtures/semantic/arithmetic-integral-intermediate.bash",
    MkSemanticFixture "dynamic caller local" "test/fixtures/semantic/dynamic-local.bash",
    MkSemanticFixture "constant dynamic command" "test/fixtures/semantic/dynamic-command.bash",
    MkSemanticFixture "compiled literal eval" "test/fixtures/semantic/eval-bash-syntax.bash"
  ]

rejectedFixtures :: [SemanticFixture]
rejectedFixtures =
  [MkSemanticFixture "sparse mixed array" "test/fixtures/semantic/array-mixed.bash"]

positiveFixtures :: [SemanticFixture]
positiveFixtures =
  [ MkSemanticFixture "simple command" "test/fixtures/semantic/positive-simple-command.bash",
    MkSemanticFixture "control flow" "test/fixtures/semantic/positive-control-flow.bash",
    MkSemanticFixture "function call" "test/fixtures/semantic/positive-function-call.bash"
  ]

exactFixtureTest :: SemanticFixture -> TestTree
exactFixtureTest MkSemanticFixture {sfName, sfPath} = H.testCaseSteps sfName $ \step -> do
  runnable <- shouldRunIntegration
  case runnable of
    Left reason -> step ("skipped: " <> reason)
    Right () -> do
      bashSrc <- TIO.readFile sfPath
      translated <- translateBashScript strictConfig sfPath bashSrc
      case translated of
        Left failure -> H.assertFailure ("strict translation failed: " <> show failure)
        Right translation -> do
          env <- prepareEnv
          bashResult <- runShell ShellBash env bashSrc
          fishResult <- runShell ShellFish env (renderTranslation translation)
          assertEquivalent sfName bashResult fishResult

rejectedFixtureTest :: SemanticFixture -> TestTree
rejectedFixtureTest MkSemanticFixture {sfName, sfPath} = H.testCase sfName $ do
  bashSrc <- TIO.readFile sfPath
  translated <- translateBashScript strictConfig sfPath bashSrc
  case translated of
    Left (MkTranslationFailure diagnostics) ->
      H.assertBool
        "expected a located semantic rejection, not a parse/infrastructure failure"
        ( any
            ( \diagnostic ->
                diagnosticPhase diagnostic == PhaseTranslate
                  && "monk.semantic." `T.isPrefixOf` diagnosticCodeText (diagnosticCode diagnostic)
                  && isJust (diagnosticRange diagnostic)
            )
            diagnostics
        )
    Right translation ->
      H.assertFailure
        ( "strict translation accepted a rejected semantic case:\n"
            <> toString (renderTranslation translation)
        )

assertEquivalent :: String -> RunResult -> RunResult -> H.Assertion
assertEquivalent fixtureName bashResult fishResult = do
  H.assertEqual (fixtureName <> ": exit status") (rrExit bashResult) (rrExit fishResult)
  H.assertEqual (fixtureName <> ": stdout") (rrStdoutBytes bashResult) (rrStdoutBytes fishResult)
  H.assertEqual (fixtureName <> ": stderr") (rrStderrBytes bashResult) (rrStderrBytes fishResult)
