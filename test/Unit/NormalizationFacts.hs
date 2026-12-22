{-# LANGUAGE OverloadedStrings #-}

-- | Flow facts observed only through the public translation facade: admitted
-- translations run under Bash and Fish, and rejections expose their codes.
module Unit.NormalizationFacts (unitNormalizationFactTests) where

import Data.List.NonEmpty qualified as NonEmpty
import Data.Text qualified as T
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Control qualified as Control
import Language.Bash.Plan.Identity
import Monk.Source (SourceEnvironment (..), SourceGraphFailure (..), translateSourceGraphWithEnvironment)
import Monk.Translation
  ( Diagnostic (..),
    DiagnosticCode (..),
    TranslationFailure (..),
    renderTranslation,
    strictConfig,
    translateBashScript,
  )
import Monk.Translation.Types (AmbientEffects (..), CallerContract (..), DirectoryContract (..), EntryMode (..), TranslateConfig (..), emptyCallerContract)
import ShellSupport
  ( RunResult (..),
    Shell (..),
    prepareEnv,
    runShell,
    shouldRunIntegration,
  )
import SourceTestSupport (renderGraph, requireGraph, withSources)
import System.Process (CreateProcess (cwd, env), proc, readCreateProcessWithExitCode)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit qualified as H

unitNormalizationFactTests :: TestTree
unitNormalizationFactTests =
  testGroup
    "Flow facts through the translation facade"
    [ testGroup
        "constants"
        [ exact "a constant command head survives straight-line flow" "cmd=printf; $cmd '%s\\n' ok" "ok\n",
          rejected "an owned function call forgets constant command heads" "cmd=printf; f() { :; }; f; $cmd '%s\\n' ok" "dynamic-command",
          exact "eval assignments establish constants for later statements" "eval 'cmd=printf'; $cmd '%s\\n' ok" "ok\n",
          exact "eval runs proved constant source text" "src=\"printf '%s\\\\n' ok\"; eval \"$src\"" "ok\n",
          rejected "trap handlers do not inherit constant command heads" "cmd=printf; trap '$cmd done' EXIT" "dynamic-command",
          rejected "ERR trap writes invalidate numeric facts after each command" "x=1; trap 'x=oops' ERR; false; printf '%s\\n' \"$((x))\"" "arithmetic-binding",
          exact "ERR trap writes keep unrelated numeric facts" "x=1; trap 'y=oops' ERR; false; printf '%s\\n' \"$((x))\"" "1\n",
          exactSource "constants assigned in a sourced file remain visible" ". ./dependency.bash\n$cmd '%s\\n' ok\n" "cmd=printf\n" "ok\n",
          rejected "a loop forgets constants after it exits" "cmd=printf; while false; do :; done; $cmd '%s\\n' ok" "dynamic-command",
          rejected "a loop body cannot invalidate a numeric fact of the next iteration" "x=1; while false; do x=oops; done" "loop-numeric-flow",
          exact "numeric facts survive a loop that preserves them" "x=0; while [[ $x -lt 3 ]]; do x=$((x + 1)); done; printf '%s\\n' \"$((x))\"" "3\n",
          exact "branches that agree on a constant keep it" "if test -n \"$HOME\"; then cmd=printf; else cmd=printf; fi; $cmd '%s\\n' ok" "ok\n",
          rejected "branches that disagree on a constant forget it" "if test -n \"$HOME\"; then cmd=printf; else cmd=echo; fi; $cmd '%s\\n' ok" "dynamic-command",
          rejected "an and-list right side does not prove a constant" "true && cmd=printf; $cmd '%s\\n' ok" "dynamic-command"
        ],
      testGroup
        "arrays"
        [ exact "dense arrays admit appends and the next indexed write" "a=(x y); a[2]=z; a+=(w); printf '%s\\n' \"${a[3]}\" \"${#a[@]}\"" "w\n4\n",
          rejected "a sparse indexed write is rejected" "a=(x y); a[3]=z" "array-sparse-write",
          rejected "an owned function call widens array shapes" "a=(x y); f() { :; }; f; printf '%s\\n' \"${a[0]}\"" "array-shape",
          rejected "a branch that changes array length loses density" "a=(x); if test -n \"$HOME\"; then a+=(y); fi; printf '%s\\n' \"${a[0]}\"" "array-shape",
          exact "branches that agree on an array shape keep it" "if test -n \"$HOME\"; then a=(x); else a=(y); fi; printf '%s\\n' \"${a[0]}\"" "x\n",
          rejected "trap handlers do not inherit array shapes" "a=(x); trap 'printf \"%s\\n\" \"${a[0]}\"' EXIT" "array-shape",
          rejected "ERR trap array writes widen the array after each command" "a=(x); trap 'a[0]=y' ERR; printf '%s\\n' \"${a[0]}\"" "array-shape",
          exact "eval array construction establishes a dense shape" "eval 'a=(x y)'; printf '%s\\n' \"${a[1]}\"" "y\n",
          exactSource "a sourced array construction remains dense" ". ./dependency.bash\nprintf '%s\\n' \"${a[1]}\"\n" "a=(x y)\n" "y\n",
          rejected "array writes inside loops are rejected" "for i in 1; do a=(x); done" "array-loop-write"
        ],
      testGroup
        "directory outcomes"
        [ exactDirectory "an and-list right side observes the successful cd edge" "cd /tmp && cd - >/dev/null; pwd",
          rejectedDirectory "an or-list right side observes the failed cd edge" "cd /tmp || cd -" "directory-oldpwd",
          exactDirectory "negation swaps the cd edges for an or-list" "! cd /tmp || cd - >/dev/null; pwd",
          rejectedDirectory "negation swaps the cd edges for an and-list" "! cd /tmp && cd -" "directory-oldpwd",
          exactDirectory "an if branch observes the successful cd edge" "if cd /tmp; then cd - >/dev/null; fi; pwd",
          rejectedDirectory "an else branch observes the failed cd edge" "if cd /tmp; then :; else cd -; fi" "directory-oldpwd",
          exactDirectory "a negated if condition swaps the cd edges" "if ! cd /tmp; then :; else cd - >/dev/null; fi; pwd",
          rejectedDirectory "an if joins both cd edges afterwards" "if cd /tmp; then :; fi; cd -" "directory-oldpwd",
          rejectedDirectory "a statement boundary drops the cd outcome" "cd /tmp; true && cd -" "directory-oldpwd"
        ],
      controlScopeTests,
      definitionIdentityTests,
      bodyEqualityTests
    ]

directoryConfig :: TranslateConfig
directoryConfig = strictConfig {directoryContract = StableDirectoryContract}

rejected :: String -> Text -> Text -> TestTree
rejected = rejectedWith strictConfig

rejectedDirectory :: String -> Text -> Text -> TestTree
rejectedDirectory = rejectedWith directoryConfig

rejectedWith :: TranslateConfig -> String -> Text -> Text -> TestTree
rejectedWith config name source code = H.testCase name $ do
  result <- translateBashScript config "flow-facts.bash" source
  case result of
    Left failure ->
      diagnosticCode (NonEmpty.head (failureDiagnostics failure)) H.@?= MkDiagnosticCode ("monk.semantic." <> code)
    Right translation ->
      H.assertFailure ("unproved flow produced executable output:\n" <> toString (renderTranslation translation))

exact :: String -> Text -> Text -> TestTree
exact name source expected = exactWith strictConfig name source (Just expected)

exactDirectory :: String -> Text -> TestTree
exactDirectory name source = exactWith directoryConfig name source Nothing

-- Admission is checked in process. Execution is compared only when the
-- integration prerequisites are present; otherwise the skip is reported.
exactWith :: TranslateConfig -> String -> Text -> Maybe Text -> TestTree
exactWith config name source expected = H.testCaseSteps name $ \step -> do
  result <- translateBashScript config "flow-facts.bash" source
  translation <- either (\failure -> H.assertFailure ("proved flow was rejected: " <> show failure) >> fail "unreachable") pure result
  readiness <- shouldRunIntegration
  case readiness of
    Left reason -> step ("skipped execution: " <> reason)
    Right () -> do
      environment <- filter ((/= "CDPATH") . fst) <$> prepareEnv
      bash <- runShell ShellBash environment source
      fish <- runShell ShellFish environment (renderTranslation translation)
      forM_ expected $ \value -> H.assertEqual "independent Bash stdout" value (rrStdout bash)
      H.assertBool "Bash stdout is nonempty" (not (T.null (rrStdout bash)))
      H.assertEqual "exit status" (rrExit bash) (rrExit fish)
      H.assertEqual "stdout" (rrStdoutBytes bash) (rrStdoutBytes fish)
      H.assertEqual "stderr" (rrStderrBytes bash) (rrStderrBytes fish)

exactSource :: String -> Text -> Text -> Text -> TestTree
exactSource name root dependency expected = H.testCaseSteps name $ \step ->
  withSources root [("dependency.bash", dependency)] $ \rootPath environment -> do
    graph <- requireGraph strictConfig environment rootPath
    readiness <- shouldRunIntegration
    case readiness of
      Left reason -> step ("skipped execution: " <> reason)
      Right () -> do
        generated <- renderGraph graph
        shellEnvironment <- prepareEnv
        let run command arguments =
              readCreateProcessWithExitCode
                (proc command arguments) {cwd = Just (sourceWorkingDirectory environment), env = Just shellEnvironment}
                ""
        bash <- run "bash" ["--noprofile", "--norc", rootPath]
        fish <- run "fish" ["--no-config", "-c", toString generated]
        let (_, bashStdout, _) = bash
        H.assertEqual "independent Bash stdout" (toString expected) bashStdout
        H.assertEqual "exit status, stdout, and stderr" bash fish

-- Identity and control witnesses are separate owners from the flow facts.

-- | Control roots decide which transfers each body may perform. A rejection
-- names the missing target; an admitted transfer agrees with Bash.
controlScopeTests :: TestTree
controlScopeTests =
  testGroup
    "control scopes"
    [ testGroup
        "return"
        [ rejected "a standalone entry has no return target" "return" "return-context",
          rejected "a child of the entry has no return target" "(return)" "return-context",
          rejected "a handler has no return target" "trap 'return' EXIT" "return-context",
          admittedSourceable "a sourceable entry returns to its caller" "return 3",
          exact "a function owns its return" "f() { return 3; }; f; printf '%s\\n' \"$?\"" "3\n",
          exact "a child keeps the enclosing function's return target" "f() { (return 3); printf '%s\\n' \"$?\"; }; f" "3\n",
          exactSource "a source owns its return" ". ./dependency.bash\nprintf '%s\\n' \"$?\"\n" "return 4\n" "4\n"
        ],
      testGroup
        "arguments"
        [ exact "a standalone entry owns its arguments" "set -- a b; shift; printf '%s\\n' \"$1\"" "b\n",
          rejectedWith sourceableConfig "a sourceable entry cannot shift its caller's arguments" "shift" "source-argv-mutation",
          rejectedWith sourceableConfig "a sourceable entry cannot replace its caller's arguments" "set -- x" "source-argv-mutation",
          admittedSourceable "a sourceable function shifts its own arguments" "f() { shift; }; f a b",
          rejectedSource "a source cannot shift arguments it borrows" ". ./dependency.bash\n" "shift\n" "source-argv-mutation",
          rejectedSource "a child of a source cannot shift arguments the source borrows" ". ./dependency.bash\n" "(shift)\n" "source-argv-mutation",
          rejectedSource "a source cannot replace its own arguments" ". ./dependency.bash a b\n" "set -- x\n" "source-argv-mutation",
          exactSource "a source and its children shift the arguments it owns" ". ./dependency.bash a b\n" "(shift; printf '%s\\n' \"$1\"); printf '%s\\n' \"$1\"\n" "b\na\n"
        ],
      testGroup
        "loop exits"
        [ rejected "an entry has no loop target" "break" "loop-control",
          rejected "a subshell does not inherit a loop target" "for i in 1; do (break); done" "loop-control",
          rejected "a substitution does not inherit a loop target" "for i in 1; do x=\"$(break)\"; done" "loop-control",
          rejected "a function does not inherit its caller's loop target" "f() { break; }; for i in 1; do f; done" "loop-control",
          rejected "a handler does not inherit a loop target" "for i in 1; do trap 'break' EXIT; done" "loop-control",
          rejectedSource "a source does not inherit a loop target" "for i in 1; do . ./dependency.bash; done\n" "break\n" "loop-control",
          rejected "an inner loop cannot exit the outer one" "for i in 1; do for j in 1; do break 2; done; done" "loop-control-depth",
          exact "each nested loop exits only itself" "for i in 1 2; do for j in a b; do printf '%s' \"$i$j\"; break; done; printf ';'; done" "1a;2a;",
          exact "a loop inside a child owns its exit" "for i in 1 2; do (for j in a b; do break; done; printf '%s' \"$i$j\"); done" "1a2a"
        ]
    ]

-- | A caller that accepts one function, @f@, and declares nothing else.
sourceableConfig :: TranslateConfig
sourceableConfig = strictConfig {entryMode = Sourceable, callerContract = emptyCallerContract {callerExportedFunctions = one "f", callerAmbientEffects = NoRelevantAmbientEffects}}

admittedSourceable :: String -> Text -> TestTree
admittedSourceable name source = H.testCase name $ do
  result <- translateBashScript sourceableConfig "flow-facts.bash" source
  whenLeft_ result $ \failure -> H.assertFailure ("owned transfer was rejected: " <> show failure)

rejectedSource :: String -> Text -> Text -> Text -> TestTree
rejectedSource name root dependency code = H.testCase name $
  withSources root [("dependency.bash", dependency)] $ \rootPath environment -> do
    result <- translateSourceGraphWithEnvironment strictConfig environment True rootPath
    case result of
      Left (MkSourceGraphFailure _ failure) -> diagnosticCode (NonEmpty.head (failureDiagnostics failure)) H.@?= MkDiagnosticCode ("monk.semantic." <> code)
      Right _ -> H.assertFailure "unowned transfer in a source was admitted"

definitionIdentityTests :: TestTree
definitionIdentityTests =
  H.testCase "source, imported and absent identities are disjoint" $ do
    occurrenceId (-1) H.@?= Nothing
    case occurrenceId 0 of
      Nothing -> H.assertFailure "zero is a valid parser occurrence"
      Just occurrence -> do
        let sourceDefinition = SourceDefinition (sourceId "<import>") occurrence
        H.assertBool "a source spelling cannot forge an import" (sourceDefinition /= ImportedDefinition (importedOccurrence 0))
        H.assertBool "absence is a separate definition kind" (sourceDefinition /= AbsentDefinition)
        H.assertBool "source document participates in definition identity" (sourceDefinition /= SourceDefinition (sourceId "other") occurrence)

bodyEqualityTests :: TestTree
bodyEqualityTests =
  H.testCase "existential bodies compare structure without comparing scope names" $ do
    let body literal = Control.withEntryControl Standalone $ \root ->
          Control.withLoopControl root $ \target loop -> P.forBody (Control.rootWitness loop) target [P.Statement Nothing (P.Invoke (P.Builtin "echo") [P.OneField (P.Literal literal)]), P.Statement Nothing (P.Break target)]
    body "a" H.@?= body "a"
    H.assertBool "semantic payload participates in equality" (body "a" /= body "b")
