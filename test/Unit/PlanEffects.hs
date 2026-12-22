{-# LANGUAGE OverloadedStrings #-}

-- | Finite plan effects observed only through the public translation facade:
-- child snapshots and native regions run under Bash and Fish, and in-process
-- cases inspect runtime requirements and rejection codes.
module Unit.PlanEffects (unitPlanEffectTests) where

import Data.List.NonEmpty qualified as NonEmpty
import Data.Set qualified as S
import Monk.Runtime.Abi2 (NativeOperation (NativeWrite))
import Monk.Translation
  ( Diagnostic (..),
    DiagnosticCode (..),
    RuntimeProgram (..),
    RuntimeRequirement (..),
    TranslationFailure (..),
    TranslationResult,
    renderTranslation,
    strictConfig,
    translateBashScript,
    translationRuntimeRequirements,
  )
import ShellSupport
  ( RunResult (..),
    Shell (..),
    prepareEnv,
    runShell,
    shouldRunIntegration,
  )
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit qualified as H

unitPlanEffectTests :: TestTree
unitPlanEffectTests =
  testGroup
    "Finite plan effects through the translation facade"
    [ exact "disabling inactive options still owns their modeled state" "set +e; set +o pipefail; false | true; printf '%s:' \"$?\"; false; printf '%s\\n' \"$?\"" "0:1\n",
      H.testCase "scalar reads and byte output use the native writer" $ do
        translation <- admitted "value=x; (printf '%s' \"$value\")"
        H.assertBool "native writer requirement" (usesNativeWriter translation),
      H.testCase "writes, calls, external commands and options need no native writer" $
        forM_ ["(x=1)", "f() { :; }; (f)", "(true; command cat)", "(set +e)"] $ \source -> do
          translation <- admitted source
          H.assertBool ("unexpected native writer: " <> toString source) (not (usesNativeWriter translation)),
      exact "effectful statements split a native output region in order" "x=0; a=(v w); f() { x=2; }; (printf '%s' \"$x\"; x=1; printf '%s' \"$x\"; printf '%s' \"${a[1]}\"; f; printf '%s\\n' \"$x\"); printf '%s\\n' \"$x\"" "01w2\n0\n",
      exact "a child reads its scalar and array snapshot while its writes stay local" "captured=seen; values=(a b); local_write=parent; (local_write=child; set +e; printf '%s:%s:%s\\n' \"$captured\" \"${values[1]}\" \"$local_write\" | cat); printf '%s\\n' \"$local_write\"" "seen:b:child\nparent\n",
      exact "a child owns its option transition" "set -e; (set +e; false; printf 'child\\n'); printf 'parent\\n'; false; printf 'unreachable\\n'" "child\nparent\n",
      exact "a nested group contributes its reads and writes to the child" "y=outer; ({ x=$y; printf '%s\\n' \"$x\" | cat; }); printf '<%s>\\n' \"${x-unset}\"" "outer\n<unset>\n",
      exact "a child captures the reads of a function it calls" "v=seen; g() { printf '%s\\n' \"$v\"; }; f() { g; }; (v=child; f); f" "child\nseen\n",
      rejected "a child cannot snapshot a Bash introspection binding" "(printf '%s' \"$BASH_VERSION\")" "child-snapshot",
      rejected "a called function's introspection read reaches the child snapshot" "f() { printf '%s' \"$BASH_VERSION\"; }; (f)" "child-snapshot"
    ]

usesNativeWriter :: TranslationResult -> Bool
usesNativeWriter = any (writes . requirementProgram) . translationRuntimeRequirements
  where
    writes (RequiresNativeRuntime _ _ operations) = S.member NativeWrite operations
    writes _ = False

admitted :: Text -> IO TranslationResult
admitted source =
  translateBashScript strictConfig "plan-effects.bash" source
    >>= either (\failure -> H.assertFailure ("admitted effects were rejected: " <> show failure)) pure

rejected :: String -> Text -> Text -> TestTree
rejected name source code = H.testCase name $ do
  result <- translateBashScript strictConfig "plan-effects.bash" source
  case result of
    Left failure -> diagnosticCode (NonEmpty.head (failureDiagnostics failure)) H.@?= MkDiagnosticCode ("monk.semantic." <> code)
    Right translation -> H.assertFailure ("unowned child state produced executable output:\n" <> toString (renderTranslation translation))

-- Admission is checked in process. Execution is compared only when the
-- integration prerequisites are present; otherwise the skip is reported.
exact :: String -> Text -> Text -> TestTree
exact name source expected = H.testCaseSteps name $ \step -> do
  translation <- admitted source
  readiness <- shouldRunIntegration
  case readiness of
    Left reason -> step ("skipped execution: " <> reason)
    Right () -> do
      environment <- prepareEnv
      bash <- runShell ShellBash environment source
      fish <- runShell ShellFish environment (renderTranslation translation)
      H.assertEqual "independent Bash stdout" expected (rrStdout bash)
      H.assertEqual "exit status" (rrExit bash) (rrExit fish)
      H.assertEqual "stdout" (rrStdoutBytes bash) (rrStdoutBytes fish)
      H.assertEqual "stderr" (rrStderrBytes bash) (rrStderrBytes fish)
