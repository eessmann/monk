-- | Session operations observed through the public translation facade. Each
-- script carries operands whose framing, order or descriptor scope would be
-- visible in Bash's output, status or diagnostics if a request changed it.
module Unit.SessionRequest (unitSessionRequestTests) where

import Data.Text qualified as T
import Monk.Translation
import ShellSupport (prepareEnv, readCreateProcessWithTimeout, shouldRunIntegration)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (cwd, env), proc)
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit qualified as H

unitSessionRequestTests :: TestTree
unitSessionRequestTests =
  testGroup
    "Session requests through the translation facade"
    [ testGroup
        "Operand framing"
        [ session "a failed append keeps its source site, descriptor and empty path" (onLine12 "printf value 9>>\"\"; printf 'status:%s' \"$?\"") [] "" (0, "status:1"),
          session "read keeps an empty delimiter and fills exactly its destinations" "first=old; second=old; read -r -d '' first second; printf '<%s><%s>:%s' \"$first\" \"$second\" \"$?\"" [] " one two three \nmore" (0, "<one><two three \nmore>:1"),
          session "read clears destinations beyond the available fields" "third=old; read -r -d , first second third; printf '<%s><%s><%s>:%s' \"$first\" \"$second\" \"$third\" \"$?\"" [] "one,rest" (0, "<one><><>:0"),
          session "external arguments keep empty fields around the argument list" (supervised "sh -c 'printf \"<%s>\" \"$#\" \"$@\"' sh \"\" \"$@\" ''") ["", "a b", ""] "" (0, "<5><><><a b><><>"),
          session "an empty argument list adds no external field" (supervised "sh -c 'printf \"<%s>\" \"$#\" \"$@\"' sh \"\" \"$@\"") [] "" (0, "<1><>"),
          session "a missing external command reports its source site" (onLine12 (supervised "./missing; printf ':%s' \"$?\"")) [] "" (0, ":127"),
          session "a background child keeps its script text, bindings and arguments" "quote='it'\\''s \\ \"$x\"'; { printf '<%s>' \"$#\" \"$@\" \"$quote\"; printf '%s' 'a\nb'; } & wait \"$!\"; printf ':%s' \"$?\"" ["", "a b"] "" (0, "<2><><a b><it's \\ \"$x\">a\nb:0")
        ],
      testGroup
        "Pipeline stages"
        [ session "every stage reads the status from before the pipeline" (supervised "(exit 3); sh -c 'printf \"%s:\" \"$1\"' sh \"$?\" | sh -c 'cat; printf \"%s\" \"$1\"' sh \"$?\"; printf '|%s' \"$?\"") [] "" (0, "3:3|0"),
          session "a stage's writes reach neither a later stage nor the parent" (supervised "x=parent; { printf '%s:' \"$x\"; x=first; } | { cat; printf '%s:' \"$x\"; x=second; } | { cat; printf '%s' \"$x\"; }; printf '|%s' \"$x\"") [] "" (0, "parent:parent:parent|parent")
        ],
      testGroup
        "Descriptor scopes"
        [ session "return leaves every nested redirection of its function" "printf 'in\\n' > input; f() { { { read -r v <&3; printf '%s' \"$v\"; return 3; } 3< input; } > output; }; f; printf '%s:' \"$?\"; cat output; printf ':after'" [] "" (0, "3:in:after"),
          session "break and continue leave the redirection inside the loop" "for i in 1 2 3; do { if test \"$i\" = 3; then break; fi; printf '%s' \"$i\"; continue; } >> output; printf skipped; done; printf 'after:'; cat output" [] "" (0, "after:12"),
          session "break keeps the redirection around the loop" "{ for i in 1 2 3; do { test \"$i\" = 2 && break; printf '%s' \"$i\"; } >> inner; done; printf outer; } > output; printf 'after:'; cat output inner" [] "" (0, "after:outer1"),
          session "errexit stops inside a redirected compound statement" "set -e; { printf body; false; printf skipped; } > output; printf unreachable" [] "" (1, ""),
          session "errexit stops after a redirected simple statement" "set -e; false > output; printf unreachable" [] "" (1, "")
        ]
    ]
  where
    onLine12 = (T.replicate 11 "\n" <>)
    -- A background job selects the native session owner for the whole script.
    supervised = ("true & wait; " <>)

-- | Admission and the execution strategy are checked in process. Execution is
-- compared only when the integration prerequisites are present; otherwise the
-- skip is reported.
session :: String -> Text -> [String] -> Text -> (Int, Text) -> TestTree
session name source arguments input (expectedStatus, expectedOutput) = H.testCaseSteps name $ \step -> do
  translated <- translateBashScript strictConfig scriptName source >>= either (\failure -> H.assertFailure ("session operation was rejected: " <> show failure)) pure
  translationExecutionStrategy translated H.@?= SupervisedExecution
  readiness <- shouldRunIntegration
  case readiness of
    Left reason -> step ("skipped execution: " <> reason)
    Right () -> do
      environment <- prepareEnv
      let run shell flags script = withSystemTempDirectory "monk-session-request" $ \directory -> do
            writeFileText (directory </> scriptName) script
            readCreateProcessWithTimeout 30000000 (proc shell (flags <> [scriptName] <> arguments)) {cwd = Just directory, env = Just environment} (toString input)
      bash@(status, output, _) <- run "bash" ["--noprofile", "--norc"] source
      fish <- run "fish" ["--no-config"] (renderTranslation translated)
      H.assertEqual "independent Bash status" (if expectedStatus == 0 then ExitSuccess else ExitFailure expectedStatus) status
      H.assertEqual "independent Bash stdout" (toString expectedOutput) output
      H.assertEqual "status, stdout and stderr" bash fish
  where
    -- Diagnostics repeat this spelling, so both shells run it by this name.
    scriptName = "source name.sh"
