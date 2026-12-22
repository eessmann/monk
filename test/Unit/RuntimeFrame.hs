module Unit.RuntimeFrame
  ( unitRuntimeFrameTests,
  )
where

import Data.ByteString qualified as BS
import Monk.Translation
import ShellSupport (prepareEnv, shouldRunIntegration)
import System.Exit (ExitCode (..))
import System.FilePath ((</>))
import System.IO (withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import System.Process (CreateProcess (env, std_err, std_in, std_out), StdStream (UseHandle), proc, waitForProcess, withCreateProcess)
import System.Timeout qualified as Timeout
import Test.Tasty (TestTree, testGroup)
import Test.Tasty.HUnit qualified as H

-- | Compiler-owned runtime state crosses children, substitutions and trap
-- callbacks. Each case changes the state on one side of the boundary and
-- observes it on the other, against Bash.
unitRuntimeFrameTests :: TestTree
unitRuntimeFrameTests =
  testGroup
    "Runtime frame"
    [ testGroup
        "Compiler-owned state round trips"
        [ differential "status enters a substitution and the assignment status leaves it" "false; x=\"$(printf '%s' \"$?\")\"; printf '%s:%s\\n' \"$x\" \"$?\"",
          differential "subshell status returns to the parent" "(false; exit 4); printf '%s\\n' \"$?\"; (true); printf '%s\\n' \"$?\"",
          differential "pipeline stage status returns to the parent" "true | (exit 6); printf '%s\\n' \"$?\"",
          differential "status enters a nested substitution" "(exit 3); x=\"$(y=\"$(printf '%s' \"$?\")\"; printf '%s' \"$y\")\"; printf '%s\\n' \"$x\"",
          differential "errexit enters a subshell" "set -e; (false; printf skipped); printf unreachable",
          differential "errexit disabled in a subshell stays disabled only there" "set -e; (set +e; false; printf 'child:%s\\n' \"$?\"); printf 'parent\\n'; false; printf unreachable",
          differential "errexit enabled in a subshell does not leak" "(set -e; false; printf skipped); printf 'after:%s\\n' \"$?\"; false; printf 'still:%s\\n' \"$?\"",
          differential "errexit suppression enters a tested subshell" "set -e; if (false; printf 'child\\n'); then printf 'yes\\n'; fi; printf 'after\\n'",
          differential "errexit suppression enters a tested substitution" "set -e; x=\"$(false; printf ok)\" || true; printf '%s\\n' \"$x\"",
          differential "pipefail enters a substitution" "set -o pipefail; x=\"$( (exit 3) | true; printf '%s' \"$?\")\"; printf '%s\\n' \"$x\"",
          differential "pipefail enabled in a subshell does not leak" "(set -o pipefail; (exit 2) | true; printf 'child:%s\\n' \"$?\"); (exit 2) | true; printf 'parent:%s\\n' \"$?\"",
          differential "IFS enters a substitution" "IFS=:; v='a:b'; x=\"$(printf '<%s>' $v)\"; printf '%s\\n' \"$x\"",
          differential "IFS change in a subshell does not leak" "v='a:b'; (IFS=:; printf '<%s>' $v); printf '|'; printf '<%s>' $v; printf '\\n'",
          differential "IFS enters a pipeline stage" "IFS=:; v='a:b'; printf '%s\\n' x | { read -r ignored; printf '<%s>' $v; }; printf '\\n'",
          differential "last background PID enters a substitution" "true & p=$!; x=\"$(printf '%s' \"$!\")\"; wait; if test \"$x\" = \"$p\"; then printf 'same\\n'; fi",
          differential "last background PID set in a subshell does not leak" "printf '<%s>' \"$!\"; (true & wait); printf '<%s>\\n' \"$!\"",
          differential "status enters an EXIT handler after a subshell" "trap 'printf \"exit:%s\\n\" \"$?\"' EXIT; (exit 5)",
          differential "ERR handler observes a failed subshell" "trap 'printf \"err:%s\\n\" \"$?\"' ERR; (false); printf 'after:%s\\n' \"$?\"",
          differential "EXIT handler observes status after a substitution and a subshell" "trap 'printf \"exit:%s\\n\" \"$?\"' EXIT; x=\"$(printf child)\"; (exit 3)",
          differential "ERR handler observes a failed substitution" "trap 'printf \"err:%s\\n\" \"$?\"' ERR; x=\"$(exit 4)\"; printf 'after:%s\\n' \"$?\"",
          differential "EXIT handler installed in a subshell stays in the subshell" "(trap 'printf \"child-exit:%s\\n\" \"$?\"' EXIT; false); printf 'after:%s\\n' \"$?\""
        ],
      testGroup
        "Native call statistics"
        [ statistics "external command" strictConfig "printf '%s\\n' \"$1\" | cat" 27 5,
          statistics "field splitting" strictConfig "x=\"$1\"; printf '<%s>' $x" 3 0,
          statistics "pathname expansion" strictConfig "printf '<%s>' *.txt" 3 0,
          statistics "quoted arguments" strictConfig "printf '<%s>' \"x$@y\"" 3 0,
          statistics "conditional pattern" strictConfig "case \"$1\" in a*) printf a ;; *) printf other ;; esac" 4 0,
          statistics "arithmetic expansion" strictConfig "n=2; printf '%s\\n' \"$((n + 1))\"" 2 0,
          statistics "native writer" strictConfig "printf 'Hello %s\\n' \"$1\"; echo done" 2 0,
          statistics "command substitution" strictConfig "x=\"$(printf '%s' \"$1\")\"; printf '%s\\n' \"$x\"" 18 0,
          statistics "subshell and pipeline" strictConfig "(printf child); printf x | { cat; }" 43 5,
          statistics "directory change" (strictConfig {directoryContract = StableDirectoryContract}) "cd /; pwd -P" 5 0,
          statistics "background session" strictConfig "true & wait \"$!\"" 11 0,
          statistics "session input" strictConfig "read -r line; printf '%s\\n' \"$line\"" 11 0,
          statistics "traps" strictConfig "trap 'printf exit' EXIT; false" 11 0
        ]
    ]

-- | Native and external call counts are recognised from the structural Fish
-- tree, so they must stay unchanged when the call form moves between modules.
statistics :: String -> TranslateConfig -> Text -> Int -> Int -> TestTree
statistics name config source native external = H.testCase name $ do
  result <- translateBashScript config "frame-statistics.bash" source
  case result of
    Left failure -> H.assertFailure ("strict translation failed: " <> show failure)
    Right translation -> do
      let stats = translationStatistics translation
      H.assertEqual "native call sites" native (statisticsNativeCallSites stats)
      H.assertEqual "external call sites" external (statisticsExternalCallSites stats)

differential :: String -> Text -> TestTree
differential name source = H.testCaseSteps name $ \step -> do
  result <- translateBashScript strictConfig "runtime-frame.bash" source
  case result of
    Left failure -> H.assertFailure ("strict translation failed: " <> show failure)
    Right translated -> do
      readiness <- shouldRunIntegration
      case readiness of
        Left reason -> step ("skipped: " <> reason)
        Right () -> withSystemTempDirectory "monk-runtime-frame" $ \directory -> do
          let bashPath = directory </> "runtime-frame.bash"
              fishPath = directory </> "runtime-frame.fish"
          BS.writeFile bashPath (encodeUtf8 source)
          -- Diagnostics name the translated source, so translate the file path.
          translatedAtPath <- translateBashScript strictConfig bashPath source >>= either (\failure -> H.assertFailure (show failure) >> pure translated) pure
          BS.writeFile fishPath (encodeUtf8 (renderTranslation translatedAtPath))
          environment <- prepareEnv
          (bashCode, bashOut, bashErr) <- runBytes directory "bash" ["--noprofile", "--norc", bashPath] environment
          (fishCode, fishOut, fishErr) <- runBytes directory "fish" ["--no-config", fishPath] environment
          H.assertEqual "exit status" bashCode fishCode
          H.assertEqual "stdout bytes" bashOut fishOut
          H.assertEqual "stderr bytes" bashErr fishErr

runBytes :: FilePath -> String -> [String] -> [(String, String)] -> IO (ExitCode, ByteString, ByteString)
runBytes directory shell arguments environment = do
  let outputPath = directory </> (shell <> ".stdout")
      errorPath = directory </> (shell <> ".stderr")
      inputPath = directory </> (shell <> ".stdin")
  BS.writeFile inputPath "line\n"
  code <- withBinaryFile outputPath WriteMode $ \output -> withBinaryFile errorPath WriteMode $ \errors -> withBinaryFile inputPath ReadMode $ \inputHandle -> do
    let process = (proc shell arguments) {env = Just environment, std_in = UseHandle inputHandle, std_out = UseHandle output, std_err = UseHandle errors}
    withCreateProcess process $ \_ _ _ handle -> do
      completed <- Timeout.timeout 30000000 (waitForProcess handle)
      maybe (H.assertFailure "shell byte comparison timed out" >> pure (ExitFailure 125)) pure completed
  (code,,) <$> BS.readFile outputPath <*> BS.readFile errorPath
