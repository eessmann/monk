-- | Validate a captured executable against the fixed public runtime protocol.
module Monk.Runtime.Compatibility (checkRuntimeFile) where

import Control.Concurrent (threadDelay)
import Control.Exception (IOException, try)
import Data.ByteString.Char8 qualified as B
import Monk.Host.Process
import Monk.Runtime.NativeTarget (runtimeDescriptionHeader, runtimeTarget, supportedNativeTarget)
import System.Exit (ExitCode (ExitSuccess))
import System.IO.Error (isAlreadyInUseError)

checkRuntimeFile :: FilePath -> [String] -> IO (Either String ())
checkRuntimeFile path operations = do
  observed <- describe (50 :: Int)
  pure $ case observed of
    Left failure -> Left ("cannot execute native runtime: " <> show failure)
    Right result
      | processTimedOut result -> Left "native runtime compatibility check timed out"
      | processExit result == ExitSuccess && B.null (processStderr result) ->
          case map B.unpack (B.lines (processStdout result)) of
            [header, capabilities, target]
              | supportedNativeTarget && header == runtimeDescriptionHeader && target == "target " <> runtimeTarget && all (`elem` map B.unpack (B.words (B.pack capabilities))) operations -> Right ()
            _ -> Left "native runtime ABI, profile, or operation capabilities do not match"
      | otherwise -> Left "native runtime compatibility check failed"
  where
    -- A child forked elsewhere in this process holds a copy of the descriptor
    -- that wrote this file until it execs. Linux reports that as a busy file.
    describe attempts =
      try @IOException (runProcess (ProcessSpec path ["--describe"] Nothing Nothing "" 5000000)) >>= \case
        Left failure | attempts > 0, isAlreadyInUseError failure -> threadDelay 10000 >> describe (attempts - 1)
        observed -> pure observed
