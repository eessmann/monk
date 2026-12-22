{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | Structural child programs and bounded byte/status transport. Child scripts
-- contain only already-lowered plans; helpers never interpret Bash source.
module Language.Fish.Translator.Child
  ( ChildMode (..),
    ChildExecution (..),
    ChildInvocation,
    childPrelude,
    childSnapshotPrelude,
    childCommand,
    childRequirements,
    childStatistics,
    childSessionStage,
    childCleanup,
    ChildCapture (..),
    ChildPipeline (..),
    materializeChild,
    materializeCapture,
    materializePipeline,
  )
where

import Data.List.NonEmpty qualified as NE
import Data.Set qualified as S
import Language.Fish.DSL.Argument
import Language.Fish.DSL.Executable (OwnedName, extendOwned, ownedCommand, ownedIdentifier)
import Language.Fish.DSL.Internal
import Language.Fish.DSL.Name (numberedIdentifier)
import Language.Fish.Translator.Boundary (helperNames)
import Language.Fish.Translator.Frame (ChildFrame, ChildMode (..), Frame, NativeEntry (ThroughHelper), Slot (..), childMode, childRuntime, childSnapshotSlots, childTraps, nativeCall, slot, slotValue)
import Language.Fish.Translator.Session.Request qualified as Request
import Language.Fish.Translator.Statement
import Language.Fish.Translator.Statistics (materializationStatistics)
import Language.Fish.Translator.Traps qualified as Traps
import Monk.Runtime.Abi2 (BodyOpcode (BodySnapshot), CliOpcode (CliChildCapture, CliChildCaptureSession, CliChildRun, CliChildRunSession, CliDescriptorState))
import Monk.Translation.Types
  ( FishFeature (FunctionScopeSharing, NulDelimitedCapture),
    NativeOperation (NativeChildCapture, NativeChildRun, NativeDescriptorState),
    PlatformCapability (PosixOwnedDescriptors),
    RequirementUse (..),
    RuntimeProgram (RequiresCommand, RequiresFishFeature, RequiresPlatformCapability),
    RuntimeRequirement (..),
    TranslationStatistics,
    nativeRuntimeRequirement,
  )

-- | How the parent reaches the child: lexical errexit suppression, and
-- whether a native session owner supervises it.
data ChildExecution = MkChildExecution
  { childLexicallySuppressed :: Bool,
    childSupervised :: Bool
  }
  deriving stock (Eq, Show)

data ChildInvocation = MkChildInvocation
  { childPrelude :: [FishStatement],
    childSnapshotPrelude :: [FishStatement],
    childCommand :: FishStatement,
    childRequirements :: [RuntimeRequirement],
    childStatistics :: TranslationStatistics,
    childSessionStage :: Request.Stage BodySnapshot,
    invocationShadows :: [FishStatement],
    invocationFrame :: Frame,
    invocationSupervised :: Bool
  }
  deriving stock (Eq, Show)

data ChildCapture = MkChildCapture
  { captureStatements :: [FishStatement],
    captureValue :: FishExpr TStr,
    captureStatus :: FishExpr TStr,
    captureError :: FishExpr TStr,
    captureRequirements :: [RuntimeRequirement]
  }
  deriving stock (Eq, Show)

data ChildPipeline = MkChildPipeline
  { pipelineStatements :: [FishStatement],
    pipelineStatus :: FishExpr TStr,
    pipelineRequirements :: [RuntimeRequirement]
  }
  deriving stock (Eq, Show)

-- | Child temporary prefix, the derived child frame, how the parent reaches
-- the child, visible Fish scalar and array names, owned helper/function
-- definitions, then the lowered child statements.
materializeChild :: OwnedName -> ChildFrame -> ChildExecution -> Set Identifier -> Set Identifier -> [FishStatement] -> [FishStatement] -> Either Text ChildInvocation
materializeChild prefix child execution bindings arrays definitions body = do
  let frame = childRuntime child
      names = S.toAscList ((bindings <> S.fromList (map (slot frame) (childSnapshotSlots child))) S.\\ S.fromList ["SHLVL", "PWD"])
      snapshots = zipWith snapshot [0 ..] names
      vectors = zipWith snapshotArray [0 ..] (S.toAscList arrays)
      arguments = concatMap (\(_, values, _) -> values) (snapshots <> vectors)
      restore = concatMap (\(_, _, statements) -> statements) snapshots
      finalStatus = if null body then ExprLiteral "0" else slotValue frame SlotStatus
      wrapper = extendOwned prefix "_body"
      loadState = ExprCommandSubst (builtin "string" [literalArg "split0", RedirectVal (FileRedirect 0 InputFile (argument 1))] NE.:| [])
      script =
        MkScript
          ( [assign [SetGlobal] "fish_read_limit" (ExprLiteral "0"), assignList [SetGlobal] "argv" loadState]
              <> definitions
              <> restore
              <> [assignList [] "argv" (elementsFrom "argv" (length names * 4 + 1))]
              <> concatMap (\(_, _, statements) -> statements) vectors
              <> [statement | childTraps child, statement <- Traps.initialize frame]
              <> [assign [] (slot frame SlotErrexit) (ExprLiteral "0") | childMode child == SubstitutionChild]
              <> [assign [] (slot frame SlotSuppress) (ExprLiteral "1") | childLexicallySuppressed execution]
              <> [ Stmt (Function (MkFishFunction (identifierText (ownedIdentifier wrapper)) [FuncUnknownFlag "--no-scope-shadowing"] [] (bodyNE (body <> [Stmt (ReturnScalar finalStatus)])))),
                   callFunction (ownedCommand wrapper) [arg (listVar "argv")],
                   if childTraps child then Traps.exitWithStatus frame (scalarVar "status") else builtin "exit" [arg (scalarVar "status")]
                 ]
          )
      stage = Request.SnapshotStage script (scalarVar "SHLVL") (arguments <> [SomeArgument (ListArgument (listVar "argv"))])
      frames = map argumentExpression (NE.tail (Request.stageArguments stage))
      shadows = [assignList [SetLocal, SetUnexport, SetUnpath] name (listVar name) | name <- names <> S.toAscList arrays]
      launcher = extendOwned prefix "_launch"
      launch = Stmt (Function (MkFishFunction (identifierText (ownedIdentifier launcher)) [FuncUnknownFlag "--no-scope-shadowing"] [] (transportCommand frame (if childSupervised execution then CliChildRunSession else CliChildRun) "" frames shadows NE.:| [])))
      snapshotPrelude = concatMap (\(statements, _, _) -> statements) (snapshots <> vectors)
      prelude = snapshotPrelude <> [launch]
  pure (MkChildInvocation prelude snapshotPrelude (callFunction (ownedCommand launcher) [arg (listVar "argv")]) [require "fish", nativeRuntimeRequirement NativeDescriptorState "Observe original child stream descriptors", nativeRuntimeRequirement NativeChildRun "Owned child execution and byte transport", feature FunctionScopeSharing, feature NulDelimitedCapture, platformRequirement] (materializationStatistics frame script) stage shadows frame (childSupervised execution))
  where
    -- Indexed snapshot temporaries extend the child's own fresh prefix.
    temporary role = numberedIdentifier (ownedIdentifier prefix <> role)
    snapshot index name =
      let present = temporary "_present_" index
          exported = temporary "_exported_" index
          count = temporary "_count_" index
          saved = temporary "_value_" index
          ordinal = fromIntegral index * 4 + 1
          setup =
            [ assign [SetLocal] present (ExprLiteral "0"),
              assign [SetLocal] exported (ExprLiteral "0"),
              assign [SetLocal] count (ExprLiteral "0"),
              ifStatements [queryVariable [] name] [assign [] present (ExprLiteral "1")] [],
              ifStatements [queryVariable ["--export"] name] [assign [] exported (ExprLiteral "1")] [],
              ifStatements [queryElement [] name 1] [assign [] count (ExprLiteral "1")] [],
              assign [SetLocal] saved (snapshotValue name)
            ]
          restoreValue flags = ifStatements [testEquals (argument (ordinal + 2)) "1"] [restoreSnapshot (SetUnpath : flags) name (argument (ordinal + 3))] [assignList (SetUnpath : flags) name (ExprListLiteral [])]
          restore =
            [ ifStatements
                [testEquals (argument ordinal) "1"]
                [ifStatements [testEquals (argument (ordinal + 1)) "1"] [restoreValue [SetGlobal, SetExport]] [restoreValue [SetGlobal, SetUnexport]]]
                [builtin "set" [literalArg "--erase", nameArg name]]
            ]
       in (setup, map (SomeArgument . ScalarArgument . scalarVar) [present, exported, count, saved], restore)
    snapshotArray index name =
      let present = temporary "_array_present_" index
          saved = temporary "_array_values_" index
          count = temporary "_array_count_" index
          end = temporary "_array_end_" index
          next = temporary "_array_next_" index
          setup =
            [ assign [SetLocal] present (ExprLiteral "0"),
              ifStatements [queryVariable [] name] [assign [] present (ExprLiteral "1")] [],
              assignList [SetLocal] saved (listVar name),
              assign [SetLocal] count (countOf saved)
            ]
          addition amount = ExprQuotedCommandSubst (builtin "math" [arg (argument 2), literalArg "+", literalArg amount] NE.:| [])
          restored = ExprVariable (VarIndex "argv" (IndexRange (Just (ExprNumLiteral 3)) (Just (ExprMath (scalarVar end NE.:| [])))))
          restore =
            [ assign [SetGlobal] end (addition "2"),
              assign [SetGlobal] next (addition "3"),
              ifStatements
                [testEquals (argument 1) "1"]
                [ifStatements [testEquals (argument 2) "0"] [assignList [SetGlobal, SetUnexport, SetUnpath] name (ExprListLiteral [])] [assignList [SetGlobal, SetUnexport, SetUnpath] name restored]]
                [builtin "set" [literalArg "--erase", nameArg name]],
              assignList [] "argv" (ExprVariable (VarIndex "argv" (IndexRange (Just (ExprMath (scalarVar next NE.:| []))) Nothing)))
            ]
       in (setup, [SomeArgument (ScalarArgument (scalarVar present)), SomeArgument (ScalarArgument (scalarVar count)), SomeArgument (ListArgument (listVar saved))], restore)
    argument = elementVar "argv"
    -- Only the directory subsystem owns a list binding. Its variable-style
    -- byte encoding contains no slash or newline, so one scalar snapshot frame
    -- preserves the stack without widening ordinary scalar admission.
    snapshotValue name
      | name == "dirstack" =
          ExprQuotedCommandSubst
            (builtin "string" [literalArg "join", literalArg "/", literalArg "--", arg (ExprCommandSubst (builtin "string" [literalArg "escape", literalArg "--style=var", literalArg "--", arg (listVar "dirstack")] NE.:| []))] NE.:| [])
      | otherwise = scalarVar name
    restoreSnapshot flags name encoded
      | name == "dirstack" =
          assignList
            flags
            "dirstack"
            (ExprCommandSubst (builtin "string" [literalArg "unescape", literalArg "--style=var", literalArg "--", arg (ExprCommandSubst (builtin "string" [literalArg "split", literalArg "/", literalArg "--", arg encoded] NE.:| []))] NE.:| []))
      | otherwise = assign flags name encoded

-- | A compiled script, SHLVL and scalar/argv snapshot for the native owner.
-- Values remain pipe-framed data; they never cross an exec argv limit.
invocationFrames :: ChildInvocation -> [ExprOrRedirect]
invocationFrames = map argumentExpression . NE.tail . Request.stageArguments . childSessionStage

-- | Erase the functions that a child's prelude defined in the parent.
childCleanup :: ChildInvocation -> [FishStatement]
childCleanup invocation = case helperNames (childPrelude invocation) of
  [] -> []
  names -> [builtin "functions" (map literalArg ("--erase" : names))]

materializeCapture :: Identifier -> Maybe SourceRange -> ChildInvocation -> Either Text ChildCapture
materializeCapture prefix range invocation = do
  source <- maybe (Left "Command substitution byte diagnostics need the original source occurrence") (pure . rangeStart) range
  let packet = prefix <> "_packet"
      result = prefix <> "_result"
      status = prefix <> "_status"
      failure = prefix <> "_error"
      warning = srcFile source <> ": line " <> show (srcLine source) <> ": warning: command substitution: ignored null byte in input\n"
      producer = transportCommand (invocationFrame invocation) (if invocationSupervised invocation then CliChildCaptureSession else CliChildCapture) warning (invocationFrames invocation) (invocationShadows invocation)
      capture = ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] producer [PipeTo [] (builtin "string" [literalArg "split0"])])) NE.:| [])
      member = elementVar packet
      validPacket = builtin "test" [arg (ExprCommandSubst (builtin "count" [arg (listVar packet)] NE.:| [])), literalArg "=", literalArg "3"]
      accepted = [assign [] status (member 2), assign [] result (member 3), assign [] failure (ExprLiteral "")]
      check = ifStatements [validPacket] [ifStatements [testEquals (member 1) "ok"] accepted []] []
  pure
    MkChildCapture
      { captureStatements = childSnapshotPrelude invocation <> [assign [SetLocal] result (ExprLiteral ""), assign [SetLocal] status (ExprLiteral "125"), assign [SetLocal] failure (ExprLiteral "child-transport-failure"), assignList [SetLocal] packet (ExprListLiteral []), Stmt (Begin (assign [SetLocal] "fish_read_limit" (ExprLiteral "0") NE.:| [assignList [] packet capture]) []), check],
        captureValue = scalarVar result,
        captureStatus = scalarVar status,
        captureError = scalarVar failure,
        captureRequirements = nativeRuntimeRequirement NativeChildCapture "Command substitution byte transport" : childRequirements invocation
      }

materializePipeline :: Identifier -> FishExpr TStr -> NonEmpty ChildInvocation -> ChildPipeline
materializePipeline prefix pipefail invocations =
  let statuses = prefix <> "_statuses"
      selected = prefix <> "_status"
      current = prefix <> "_stage_status"
      firstInvocation NE.:| remaining = invocations
      pipeline = Stmt (Pipeline (MkFishJobPipeline False [] (childCommand firstInvocation) (map (PipeTo [] . childCommand) remaining)))
      choose = Stmt (For current (listVar statuses) (ifStatements [testEquals (scalarVar current) "0"] [] [assign [] selected (scalarVar current)] NE.:| []) [])
      statements =
        concatMap childPrelude (toList invocations)
          <> [ pipeline,
               assignList [SetLocal] statuses (listVar "pipestatus"),
               assign [SetLocal] selected (elementVar statuses (-1)),
               ifStatements [testEquals pipefail "1"] [choose] []
             ]
   in MkChildPipeline statements (scalarVar selected) (concatMap childRequirements (toList invocations))

require :: Text -> RuntimeRequirement
require command = MkRuntimeRequirement (RequiresCommand command) (MkRequirementUse "Owned child execution and byte transport" Nothing NE.:| [])

feature :: FishFeature -> RuntimeRequirement
feature capability = MkRuntimeRequirement (RequiresFishFeature capability) (MkRequirementUse "Owned child snapshots and launch scope" Nothing NE.:| [])

platformRequirement :: RuntimeRequirement
platformRequirement = MkRuntimeRequirement (RequiresPlatformCapability PosixOwnedDescriptors) (MkRequirementUse "Owned POSIX child descriptors and private transport files" Nothing NE.:| [])

-- | Duplicate the original stdin before connecting the metadata pipe. Every
-- payload crosses a builtin byte writer, never an executable argument boundary.
transportCommand :: Frame -> CliOpcode -> Text -> [ExprOrRedirect] -> [FishStatement] -> FishStatement
transportCommand frame mode warning frames shadows =
  let descriptorMask = slot frame SlotNativeChildDescriptors
      writer = builtin "printf" (literalArg "%s\\0" : literalArg warning : arg (scalarVar descriptorMask) : frames)
      driver = nativeCall frame ThroughHelper mode []
      pipe = Stmt (Pipeline (MkFishJobPipeline False [] writer [PipeTo [] driver]))
      withInput = Stmt (Begin (pipe NE.:| []) [DuplicateRedirect 3 ReadFrom 0])
      -- Odd masks have an open stdin. A closed stdin must never be duplicated:
      -- Fish would fail the native exec before it could consume its metadata.
      launch = foldr (\mask fallback -> [ifStatements [testEquals (scalarVar descriptorMask) mask] [withInput] fallback]) [pipe] ["1", "3", "5", "7"]
      probe = nativeCall frame ThroughHelper CliDescriptorState []
   in Stmt (Begin (bodyNE (shadows <> [probe, assign [SetLocal] descriptorMask (scalarVar "status")] <> launch)) [])
