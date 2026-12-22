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
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Frame (ChildFrame, ChildMode (..), Frame, NativeEntry (ThroughHelper), Slot (..), childMode, childRuntime, childSnapshotSlots, childTraps, nativeCall, slot, slotValue)
import Language.Fish.Translator.Identifier (compilerCommandName, compilerIdentifier)
import Language.Fish.Translator.Session.Request qualified as Request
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
materializeChild :: Identifier -> ChildFrame -> ChildExecution -> Set Identifier -> Set Identifier -> [FishStatement] -> [FishStatement] -> Either Text ChildInvocation
materializeChild prefix child execution bindings arrays definitions body = do
  let frame = childRuntime child
      names = S.toAscList ((bindings <> S.fromList (map (slot frame) (childSnapshotSlots child))) S.\\ S.fromList ["SHLVL", "PWD"])
      snapshots = zipWith snapshot [0 :: Int ..] names
      vectors = zipWith snapshotArray [0 :: Int ..] (S.toAscList arrays)
      arguments = concatMap (\(_, values, _) -> values) (snapshots <> vectors)
      restore = concatMap (\(_, _, statements) -> statements) snapshots
      finalStatus = if null body then ExprLiteral "0" else slotValue frame SlotStatus
      wrapper = identifierText (prefix <> "_body")
      loadState = ExprCommandSubst (builtin "string" [value (ExprLiteral "split0"), RedirectVal (FileRedirect 0 InputFile (argument 1))] NE.:| [])
      script =
        MkScript
          ( [set [SetGlobal] "fish_read_limit" (ExprLiteral "0"), setList [SetGlobal] "argv" loadState]
              <> definitions
              <> restore
              <> [setList [] "argv" (ExprVariable (VarIndex "argv" (IndexRange (Just (ExprNumLiteral (length names * 4 + 1))) Nothing)))]
              <> concatMap (\(_, _, statements) -> statements) vectors
              <> [statement | childTraps child, statement <- Traps.initialize frame]
              <> [set [] (slot frame SlotErrexit) (ExprLiteral "0") | childMode child == SubstitutionChild]
              <> [set [] (slot frame SlotSuppress) (ExprLiteral "1") | childLexicallySuppressed execution]
              <> [ Stmt (Function (MkFishFunction wrapper [FuncUnknownFlag "--no-scope-shadowing"] [] (bodyNE (body <> [Stmt (ReturnScalar finalStatus)])))),
                   Stmt (Command (compilerCommandName wrapper) [value (ExprVariable (VarAll "argv"))]),
                   if childTraps child then Traps.exitWithStatus frame (variable "status") else builtin "exit" [value (variable "status")]
                 ]
          )
      stage = Request.SnapshotStage script (variable "SHLVL") (arguments <> [SomeArgument (ListArgument (ExprVariable (VarAll "argv")))])
      frames = map argumentExpression (NE.tail (Request.stageArguments stage))
      shadows = [setList [SetLocal, SetUnexport, SetUnpath] name (ExprVariable (VarAll name)) | name <- names <> S.toAscList arrays]
      launcher = identifierText (prefix <> "_launch")
      launch = Stmt (Function (MkFishFunction launcher [FuncUnknownFlag "--no-scope-shadowing"] [] (transportCommand frame (if childSupervised execution then CliChildRunSession else CliChildRun) "" frames shadows NE.:| [])))
      snapshotPrelude = concatMap (\(statements, _, _) -> statements) (snapshots <> vectors)
      prelude = snapshotPrelude <> [launch]
  pure (MkChildInvocation prelude snapshotPrelude (Stmt (Command (compilerCommandName launcher) [value (ExprVariable (VarAll "argv"))])) [require "fish", nativeRuntimeRequirement NativeDescriptorState "Observe original child stream descriptors", nativeRuntimeRequirement NativeChildRun "Owned child execution and byte transport", feature FunctionScopeSharing, feature NulDelimitedCapture, platformRequirement] (materializationStatistics frame script) stage shadows frame (childSupervised execution))
  where
    -- Indexed snapshot temporaries extend the child's own fresh prefix.
    temporary role index = compilerIdentifier (identifierText prefix <> role <> show index)
    snapshot index name =
      let present = temporary "_present_" index
          exported = temporary "_exported_" index
          count = temporary "_count_" index
          saved = temporary "_value_" index
          ordinal = index * 4 + 1
          query flags = builtinCommand "set" (map (value . ExprLiteral) ("--query" : flags <> [identifierText name]))
          setup =
            [ set [SetLocal] present (ExprLiteral "0"),
              set [SetLocal] exported (ExprLiteral "0"),
              set [SetLocal] count (ExprLiteral "0"),
              conditional (query []) [set [] present (ExprLiteral "1")] [],
              conditional (query ["--export"]) [set [] exported (ExprLiteral "1")] [],
              conditional (builtinCommand "set" [value (ExprLiteral "--query"), value (ExprLiteral (identifierText name <> "[1]"))]) [set [] count (ExprLiteral "1")] [],
              set [SetLocal] saved (snapshotValue name)
            ]
          restoreValue flags = conditional (equals (argument (ordinal + 2)) "1") [restoreSnapshot (SetUnpath : flags) name (argument (ordinal + 3))] [setList (SetUnpath : flags) name (ExprListLiteral [])]
          restore =
            [ conditional
                (equals (argument ordinal) "1")
                [conditional (equals (argument (ordinal + 1)) "1") [restoreValue [SetGlobal, SetExport]] [restoreValue [SetGlobal, SetUnexport]]]
                [builtin "set" [value (ExprLiteral "--erase"), value (ExprLiteral (identifierText name))]]
            ]
       in (setup, map (SomeArgument . ScalarArgument . variable) [present, exported, count, saved], restore)
    snapshotArray index name =
      let present = temporary "_array_present_" index
          saved = temporary "_array_values_" index
          count = temporary "_array_count_" index
          end = temporary "_array_end_" index
          next = temporary "_array_next_" index
          setup =
            [ set [SetLocal] present (ExprLiteral "0"),
              conditional (builtinCommand "set" [value (ExprLiteral "--query"), value (ExprLiteral (identifierText name))]) [set [] present (ExprLiteral "1")] [],
              setList [SetLocal] saved (ExprVariable (VarAll name)),
              set [SetLocal] count (ExprQuotedCommandSubst (builtin "count" [value (ExprVariable (VarAll saved))] NE.:| []))
            ]
          addition amount = ExprQuotedCommandSubst (builtin "math" [value (argument 2), value (ExprLiteral "+"), value (ExprLiteral amount)] NE.:| [])
          restored = ExprVariable (VarIndex "argv" (IndexRange (Just (ExprNumLiteral 3)) (Just (ExprMath (variable end NE.:| [])))))
          restore =
            [ set [SetGlobal] end (addition "2"),
              set [SetGlobal] next (addition "3"),
              conditional
                (equals (argument 1) "1")
                [conditional (equals (argument 2) "0") [setList [SetGlobal, SetUnexport, SetUnpath] name (ExprListLiteral [])] [setList [SetGlobal, SetUnexport, SetUnpath] name restored]]
                [builtin "set" [value (ExprLiteral "--erase"), value (ExprLiteral (identifierText name))]],
              setList [] "argv" (ExprVariable (VarIndex "argv" (IndexRange (Just (ExprMath (variable next NE.:| []))) Nothing)))
            ]
       in (setup, [SomeArgument (ScalarArgument (variable present)), SomeArgument (ScalarArgument (variable count)), SomeArgument (ListArgument (ExprVariable (VarAll saved)))], restore)
    argument index = ExprQuotedVariable (VarIndex "argv" (IndexSingle (ExprNumLiteral index)))
    -- Only the directory subsystem owns a list binding. Its variable-style
    -- byte encoding contains no slash or newline, so one scalar snapshot frame
    -- preserves the stack without widening ordinary scalar admission.
    snapshotValue name
      | name == "dirstack" =
          ExprQuotedCommandSubst
            (builtin "string" [value (ExprLiteral "join"), value (ExprLiteral "/"), value (ExprLiteral "--"), value (ExprCommandSubst (builtin "string" [value (ExprLiteral "escape"), value (ExprLiteral "--style=var"), value (ExprLiteral "--"), value (ExprVariable (VarAll "dirstack"))] NE.:| []))] NE.:| [])
      | otherwise = variable name
    restoreSnapshot flags name encoded
      | name == "dirstack" =
          setList
            flags
            "dirstack"
            (ExprCommandSubst (builtin "string" [value (ExprLiteral "unescape"), value (ExprLiteral "--style=var"), value (ExprLiteral "--"), value (ExprCommandSubst (builtin "string" [value (ExprLiteral "split"), value (ExprLiteral "/"), value (ExprLiteral "--"), value encoded] NE.:| []))] NE.:| []))
      | otherwise = set flags name encoded

-- | A compiled script, SHLVL and scalar/argv snapshot for the native owner.
-- Values remain pipe-framed data; they never cross an exec argv limit.
invocationFrames :: ChildInvocation -> [ExprOrRedirect]
invocationFrames = map argumentExpression . NE.tail . Request.stageArguments . childSessionStage

materializeCapture :: Identifier -> Maybe SourceRange -> ChildInvocation -> Either Text ChildCapture
materializeCapture prefix range invocation = do
  source <- maybe (Left "Command substitution byte diagnostics need the original source occurrence") (pure . rangeStart) range
  let packet = prefix <> "_packet"
      result = prefix <> "_result"
      status = prefix <> "_status"
      failure = prefix <> "_error"
      warning = srcFile source <> ": line " <> show (srcLine source) <> ": warning: command substitution: ignored null byte in input\n"
      producer = transportCommand (invocationFrame invocation) (if invocationSupervised invocation then CliChildCaptureSession else CliChildCapture) warning (invocationFrames invocation) (invocationShadows invocation)
      capture = ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] producer [PipeTo [] (builtin "string" [value (ExprLiteral "split0")])])) NE.:| [])
      member index = ExprQuotedVariable (VarIndex packet (IndexSingle (ExprNumLiteral index)))
      validPacket = builtinCommand "test" [value (ExprCommandSubst (builtin "count" [value (ExprVariable (VarAll packet))] NE.:| [])), value (ExprLiteral "="), value (ExprLiteral "3")]
      accepted = [set [] status (member 2), set [] result (member 3), set [] failure (ExprLiteral "")]
      check = conditional validPacket [conditional (equals (member 1) "ok") accepted []] []
  pure
    MkChildCapture
      { captureStatements = childSnapshotPrelude invocation <> [set [SetLocal] result (ExprLiteral ""), set [SetLocal] status (ExprLiteral "125"), set [SetLocal] failure (ExprLiteral "child-transport-failure"), setList [SetLocal] packet (ExprListLiteral []), Stmt (Begin (set [SetLocal] "fish_read_limit" (ExprLiteral "0") NE.:| [setList [] packet capture]) []), check],
        captureValue = variable result,
        captureStatus = variable status,
        captureError = variable failure,
        captureRequirements = nativeRuntimeRequirement NativeChildCapture "Command substitution byte transport" : childRequirements invocation
      }

materializePipeline :: Identifier -> FishExpr TStr -> NonEmpty ChildInvocation -> ChildPipeline
materializePipeline prefix pipefail invocations =
  let statuses = prefix <> "_statuses"
      selected = prefix <> "_status"
      current = prefix <> "_stage_status"
      firstInvocation NE.:| remaining = invocations
      pipeline = Stmt (Pipeline (MkFishJobPipeline False [] (childCommand firstInvocation) (map (PipeTo [] . childCommand) remaining)))
      choose = Stmt (For current (ExprVariable (VarAll statuses)) (conditional (equals (variable current) "0") [] [set [] selected (variable current)] NE.:| []) [])
      statements =
        concatMap childPrelude (toList invocations)
          <> [ pipeline,
               setList [SetLocal] statuses (ExprVariable (VarAll "pipestatus")),
               set [SetLocal] selected (ExprQuotedVariable (VarIndex statuses (IndexSingle (ExprNumLiteral (-1))))),
               conditional (equals pipefail "1") [choose] []
             ]
   in MkChildPipeline statements (variable selected) (concatMap childRequirements (toList invocations))

value :: (Typeable a) => FishExpr a -> ExprOrRedirect
value = ExprVal

variable :: Identifier -> FishExpr TStr
variable = ExprQuotedVariable . VarScalar

builtinCommand :: Text -> [ExprOrRedirect] -> FishCommand Atomic TStatus
builtinCommand name = Decorated DecBuiltin . Command (compilerCommandName name)

builtin :: Text -> [ExprOrRedirect] -> FishStatement
builtin name = Stmt . builtinCommand name

set :: [SetFlag] -> Identifier -> FishExpr TStr -> FishStatement
set flags name scalar = setList flags name (ExprListLiteral [scalar])

setList :: [SetFlag] -> Identifier -> FishExpr (TList TStr) -> FishStatement
setList flags name values = Stmt (Decorated DecBuiltin (Set flags name values))

equals :: FishExpr TStr -> Text -> FishCommand Atomic TStatus
equals actual expected = builtinCommand "test" [value actual, value (ExprLiteral "="), value (ExprLiteral expected)]

bodyNE :: [FishStatement] -> NonEmpty FishStatement
bodyNE = fromMaybe (builtin "true" [] NE.:| []) . NE.nonEmpty

conditional :: FishCommand grammar TStatus -> [FishStatement] -> [FishStatement] -> FishStatement
conditional condition yes no =
  Stmt (If (MkFishJobList (MkFishJobConjunction Nothing (MkFishJobPipeline False [] (Stmt condition) []) [] NE.:| [])) (bodyNE yes) no [])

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
      writer = builtin "printf" (value (ExprLiteral "%s\\0") : value (ExprLiteral warning) : value (variable descriptorMask) : frames)
      driver = nativeCall frame ThroughHelper mode []
      pipe = Stmt (Pipeline (MkFishJobPipeline False [] writer [PipeTo [] driver]))
      withInput = Stmt (Begin (pipe NE.:| []) [DuplicateRedirect 3 ReadFrom 0])
      -- Odd masks have an open stdin. A closed stdin must never be duplicated:
      -- Fish would fail the native exec before it could consume its metadata.
      launch = foldr (\mask fallback -> [conditional (equals (variable descriptorMask) mask) [withInput] fallback]) [pipe] ["1", "3", "5", "7"]
      probe = nativeCall frame ThroughHelper CliDescriptorState []
   in Stmt (Begin (bodyNE (shadows <> [probe, set [SetLocal] descriptorMask (variable "status")] <> launch)) [])
