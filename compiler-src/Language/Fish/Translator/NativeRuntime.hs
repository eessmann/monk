{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | Structural ownership of an installed or immutable-generation runtime.
module Language.Fish.Translator.NativeRuntime
  ( nativeRuntimeDefinition,
    nativeRuntimeSetup,
    entryDirectory,
    nativeWriterName,
    nativeWriterDefinition,
    nativeWriterInvocation,
  )
where

import Data.Set qualified as S
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Frame
import Language.Fish.Translator.Identifier (compilerCommandName, compilerIdentifier)
import Monk.Runtime.Abi2 (CliOpcode (CliPipePaths, CliRaiseSignal, CliWriteBuiltin))
import Monk.Translation.Types

-- | The wrapper keeps compiler-owned exports out of the primitive environment.
-- The executable itself is a scalar capability, not a parsed command string.
nativeRuntimeDefinition :: Frame -> Set Text -> FishStatement
nativeRuntimeDefinition frame bindings =
  Stmt
    ( Function
        ( MkFishFunction
            (helperName frame NativeHelper)
            [FuncUnknownFlag "--no-scope-shadowing"]
            []
            (fromMaybe (invoke :| []) (nonEmpty (shadows <> [invoke])))
        )
    )
  where
    shadows = [Stmt (Decorated DecBuiltin (Set [SetLocal, SetUnexport, SetUnpath] (compilerIdentifier name) (ExprVariable (VarAll (compilerIdentifier name))))) | name <- S.toAscList (S.delete "PWD" bindings)]
    invoke = nativePathInvocation frame [arg (ExprVariable (VarAll "argv"))]

-- | One source-output boundary preserves errno diagnostics and real SIGPIPE.
-- The status slot belongs to this helper, not to each scalar operand or call.
nativeWriterName :: Frame -> Text
nativeWriterName frame = helperName frame WriterHelper

nativeWriterDefinition :: Frame -> FishStatement
nativeWriterDefinition frame =
  Stmt (Function (MkFishFunction (nativeWriterName frame) [FuncCaptureVariable (slot frame SlotNativePath)] [] (producer :| [save, terminate, Stmt (ReturnScalar (slotValue frame SlotWriterStatus))])))
  where
    producer = Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [lit "%s\\0", arg (ExprVariable (VarAll "argv"))]) [PipeTo [] (nativeCall frame ThroughPath CliWriteBuiltin [])]))
    save = Stmt (Decorated DecBuiltin (Set [SetLocal] (slot frame SlotWriterStatus) (ExprListLiteral [scalar "status"])))
    terminate = choose (builtin "test" [arg (slotValue frame SlotWriterStatus), lit "=", lit "141"]) [nativeCall frame ThroughExec CliRaiseSignal [lit "13"]] []

nativeWriterInvocation :: Frame -> Maybe SourceRange -> Text -> [ExprOrRedirect] -> FishStatement
nativeWriterInvocation frame range name arguments =
  let origin = maybe "<input>" (srcFile . rangeStart) range
      line = maybe "1" (show . srcLine . rangeStart) range
   in Stmt (Command (helperCommand frame WriterHelper) (map lit [origin, line, name] <> arguments))

-- | Checks run inside the owned source body, or before standalone body effects.
-- A captured capability is checked again on a deferred exported invocation.
nativeRuntimeSetup :: TranslateConfig -> Frame -> Set NativeOperation -> [FishStatement]
nativeRuntimeSetup cfg frame requiredOperations
  | S.null operations = []
  | otherwise =
      [ set "fish_read_limit" (ExprLiteral "0"),
        Stmt (Decorated DecBuiltin (Set [SetLocal] path (ExprListLiteral [pathValue]))),
        choose (builtin "test" [lit "-n", arg pathValue]) [] [Stmt (Decorated DecBuiltin (Set [] path (ExprListLiteral [selected])))],
        Stmt (Decorated DecBuiltin (Set [SetLocal] path resolvedPath)),
        Stmt (Decorated DecBuiltin (Set [SetLocal] (slot frame SlotNativeDescription) (ExprCommandSubst (describe :| [])))),
        choose (builtin "test" [arg (scalar "status"), lit "=", lit "0"]) [] failure,
        choose (builtin "test" [arg (description 1), lit "=", lit "monk-runtime 2 bash53-i64"]) [] failure,
        choose (builtin "contains" [lit "--", arg (description 3), lit "target x86_64-linux", lit "target aarch64-linux", lit "target aarch64-darwin"]) [] failure,
        Stmt (Decorated DecBuiltin (Set [SetLocal] (slot frame SlotNativeCapabilities) (ExprCommandSubst (builtin "string" [lit "split", lit " ", lit "--", arg (description 2)] :| []))))
      ]
        <> [choose (builtin "contains" [lit "--", lit (nativeOperationName operation), arg (ExprVariable (VarAll (slot frame SlotNativeCapabilities)))]) [] failure | operation <- S.toAscList operations]
        <> [choose (nativeCall frame ThroughPath CliPipePaths [RedirectVal (FileRedirect 1 OverwriteFile (ExprLiteral "/dev/null")), RedirectVal (FileRedirect 2 OverwriteFile (ExprLiteral "/dev/null"))]) [] failure | S.member NativePipePaths operations]
  where
    operations = S.delete NativeLaunch requiredOperations
    path = slot frame SlotNativePath
    pathValue = slotValue frame SlotNativePath
    description = slotElement frame SlotNativeDescription
    resolvedPath = ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] (builtin "path" [lit "resolve", lit "--null-out", lit "--", arg pathValue]) [PipeTo [] (builtin "string" [lit "split0"])])) :| [])
    selected = case translationRuntime cfg of
      RuntimeOnPath -> capture (Stmt (CommandSearch "monk-runtime"))
      RuntimePath runtimePath -> ExprLiteral (toText runtimePath)
      RuntimeGeneration relative -> ExprStringConcat (entryDirectory frame) (ExprLiteral ("/" <> toText relative))
    describe = nativePathInvocation frame [lit "--describe", RedirectVal (FileRedirect 0 InputFile (ExprLiteral "/dev/null")), RedirectVal (FileRedirect 2 OverwriteFile (ExprLiteral "/dev/null"))]
    failure =
      [ builtin "printf" [lit "%s\n", lit "monk.runtime: missing or incompatible native runtime", RedirectVal (DuplicateRedirect 1 WriteTo 2)],
        if entryMode cfg == Sourceable then Stmt (ReturnScalar (ExprLiteral "125")) else builtin "exit" [lit "125"]
      ]

-- | A launcher wrapper retains the original entry's immutable artifact base.
-- Nested source members use their own filename, not the outer launch path.
-- The trailing slash-dot keeps directory newlines inside a quoted capture.
entryDirectory :: Frame -> FishExpr TStr
entryDirectory frame = ExprQuotedCommandSubst (filename :| [original, directory, result])
  where
    fileName = slotValue frame SlotEntryFilename
    filename = Stmt (Decorated DecBuiltin (Set [SetLocal] (slot frame SlotEntryFilename) (ExprListLiteral [capture (builtin "status" [lit "current-filename"])])))
    original = choose (builtin "test" [arg fileName, lit "=", arg (scalar "MONK_LAUNCH_WRAPPER"), lit "-a", lit "-n", arg (scalar "MONK_LAUNCH_ORIGINAL")]) [Stmt (Decorated DecBuiltin (Set [] (slot frame SlotEntryFilename) (ExprListLiteral [scalar "MONK_LAUNCH_ORIGINAL"])))] []
    directory = Stmt (Decorated DecBuiltin (Set [SetLocal] (slot frame SlotEntryDirectory) (ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] (builtin "path" [lit "dirname", lit "--null-out", lit "--", arg fileName]) [PipeTo [] (builtin "string" [lit "split0"])])) :| []))))
    result = builtin "printf" [lit "%s/.", arg (slotValue frame SlotEntryDirectory)]

arg :: (Typeable t) => FishExpr t -> ExprOrRedirect
arg = ExprVal

lit :: Text -> ExprOrRedirect
lit = arg . ExprLiteral

scalar :: Text -> FishExpr TStr
scalar = ExprQuotedVariable . VarScalar . compilerIdentifier

builtin :: Text -> [ExprOrRedirect] -> FishStatement
builtin name = Stmt . Decorated DecBuiltin . Command (compilerCommandName name)

set :: Text -> FishExpr TStr -> FishStatement
set name value = Stmt (Decorated DecBuiltin (Set [SetLocal] (compilerIdentifier name) (ExprListLiteral [value])))

capture :: FishStatement -> FishExpr TStr
capture statement = ExprQuotedCommandSubst (statement :| [])

choose :: FishStatement -> [FishStatement] -> [FishStatement] -> FishStatement
choose predicate yes no =
  Stmt (If (MkFishJobList (MkFishJobConjunction Nothing (MkFishJobPipeline False [] predicate []) [] :| [])) (fromMaybe (builtin "true" [] :| []) (nonEmpty yes)) no [])
