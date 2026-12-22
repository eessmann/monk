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
import Language.Fish.Translator.Statement
import Monk.Runtime.Abi2 (CliOpcode (CliPipePaths, CliRaiseSignal, CliWriteBuiltin))
import Monk.Translation.Types

-- | The wrapper keeps compiler-owned exports out of the primitive environment.
-- The executable itself is a scalar capability, not a parsed command string.
nativeRuntimeDefinition :: Frame -> Set Identifier -> FishStatement
nativeRuntimeDefinition frame bindings =
  Stmt
    ( Function
        ( MkFishFunction
            (helperName frame NativeHelper)
            [FuncUnknownFlag "--no-scope-shadowing"]
            []
            (bodyNE (unexportedBindings bindings <> [invoke]))
        )
    )
  where
    invoke = nativePathInvocation frame [arg (listVar "argv")]

-- | Shadow source exports around a private runtime call. Linux rejects any exec
-- whose environment holds a string of 128 KiB or more, but a Bash builtin never
-- execs and so works with exports of any size.
unexportedBindings :: Set Identifier -> [FishStatement]
unexportedBindings bindings = [assignList [SetLocal, SetUnexport, SetUnpath] name (listVar name) | name <- S.toAscList (S.delete "PWD" bindings)]

-- | One source-output boundary preserves errno diagnostics and real SIGPIPE.
-- The status slot belongs to this helper, not to each scalar operand or call.
nativeWriterName :: Frame -> Text
nativeWriterName frame = helperName frame WriterHelper

nativeWriterDefinition :: Frame -> Set Identifier -> FishStatement
nativeWriterDefinition frame bindings =
  Stmt (Function (MkFishFunction (nativeWriterName frame) [FuncCaptureVariable (slot frame SlotNativePath)] [] (bodyNE (unexportedBindings bindings <> [producer, save, terminate, Stmt (ReturnScalar (slotValue frame SlotWriterStatus))]))))
  where
    producer = Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [literalArg "%s\\0", arg (listVar "argv")]) [PipeTo [] (nativeCall frame ThroughPath CliWriteBuiltin [])]))
    save = assign [SetLocal] (slot frame SlotWriterStatus) (scalarVar "status")
    terminate = ifStatements [testEquals (slotValue frame SlotWriterStatus) "141"] [nativeCall frame ThroughExec CliRaiseSignal [literalArg "13"]] []

nativeWriterInvocation :: Frame -> Maybe SourceRange -> Text -> [ExprOrRedirect] -> FishStatement
nativeWriterInvocation frame range name arguments =
  let origin = maybe "<input>" (srcFile . rangeStart) range
      line = maybe "1" (show . srcLine . rangeStart) range
   in callFunction (helperCommand frame WriterHelper) (map literalArg [origin, line, name] <> arguments)

-- | Checks run inside the owned source body, or before standalone body effects.
-- A captured capability is checked again on a deferred exported invocation.
nativeRuntimeSetup :: TranslateConfig -> Frame -> Set NativeOperation -> [FishStatement]
nativeRuntimeSetup cfg frame requiredOperations
  | S.null operations = []
  | otherwise =
      [ assign [SetLocal] "fish_read_limit" (ExprLiteral "0"),
        assign [SetLocal] path pathValue,
        ifStatements [testNonempty pathValue] [] [assign [] path selected],
        assignList [SetLocal] path resolvedPath,
        assignList [SetLocal] (slot frame SlotNativeDescription) (ExprCommandSubst (describe :| [])),
        ifStatements [testEquals (scalarVar "status") "0"] [] failure,
        ifStatements [testEquals (description 1) "monk-runtime 2 bash53-i64"] [] failure,
        ifStatements [builtin "contains" [literalArg "--", arg (description 3), literalArg "target x86_64-linux", literalArg "target aarch64-linux", literalArg "target aarch64-darwin"]] [] failure,
        assignList [SetLocal] (slot frame SlotNativeCapabilities) (ExprCommandSubst (builtin "string" [literalArg "split", literalArg " ", literalArg "--", arg (description 2)] :| []))
      ]
        <> [ifStatements [builtin "contains" [literalArg "--", literalArg (nativeOperationName operation), arg (listVar (slot frame SlotNativeCapabilities))]] [] failure | operation <- S.toAscList operations]
        <> [ifStatements [nativeCall frame ThroughPath CliPipePaths [RedirectVal (FileRedirect 1 OverwriteFile (ExprLiteral "/dev/null")), RedirectVal (FileRedirect 2 OverwriteFile (ExprLiteral "/dev/null"))]] [] failure | S.member NativePipePaths operations]
  where
    operations = S.delete NativeLaunch requiredOperations
    path = slot frame SlotNativePath
    pathValue = slotValue frame SlotNativePath
    description = slotElement frame SlotNativeDescription
    resolvedPath = ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] (builtin "path" [literalArg "resolve", literalArg "--null-out", literalArg "--", arg pathValue]) [PipeTo [] (builtin "string" [literalArg "split0"])])) :| [])
    selected = case translationRuntime cfg of
      RuntimeOnPath -> quotedCapture (Stmt (CommandSearch "monk-runtime"))
      RuntimePath runtimePath -> ExprLiteral (toText runtimePath)
      RuntimeGeneration relative -> ExprStringConcat (entryDirectory frame) (ExprLiteral ("/" <> toText relative))
    describe = nativePathInvocation frame [literalArg "--describe", RedirectVal (FileRedirect 0 InputFile (ExprLiteral "/dev/null")), RedirectVal (FileRedirect 2 OverwriteFile (ExprLiteral "/dev/null"))]
    failure =
      [ builtin "printf" [literalArg "%s\n", literalArg "monk.runtime: missing or incompatible native runtime", RedirectVal (DuplicateRedirect 1 WriteTo 2)],
        if entryMode cfg == Sourceable then Stmt (ReturnScalar (ExprLiteral "125")) else builtin "exit" [literalArg "125"]
      ]

-- | A launcher wrapper retains the original entry's immutable artifact base.
-- Nested source members use their own filename, not the outer launch path.
-- The trailing slash-dot keeps directory newlines inside a quoted capture.
entryDirectory :: Frame -> FishExpr TStr
entryDirectory frame = ExprQuotedCommandSubst (filename :| [original, directory, result])
  where
    fileName = slotValue frame SlotEntryFilename
    filename = assign [SetLocal] (slot frame SlotEntryFilename) (quotedCapture (builtin "status" [literalArg "current-filename"]))
    original = ifStatements [builtin "test" [arg fileName, literalArg "=", arg (scalarVar launchWrapper), literalArg "-a", literalArg "-n", arg (scalarVar launchOriginal)]] [assign [] (slot frame SlotEntryFilename) (scalarVar launchOriginal)] []
    directory = assignList [SetLocal] (slot frame SlotEntryDirectory) (ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] (builtin "path" [literalArg "dirname", literalArg "--null-out", literalArg "--", arg fileName]) [PipeTo [] (builtin "string" [literalArg "split0"])])) :| []))
    result = builtin "printf" [literalArg "%s/.", arg (slotValue frame SlotEntryDirectory)]
