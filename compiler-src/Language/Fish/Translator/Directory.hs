{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | Directory effects execute in the parent Fish process. Only actual cd
-- diagnostics and physical getcwd/stack display cross the native boundary.
module Language.Fish.Translator.Directory (directoryStatements, directorySetup) where

import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Directory
import Language.Fish.DSL.Executable (OwnedName, extendOwned, ownedCommand, ownedIdentifier)
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Binding qualified as Binding
import Language.Fish.Translator.Frame
import Language.Fish.Translator.Session qualified as Session
import Language.Fish.Translator.Session.Request qualified as Request
import Language.Fish.Translator.Statement
import Monk.Runtime.Abi2 (CliOpcode (..))
import Monk.Translation.Types

-- | Supervision, entry mode, the runtime frame (owning the status slot and the
-- native runtime), a unique temporary prefix, the source origin and line, and
-- the admitted operation.
directoryStatements :: Bool -> EntryMode -> Frame -> OwnedName -> (Text, Text) -> DirectoryOperation -> [FishStatement]
directoryStatements supervised mode frame prefix (origin, line) operation = case operation of
  PrintDirectory False -> [emit Request.Pwd Request.StandardOutput (ExprStringConcat (scalarVar "PWD") (ExprLiteral "\n")), saveStatus]
  PrintDirectory True -> [relay Request.Pwd Request.StandardOutput (native CliDirectoryPhysical []), saveStatus]
  ChangeDirectory path -> change "cd" (ExprLiteral path) []
  ChangePreviousDirectory -> change "cd" (scalarVar "OLDPWD") [emit Request.Cd Request.StandardOutput (ExprStringConcat (scalarVar "PWD") (ExprLiteral "\n")), saveStatus]
  PushDirectory path -> change "pushd" (ExprLiteral path) [assignList [SetGlobal] "dirstack" (ExprListConcat (ExprListLiteral [scalarVar previous]) (listVar "dirstack")), displayStack Request.Pushd, saveStatus]
  PopDirectory ->
    [ ifStatements
        [queryElement [] "dirstack" 1]
        (change "popd" (elementVar "dirstack" 1) [assignList [SetGlobal] "dirstack" (elementsFrom "dirstack" 2), displayStack Request.Popd, saveStatus])
        [emit Request.Popd Request.StandardError (ExprLiteral (origin <> ": line " <> line <> ": popd: directory stack empty\n")), saveStatus, ifStatements [testEquals (slotValue frame SlotStatus) "141"] [] [assign [] status (ExprLiteral "1")]]
    ]
  where
    status = slot frame SlotStatus
    previous = temporary "previous"
    statuses = temporary "statuses"
    target = temporary "target"
    temporary = ownedIdentifier . extendOwned prefix
    saveStatus = assign [] status (scalarVar "status")
    native opcode
      | opcode == CliSessionDirectoryDiagnostic = nativeCall frame ThroughPath opcode
      | otherwise = nativeCall frame ThroughHelper opcode
    displayStack name =
      relay name Request.StandardOutput $
        Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [literalArg "%s\\0", arg (scalarVar "PWD"), arg (scalarVar "HOME"), arg (listVar "dirstack")]) [PipeTo [] (native CliDirectoryStack [])]))
    emit name descriptor bytes
      | supervised = Session.request frame (Request.Run (Request.singleBody (Request.DirectoryStage (Request.Site (ExprLiteral origin) (ExprLiteral line)) name descriptor bytes)))
      | otherwise = builtin "printf" ([literalArg "%s", arg bytes] <> [toError | descriptor == Request.StandardError])
    -- Finite physical-path/stack output preserves trailing newlines through
    -- NUL framing before the owner writes to the active descriptor table.
    -- Parent cd diagnostics use a separate external client to preserve cwd.
    relay name descriptor statement
      | not supervised = statement
      | otherwise =
          Stmt (Begin (definition :| [callFunction (ownedCommand helper) []]) [])
      where
        helper = extendOwned prefix "deliver"
        packet = temporary "output"
        code = temporary "output_status"
        definition =
          Stmt
            ( Function
                ( MkFishFunction
                    (identifierText (ownedIdentifier helper))
                    [FuncUnknownFlag "--no-scope-shadowing"]
                    []
                    ( assign [SetLocal] "fish_read_limit" (ExprLiteral "0")
                        :| [ assignList [SetLocal] packet captured,
                             ifStatements [testEquals (elementVar packet 2) "0"] [] [Stmt (ReturnScalar (elementVar packet 2))],
                             ifStatements
                               [testDiffers (elementVar packet 1) ""]
                               [emit name descriptor (elementVar packet 1), Stmt (ReturnScalar (scalarVar "status"))]
                               [],
                             Stmt (ReturnScalar (ExprLiteral "0"))
                           ]
                    )
                )
            )
        producer = Stmt (Begin (statement :| [assign [SetLocal] code (scalarVar "status"), builtin "printf" [literalArg "\\0%s\\0", arg (scalarVar code)]]) [])
        captured = ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] producer [PipeTo [] (builtin "string" [literalArg "split0"])])) :| [])
    pathBound = Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [literalArg "%s\\0", arg (scalarVar "PWD"), arg (scalarVar target)]) [PipeTo [] (native CliDirectoryPathBound [])]))
    boundFailure = [builtin "printf" [literalArg "%s\n", literalArg "monk: stable directory contract failed: resolved logical directory path exceeds the platform limit", toError], if mode == Sourceable then Stmt (ReturnScalar (ExprLiteral "125")) else builtin "exit" [literalArg "125"]]
    change command operand after =
      [ assign [SetLocal] previous (scalarVar "PWD"),
        assign [SetLocal] target operand,
        ifStatements [pathBound] transition boundFailure
      ]
      where
        transition =
          [ Stmt
              ( Pipeline
                  ( MkFishJobPipeline
                      False
                      []
                      (Stmt (Begin (builtin "printf" [literalArg "%s\\0", literalArg origin, literalArg line, literalArg command, arg (scalarVar target), toError] :| [builtin "cd" [literalArg "--", arg (scalarVar target)]]) []))
                      [PipeErrorTo [] (native (if supervised then CliSessionDirectoryDiagnostic else CliDirectoryDiagnostic) [])]
                  )
              ),
            assignList [SetLocal] statuses (listVar "pipestatus"),
            assign [] status (elementVar statuses 1),
            ifStatements [testEquals (elementVar statuses 2) "0"] [] [assign [] status (elementVar statuses 2)],
            ifStatements
              [testEquals (slotValue frame SlotStatus) "0"]
              (Binding.writeBinding (Binding.bindingRuntime frame "OLDPWD") P.Global (scalarVar previous) <> after)
              []
          ]

-- | Observable preconditions are checked before effects. Ancestry stability is
-- the declared obligation, including external commands and imported functions.
directorySetup :: TranslateConfig -> Frame -> [FishStatement]
directorySetup cfg frame
  | not (stableDirectoryEnabled cfg) = []
  | otherwise =
      [ require (builtin "test" [arg (countOf "CDPATH"), literalArg "-le", literalArg "1"]) "CDPATH must be absent or one empty scalar",
        require (testEquals (quotedCapture (builtin "string" [literalArg "join", literalArg "", literalArg "--", arg (listVar "CDPATH")])) "") "CDPATH must be empty",
        require (queryVariable ["--global", "--export"] "PWD") "PWD must be an exported global",
        require (testEquals (countOf "PWD") "1") "PWD must be scalar"
      ]
        <> concatMap ordinary ["PWD", "OLDPWD", "dirstack"]
        <> [ ifStatements [queryVariable [] "OLDPWD"] [require (testEquals (countOf "OLDPWD") "1") "OLDPWD must be scalar"] [],
             ifStatements [queryVariable ["--export"] "dirstack"] (failure "dirstack must be unexported") []
           ]
        <> [require (Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [literalArg "%s\\0", arg (scalarVar "PWD"), arg (listVar "dirstack")]) [PipeTo [] (nativeCall frame ThroughHelper CliDirectoryValidate [])]))) "PWD or stack paths are not valid ordinary absolute directories"]
        <> [assignList [SetGlobal, SetUnexport] "dirstack" (ExprListLiteral []) | entryMode cfg == Standalone]
        <> [ifStatements [initialOldpwd] [] (Binding.eraseBinding oldpwdBinding <> Binding.declareExport oldpwdBinding P.Global Nothing) | entryMode cfg == Standalone]
  where
    oldpwdBinding = Binding.bindingRuntime frame "OLDPWD"
    initialOldpwd = Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [literalArg "%s\\0", arg (scalarVar "OLDPWD")]) [PipeTo [] (nativeCall frame ThroughHelper CliDirectoryInitialOldpwd [])]))
    failure message = [builtin "printf" [literalArg "%s\n", literalArg ("monk: stable directory contract failed: " <> message), toError], if entryMode cfg == Sourceable then Stmt (ReturnScalar (ExprLiteral "125")) else builtin "exit" [literalArg "125"]]
    require predicate message = ifStatements [predicate] [] (failure message)
    ordinary name = [ifStatements [queryVariable [flag] name] (failure ("unsupported " <> flag <> " binding " <> identifierText name)) [] | flag <- ["--universal", "--path", "--local"]]

toError :: ExprOrRedirect
toError = RedirectVal (DuplicateRedirect 1 WriteTo 2)
