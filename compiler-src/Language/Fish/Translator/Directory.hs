{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | Directory effects execute in the parent Fish process. Only actual cd
-- diagnostics and physical getcwd/stack display cross the native boundary.
module Language.Fish.Translator.Directory (directoryStatements, directorySetup) where

import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Directory
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Binding qualified as Binding
import Language.Fish.Translator.Frame
import Language.Fish.Translator.Identifier (compilerCommandName, compilerIdentifier)
import Language.Fish.Translator.Session qualified as Session
import Language.Fish.Translator.Session.Request qualified as Request
import Monk.Runtime.Abi2 (CliOpcode (..))
import Monk.Translation.Types

-- | Supervision, entry mode, the runtime frame (owning the status slot and the
-- native runtime), a unique temporary prefix, the source origin and line, and
-- the admitted operation.
directoryStatements :: Bool -> EntryMode -> Frame -> Identifier -> (Text, Text) -> DirectoryOperation -> [FishStatement]
directoryStatements supervised mode frame prefix (origin, line) operation = case operation of
  PrintDirectory False -> [emit Request.Pwd Request.StandardOutput (ExprStringConcat (scalar "PWD") (ExprLiteral "\n")), saveStatus]
  PrintDirectory True -> [relay Request.Pwd Request.StandardOutput (native CliDirectoryPhysical []), saveStatus]
  ChangeDirectory path -> change "cd" (ExprLiteral path) []
  ChangePreviousDirectory -> change "cd" (scalar "OLDPWD") [emit Request.Cd Request.StandardOutput (ExprStringConcat (scalar "PWD") (ExprLiteral "\n")), saveStatus]
  PushDirectory path -> change "pushd" (ExprLiteral path) [setList [SetGlobal] "dirstack" (ExprListConcat (ExprListLiteral [value previous]) (ExprVariable (VarAll "dirstack"))), displayStack Request.Pushd, saveStatus]
  PopDirectory ->
    [ choose
        (builtin "set" [lit "--query", lit "dirstack[1]"])
        (change "popd" (index "dirstack" 1) [setList [SetGlobal] "dirstack" (ExprVariable (VarIndex "dirstack" (IndexRange (Just (ExprNumLiteral 2)) Nothing))), displayStack Request.Popd, saveStatus])
        [emit Request.Popd Request.StandardError (ExprLiteral (origin <> ": line " <> line <> ": popd: directory stack empty\n")), saveStatus, choose (builtin "test" [val (slotValue frame SlotStatus), lit "=", lit "141"]) [] [setSlot [] status (ExprLiteral "1")]]
    ]
  where
    status = slot frame SlotStatus
    previous = prefix <> "previous"
    statuses = prefix <> "statuses"
    target = prefix <> "target"
    saveStatus = setSlot [] status (scalar "status")
    native opcode
      | opcode == CliSessionDirectoryDiagnostic = nativeCall frame ThroughPath opcode
      | otherwise = nativeCall frame ThroughHelper opcode
    displayStack name =
      relay name Request.StandardOutput $
        Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [lit "%s\\0", val (scalar "PWD"), val (scalar "HOME"), val (ExprVariable (VarAll "dirstack"))]) [PipeTo [] (native CliDirectoryStack [])]))
    emit name descriptor bytes
      | supervised = Session.request frame (Request.Run (Request.singleBody (Request.DirectoryStage (Request.Site (ExprLiteral origin) (ExprLiteral line)) name descriptor bytes)))
      | otherwise = builtin "printf" ([lit "%s", val bytes] <> [toError | descriptor == Request.StandardError])
    -- Finite physical-path/stack output preserves trailing newlines through
    -- NUL framing before the owner writes to the active descriptor table.
    -- Parent cd diagnostics use a separate external client to preserve cwd.
    relay name descriptor statement
      | not supervised = statement
      | otherwise =
          Stmt (Begin (definition :| [Stmt (Command (compilerCommandName helper) [])]) [])
      where
        helper = identifierText (prefix <> "deliver")
        packet = prefix <> "output"
        code = prefix <> "output_status"
        definition =
          Stmt
            ( Function
                ( MkFishFunction
                    helper
                    [FuncUnknownFlag "--no-scope-shadowing"]
                    []
                    ( set [SetLocal] "fish_read_limit" (ExprLiteral "0")
                        :| [ Stmt (Decorated DecBuiltin (Set [SetLocal] packet captured)),
                             choose (builtin "test" [val (element packet 2), lit "=", lit "0"]) [] [Stmt (ReturnScalar (element packet 2))],
                             choose
                               (builtin "test" [val (element packet 1), lit "!=", lit ""])
                               [emit name descriptor (element packet 1), Stmt (ReturnScalar (scalar "status"))]
                               [],
                             Stmt (ReturnScalar (ExprLiteral "0"))
                           ]
                    )
                )
            )
        producer = Stmt (Begin (statement :| [setSlot [SetLocal] code (scalar "status"), builtin "printf" [lit "\\0%s\\0", val (value code)]]) [])
        captured = ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] producer [PipeTo [] (builtin "string" [lit "split0"])])) :| [])
    pathBound = Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [lit "%s\\0", val (scalar "PWD"), val (value target)]) [PipeTo [] (native CliDirectoryPathBound [])]))
    boundFailure = [builtin "printf" [lit "%s\n", lit "monk: stable directory contract failed: resolved logical directory path exceeds the platform limit", toError], if mode == Sourceable then Stmt (ReturnScalar (ExprLiteral "125")) else builtin "exit" [lit "125"]]
    change command operand after =
      [ setSlot [SetLocal] previous (scalar "PWD"),
        setSlot [SetLocal] target operand,
        choose pathBound transition boundFailure
      ]
      where
        transition =
          [ Stmt
              ( Pipeline
                  ( MkFishJobPipeline
                      False
                      []
                      (Stmt (Begin (builtin "printf" [lit "%s\\0", lit origin, lit line, lit command, val (value target), toError] :| [builtin "cd" [lit "--", val (value target)]]) []))
                      [PipeErrorTo [] (native (if supervised then CliSessionDirectoryDiagnostic else CliDirectoryDiagnostic) [])]
                  )
              ),
            Stmt (Decorated DecBuiltin (Set [SetLocal] statuses (ExprVariable (VarAll "pipestatus")))),
            setSlot [] status (element statuses 1),
            choose (builtin "test" [val (element statuses 2), lit "=", lit "0"]) [] [setSlot [] status (element statuses 2)],
            choose
              (builtin "test" [val (slotValue frame SlotStatus), lit "=", lit "0"])
              (Binding.writeBinding (Binding.bindingRuntime (framePrefix frame) "OLDPWD") P.Global (value previous) <> after)
              []
          ]

-- | Observable preconditions are checked before effects. Ancestry stability is
-- the declared obligation, including external commands and imported functions.
directorySetup :: TranslateConfig -> Frame -> [FishStatement]
directorySetup cfg frame
  | not (stableDirectoryEnabled cfg) = []
  | otherwise =
      [ require (builtin "test" [val (capture (builtin "count" [val (ExprVariable (VarAll "CDPATH"))])), lit "-le", lit "1"]) "CDPATH must be absent or one empty scalar",
        require (builtin "test" [val (capture (builtin "string" [lit "join", lit "", lit "--", val (ExprVariable (VarAll "CDPATH"))])), lit "=", lit ""]) "CDPATH must be empty",
        require (builtin "set" [lit "--query", lit "--global", lit "--export", lit "PWD"]) "PWD must be an exported global",
        require (builtin "test" [val (capture (builtin "count" [val (ExprVariable (VarAll "PWD"))])), lit "=", lit "1"]) "PWD must be scalar"
      ]
        <> concatMap ordinary ["PWD", "OLDPWD", "dirstack"]
        <> [ choose (builtin "set" [lit "--query", lit "OLDPWD"]) [require (builtin "test" [val (capture (builtin "count" [val (ExprVariable (VarAll "OLDPWD"))])), lit "=", lit "1"]) "OLDPWD must be scalar"] [],
             choose (builtin "set" [lit "--query", lit "--export", lit "dirstack"]) (failure "dirstack must be unexported") []
           ]
        <> [require (Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [lit "%s\\0", val (scalar "PWD"), val (ExprVariable (VarAll "dirstack"))]) [PipeTo [] (nativeCall frame ThroughHelper CliDirectoryValidate [])]))) "PWD or stack paths are not valid ordinary absolute directories"]
        <> [setList [SetGlobal, SetUnexport] "dirstack" (ExprListLiteral []) | entryMode cfg == Standalone]
        <> [choose initialOldpwd [] (Binding.eraseBinding oldpwdBinding <> Binding.declareExport oldpwdBinding P.Global Nothing) | entryMode cfg == Standalone]
  where
    oldpwdBinding = Binding.bindingRuntime (framePrefix frame) "OLDPWD"
    initialOldpwd = Stmt (Pipeline (MkFishJobPipeline False [] (builtin "printf" [lit "%s\\0", val (scalar "OLDPWD")]) [PipeTo [] (nativeCall frame ThroughHelper CliDirectoryInitialOldpwd [])]))
    failure message = [builtin "printf" [lit "%s\n", lit ("monk: stable directory contract failed: " <> message), toError], if entryMode cfg == Sourceable then Stmt (ReturnScalar (ExprLiteral "125")) else builtin "exit" [lit "125"]]
    require predicate message = choose predicate [] (failure message)
    ordinary name = [choose (builtin "set" (map lit ["--query", flag, name])) (failure ("unsupported " <> flag <> " binding " <> name)) [] | flag <- ["--universal", "--path", "--local"]]

val :: (Typeable t) => FishExpr t -> ExprOrRedirect
val = ExprVal

lit :: Text -> ExprOrRedirect
lit = val . ExprLiteral

scalar :: Text -> FishExpr TStr
scalar = ExprQuotedVariable . VarScalar . compilerIdentifier

index :: Text -> Int -> FishExpr TStr
index name n = ExprQuotedVariable (VarIndex (compilerIdentifier name) (IndexSingle (ExprNumLiteral n)))

value :: Identifier -> FishExpr TStr
value = ExprQuotedVariable . VarScalar

element :: Identifier -> Int -> FishExpr TStr
element name n = ExprQuotedVariable (VarIndex name (IndexSingle (ExprNumLiteral n)))

setSlot :: [SetFlag] -> Identifier -> FishExpr TStr -> FishStatement
setSlot flags name item = Stmt (Decorated DecBuiltin (Set flags name (ExprListLiteral [item])))

builtin :: Text -> [ExprOrRedirect] -> FishStatement
builtin name = Stmt . Decorated DecBuiltin . Command (compilerCommandName name)

set :: [SetFlag] -> Text -> FishExpr TStr -> FishStatement
set flags name item = setList flags name (ExprListLiteral [item])

setList :: [SetFlag] -> Text -> FishExpr (TList TStr) -> FishStatement
setList flags name = Stmt . Decorated DecBuiltin . Set flags (compilerIdentifier name)

toError :: ExprOrRedirect
toError = RedirectVal (DuplicateRedirect 1 WriteTo 2)

capture :: FishStatement -> FishExpr TStr
capture statement = ExprQuotedCommandSubst (statement :| [])

choose :: FishStatement -> [FishStatement] -> [FishStatement] -> FishStatement
choose predicate yes no = Stmt (If (MkFishJobList (MkFishJobConjunction Nothing (MkFishJobPipeline False [] predicate []) [] :| [])) (fromMaybe (builtin "true" [] :| []) (nonEmpty yes)) no [])
