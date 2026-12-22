{-# LANGUAGE DataKinds #-}

-- | Structural entry guards for standalone and sourceable artifacts.
module Language.Fish.Translator.Boundary
  ( sourceableEntry,
    helperNames,
    boundaryFailure,
    guardFailure,
    guardWhen,
    guardUnless,
    privateGuardsWithCaptured,
    standaloneGuards,
    standaloneFailure,
    standaloneBindingGuards,
    sessionEnvironmentGuards,
    standaloneArrayGuards,
    callerGuards,
  )
where

import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Fish.DSL.Executable (OwnedName, ownedCommand, ownedIdentifier)
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Directory qualified as Directory
import Language.Fish.Translator.Frame
import Language.Fish.Translator.NativeRuntime qualified as NativeRuntime
import Language.Fish.Translator.Statement
import Monk.Translation.Types
import Prelude hiding (first)

-- | The wrapper is the entry helper for a sourced artifact, or a fresh
-- function-entry name for a sourceable function body. The bindings cover every
-- caller contract variable.
sourceableEntry :: TranslateConfig -> S.Set Identifier -> S.Set NativeOperation -> Frame -> Text -> FishExpr TStr -> OwnedName -> [Text] -> [FishStatement] -> [FishStatement] -> [FishStatement]
sourceableEntry cfg bindings nativeOperations frame identityTag incomingValue wrapper moduleFunctions helpers body =
  [assign [SetLocal] (slot frame SlotIncoming) incomingValue]
    <> privateGuardsWithCaptured guardFailure captured frame (slotName frame SlotIncoming) markerGuards
  where
    markerGuards = foldr (\name next -> guardWhen (queryVariable [] name) ("reserved launcher metadata " <> identifierText name) next) (callerGuards bindings (callerContract cfg) execution) ["MONK_LAUNCH_ORIGINAL", "MONK_LAUNCH_WRAPPER"]
    captured = [slotName frame SlotNativePath | wrapper /= helperFunction frame EntryHelper && not (S.null nativeOperations)]
    wrapperName = identifierText (ownedIdentifier wrapper)
    finish = helperName frame FinishHelper
    execution =
      [ Stmt (Function (MkFishFunction wrapperName [FuncUnknownFlag "--no-scope-shadowing"] [] (bodyNE bodyExecution))),
        callFunction (ownedCommand wrapper) [arg (listVar "argv")],
        assign [SetLocal] (slot frame SlotResult) (scalarVar "status"),
        builtin "functions" (map (arg . ExprLiteral) ("--erase" : wrapperName : (helperNames helpers <> moduleFunctions))),
        Stmt
          ( Function
              ( MkFishFunction
                  finish
                  []
                  []
                  ( builtin "functions" [literalArg "--erase", arg (ExprLiteral finish)]
                      :| [Stmt (ReturnScalar (elementVar "argv" 1))]
                  )
              )
          ),
        callFunction (helperCommand frame FinishHelper) [arg (slotValue frame SlotResult)]
      ]
    bodyExecution =
      NativeRuntime.nativeRuntimeSetup cfg frame nativeOperations
        <> [ assign [SetLocal] (slot frame SlotActive) (ExprLiteral identityTag),
             assign [SetLocal] (slot frame SlotStatus) (slotValue frame SlotIncoming),
             assign [SetLocal] (slot frame SlotErrexit) (ExprLiteral "0"),
             assign [SetLocal] (slot frame SlotPipefail) (ExprLiteral "0"),
             assign [SetLocal] (slot frame SlotSuppress) (ExprLiteral "0"),
             assign [SetLocal] (slot frame SlotIfs) (ExprLiteral " \t\n"),
             assign [SetLocal] (slot frame SlotSubstitutionExecuted) (ExprLiteral "0"),
             assign [SetLocal] (slot frame SlotSubstitutionStatus) (ExprLiteral "0")
           ]
        <> helpers
        <> (if S.member NativeDirectory nativeOperations then Directory.directorySetup cfg frame else [])
        <> body
        <> [Stmt (ReturnScalar (if null body then ExprLiteral "0" else slotValue frame SlotStatus))]

helperNames :: [FishStatement] -> [Text]
helperNames statements = [funcName function | Stmt (Function function) <- statements]

boundaryFailure :: Text -> [FishStatement]
boundaryFailure message =
  [ builtin "printf" [literalArg "%s\n", arg (ExprLiteral ("monk: caller contract failed: " <> message)), RedirectVal (DuplicateRedirect 1 WriteTo 2)],
    Stmt (ReturnScalar (ExprLiteral "125"))
  ]

-- A failing source guard reaches EOF with its status. Native `return` here
-- would escape a Fish function which happened to source this file.
guardFailure :: Text -> [FishStatement]
guardFailure message =
  take 1 (boundaryFailure message)
    <> [external "fish" [literalArg "--no-config", literalArg "-c", literalArg "exit 125"]]

guardWhen :: FishStatement -> Text -> [FishStatement] -> [FishStatement]
guardWhen predicate message next = [ifStatements [predicate] (guardFailure message) next]

guardUnless :: FishStatement -> Text -> [FishStatement] -> [FishStatement]
guardUnless predicate message next = [ifStatements [predicate] next (guardFailure message)]

privateGuardsWithCaptured :: (Text -> [FishStatement]) -> [Text] -> Frame -> Text -> [FishStatement] -> [FishStatement]
privateGuardsWithCaptured failure captured frame incoming next =
  foldr (\(predicate, message) continuation -> [ifStatements [predicate] (failure message) continuation]) next (privateGuardChecks captured frame incoming)

privateGuardChecks :: [Text] -> Frame -> Text -> [(FishStatement, Text)]
privateGuardChecks captured frame incoming =
  [ (namesMatch (builtin "functions" [literalArg "--all", literalArg "--names"]) [], "private function namespace is occupied"),
    ( namesMatch
        (builtin "set" [literalArg "--names"])
        [PipeTo [] (builtin "string" [literalArg "match", literalArg "--invert", literalArg "--regex", literalArg "--", arg (ExprLiteral ("^(" <> T.intercalate "|" excluded <> ")$"))]) | not (null excluded)],
      "private variable namespace is occupied"
    )
  ]
  where
    excluded = filter (not . T.null) (incoming : captured)
    namesMatch producer middle =
      Stmt
        ( Pipeline
            ( MkFishJobPipeline
                False
                []
                producer
                (middle <> [PipeTo [] (builtin "string" [literalArg "match", literalArg "--quiet", literalArg "--", arg (ExprLiteral (framePrefix frame <> "*"))])])
            )
        )

-- Standalone execution admits only represented environment scalars for
-- relevant source bindings. Unrelated interactive state is immaterial.
standaloneGuards :: Frame -> S.Set Identifier -> [FishStatement] -> [FishStatement]
standaloneGuards frame bindings next =
  [ifStatements [predicate] (standaloneFailure message) [] | (predicate, message) <- privateGuardChecks [] frame ""]
    <> standaloneBindingGuards bindings
    <> next

standaloneFailure :: Text -> [FishStatement]
standaloneFailure message =
  [ builtin "printf" [literalArg "%s\n", arg (ExprLiteral ("monk: runtime contract failed: " <> message)), RedirectVal (DuplicateRedirect 1 WriteTo 2)],
    builtin "exit" [literalArg "125"]
  ]

-- These checks can terminate their owned standalone process directly. Keeping
-- their continuation flat makes each boundary obligation visible only once.
standaloneBindingGuards :: S.Set Identifier -> [FishStatement]
standaloneBindingGuards bindings = concatMap bindingGuard (S.toAscList (S.delete "IFS" bindings))
  where
    rejectWhen predicate message = ifStatements [predicate] (standaloneFailure message) []
    require predicate message = ifStatements [predicate] [] (standaloneFailure message)
    bindingGuard name =
      [ rejectWhen (queryVariable ["--universal"] name) ("universal binding " <> identifierText name),
        rejectWhen (queryVariable ["--path"] name) ("path binding " <> identifierText name),
        ifStatements [queryVariable [] name] (shape name) []
      ]
    shape name =
      [ require (testEquals (countOf name) "1") ("non-scalar binding " <> identifierText name),
        rejectWhen (queryVariable ["--local"] name) ("local binding " <> identifierText name),
        require (queryVariable ["--export"] name) ("non-environment binding " <> identifierText name)
      ]

sessionEnvironmentGuards :: [FishStatement]
sessionEnvironmentGuards =
  [ ifStatements [queryVariable [] name] (standaloneFailure ("private session binding " <> identifierText name)) []
  | name <- ["MONK_SESSION_SOCKET", "MONK_SESSION_TOKEN", "MONK_SESSION_REPLY", "MONK_SESSION_FDS"]
  ]

-- Arrays are owned by the translated program. An ambient scalar with the same
-- name carries export attributes which are outside this initial contract.
standaloneArrayGuards :: S.Set Identifier -> [FishStatement]
standaloneArrayGuards = concatMap checkArray . S.toAscList
  where
    checkArray name = [ifStatements [queryVariable [] name] (standaloneFailure ("preexisting array binding " <> identifierText name)) []]

-- Each check has a bounded body and succeeds with status zero. The conjunction
-- stops at the first failed check, preserving its status, and owns one copy of
-- the admitted continuation. Nesting the continuation in optional-binding
-- branches would duplicate the entire remaining program for every binding.
guardSequence :: [[FishStatement]] -> [FishStatement] -> [FishStatement]
guardSequence [] next = next
guardSequence (first : rest) next =
  [ Stmt
      ( JobConj
          ( MkFishJobConjunction
              Nothing
              (jobOf (asCommand first))
              [JCAnd (jobOf (asCommand statements)) | statements <- rest <> [next]]
          )
      )
  ]

callerGuards :: S.Set Identifier -> CallerContract -> [FishStatement] -> [FishStatement]
callerGuards bindings contract =
  guardSequence
    ( [variableGuard name binding [builtin "true" []] | name <- S.toAscList bindings, Just binding <- [M.lookup (identifierText name) (callerVariables contract)]]
        <> [functionGuard imported [builtin "true" []] | imported <- M.elems (callerFunctions contract)]
    )
  where
    functionGuard imported =
      guardUnless
        (builtin "functions" [literalArg "--query", arg (ExprLiteral (functionTarget imported))])
        ("missing imported function " <> functionTarget imported)
    variableGuard name (ScalarBinding access scope exported) remaining =
      guardWhen (queryVariable ["--universal"] name) ("universal binding " <> identifierText name) $
        (if scope == GlobalBinding then guardWhen (queryVariable ["--local"] name) ("local shadow of global " <> identifierText name) else id)
          [ ifStatements
              [queryVariable scopeFlags name]
              shape
              (if access == OutputBinding && scope == GlobalBinding && exported == UnexportedBinding then remaining else guardFailure ("missing scalar " <> identifierText name))
          ]
      where
        scopeFlags = ["--global" | scope == GlobalBinding]
        shape =
          guardUnless (testEquals (countOf name) "1") ("non-scalar binding " <> identifierText name) $
            guardWhen (queryVariable (scopeFlags <> ["--path"]) name) ("path binding " <> identifierText name) $
              (if exported == ExportedBinding then guardUnless else guardWhen)
                (queryVariable (scopeFlags <> ["--export"]) name)
                ("export attribute mismatch for " <> identifierText name)
                remaining
