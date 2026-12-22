{-# LANGUAGE DataKinds #-}

-- | Compiled standalone callbacks. The evaluator retains live bindings and
-- status ownership; no handler source is interpreted at runtime.
module Language.Fish.Translator.Traps
  ( definitions,
    initialize,
    functionEntry,
    install,
    exitWithStatus,
    exitWithStatusAt,
    errorHook,
  )
where

import Language.Bash.Plan qualified as P
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Frame
import Language.Fish.Translator.Identifier (compilerCommandName)
import Language.Fish.Translator.Session qualified as Session
import Language.Fish.Translator.Session.Request qualified as Request

initialize :: Frame -> [FishStatement]
initialize frame = [set [SetGlobal] (slot frame role) (ExprLiteral value) | (role, value) <- [(SlotTrapExit, ""), (SlotTrapErr, ""), (SlotTrapExitActive, "0"), (SlotTrapErrActive, "0"), (SlotTrapErrEnabled, "1"), (SlotPendingSignal, "0")]]

functionEntry :: Frame -> [FishStatement]
functionEntry frame = [set [SetLocal] (slot frame SlotTrapErrSaved) (slotValue frame SlotTrapErr), set [SetLocal] (slot frame SlotTrapErrEnabled) (ExprLiteral "0")]

install :: Frame -> P.TrapKind -> Maybe Text -> [FishStatement]
install frame kind handler = case (kind, handler) of
  (P.ExitTrap, _) -> [set [SetGlobal] (slot frame SlotTrapExit) (ExprLiteral (fromMaybe "" handler))]
  (P.ErrTrap, Just name) -> [set [SetGlobal] (slot frame SlotTrapErr) (ExprLiteral name), set [] (slot frame SlotTrapErrEnabled) (ExprLiteral "1")]
  (P.ErrTrap, Nothing) ->
    [ choose
        (builtin "set" [literal "--query", literal (slotName frame SlotTrapErrSaved)])
        [set [SetGlobal] (slot frame SlotTrapErr) (slotValue frame SlotTrapErrSaved)]
        [set [SetGlobal] (slot frame SlotTrapErr) (ExprLiteral "")],
      set [] (slot frame SlotTrapErrEnabled) (ExprLiteral "0")
    ]

exitWithStatus :: Frame -> FishExpr TStr -> FishStatement
exitWithStatus frame = exitWithStatusAt frame (slotValue frame SlotSourceOrigin)

exitWithStatusAt :: Frame -> FishExpr TStr -> FishExpr TStr -> FishStatement
exitWithStatusAt frame origin status = Stmt (Command (helperCommand frame TrapExitHelper) [ExprVal status, ExprVal origin, ExprVal (ExprVariable (VarAll "argv"))])

errorHook :: Frame -> [ExprOrRedirect] -> FishStatement
errorHook frame location = Stmt (Command (helperCommand frame TrapErrHelper) (location <> [ExprVal (ExprVariable (VarAll "argv"))]))

definitions :: Frame -> [FishStatement]
definitions frame = [function TrapExitHelper exitBody, function TrapErrHelper errorBody]
  where
    value = slotValue frame
    sourceStatus = slot frame SlotStatus
    invoke role = Stmt (CommandExpr (variableExecutable (slot frame role)) [ExprVal (ExprVariable (VarAll "argv"))])
    function helper body = Stmt (Function (MkFishFunction (helperName frame helper) [FuncUnknownFlag "--no-scope-shadowing"] [] (nonempty body)))
    equal role expected = builtin "test" [ExprVal (value role), literal "=", literal expected]
    present role = builtin "test" [literal "-n", ExprVal (value role)]
    exitBody =
      [ set [SetLocal] (slot frame SlotTrapExitStatus) (ExprQuotedVariable (VarIndex "argv" (IndexSingle (ExprNumLiteral 1)))),
        set [SetLocal] (slot frame SlotCallbackOrigin) (ExprQuotedVariable (VarIndex "argv" (IndexSingle (ExprNumLiteral 2)))),
        set [SetLocal] (slot frame SlotCallbackLine) (ExprLiteral "1"),
        Stmt (Decorated DecBuiltin (Set [] "argv" (ExprVariable (VarIndex "argv" (IndexRange (Just (ExprNumLiteral 3)) Nothing))))),
        choose
          (equal SlotTrapExitActive "0")
          [ choose
              (present SlotTrapExit)
              [set [SetGlobal] (slot frame SlotTrapExitActive) (ExprLiteral "1"), set [] sourceStatus (value SlotTrapExitStatus), invoke SlotTrapExit]
              []
          ]
          [],
        choose (equal SlotPendingSignal "0") [] [Session.request frame Request.FinishBrokenPipe],
        builtin "exit" [ExprVal (value SlotTrapExitStatus)]
      ]
    errorBody =
      [ set [SetLocal] (slot frame SlotTrapErrStatus) (value SlotStatus),
        set [SetLocal] (slot frame SlotCallbackOrigin) (ExprQuotedVariable (VarIndex "argv" (IndexSingle (ExprNumLiteral 1)))),
        set [SetLocal] (slot frame SlotCallbackLine) (ExprQuotedVariable (VarIndex "argv" (IndexSingle (ExprNumLiteral 2)))),
        Stmt (Decorated DecBuiltin (Set [] "argv" (ExprVariable (VarIndex "argv" (IndexRange (Just (ExprNumLiteral 3)) Nothing))))),
        choose
          (equal SlotTrapErrEnabled "1")
          [ choose
              (equal SlotTrapErrActive "0")
              [ choose
                  (present SlotTrapErr)
                  [set [SetLocal] (slot frame SlotTrapErrActive) (ExprLiteral "1"), invoke SlotTrapErr, set [] sourceStatus (value SlotTrapErrStatus)]
                  []
              ]
              []
          ]
          [],
        Stmt (ReturnScalar (value SlotTrapErrStatus))
      ]

literal :: Text -> ExprOrRedirect
literal = ExprVal . ExprLiteral

builtin :: Text -> [ExprOrRedirect] -> FishStatement
builtin name = Stmt . Decorated DecBuiltin . Command (compilerCommandName name)

set :: [SetFlag] -> Identifier -> FishExpr TStr -> FishStatement
set flags name value = Stmt (Decorated DecBuiltin (Set flags name (ExprListLiteral [value])))

nonempty :: [FishStatement] -> NonEmpty FishStatement
nonempty = fromMaybe (builtin "true" [] :| []) . nonEmpty

choose :: FishStatement -> [FishStatement] -> [FishStatement] -> FishStatement
choose predicate yes no = Stmt (If (MkFishJobList (MkFishJobConjunction Nothing (MkFishJobPipeline False [] predicate []) [] :| [])) (nonempty yes) no [])
