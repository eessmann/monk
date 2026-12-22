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
import Language.Fish.Translator.Session qualified as Session
import Language.Fish.Translator.Session.Request qualified as Request
import Language.Fish.Translator.Statement

initialize :: Frame -> [FishStatement]
initialize frame = [assign [SetGlobal] (slot frame role) (ExprLiteral value) | (role, value) <- [(SlotTrapExit, ""), (SlotTrapErr, ""), (SlotTrapExitActive, "0"), (SlotTrapErrActive, "0"), (SlotTrapErrEnabled, "1"), (SlotPendingSignal, "0")]]

functionEntry :: Frame -> [FishStatement]
functionEntry frame = [assign [SetLocal] (slot frame SlotTrapErrSaved) (slotValue frame SlotTrapErr), assign [SetLocal] (slot frame SlotTrapErrEnabled) (ExprLiteral "0")]

install :: Frame -> P.TrapKind -> Maybe Text -> [FishStatement]
install frame kind handler = case (kind, handler) of
  (P.ExitTrap, _) -> [assign [SetGlobal] (slot frame SlotTrapExit) (ExprLiteral (fromMaybe "" handler))]
  (P.ErrTrap, Just name) -> [assign [SetGlobal] (slot frame SlotTrapErr) (ExprLiteral name), assign [] (slot frame SlotTrapErrEnabled) (ExprLiteral "1")]
  (P.ErrTrap, Nothing) ->
    [ ifStatements
        [queryVariable [] (slot frame SlotTrapErrSaved)]
        [assign [SetGlobal] (slot frame SlotTrapErr) (slotValue frame SlotTrapErrSaved)]
        [assign [SetGlobal] (slot frame SlotTrapErr) (ExprLiteral "")],
      assign [] (slot frame SlotTrapErrEnabled) (ExprLiteral "0")
    ]

exitWithStatus :: Frame -> FishExpr TStr -> FishStatement
exitWithStatus frame = exitWithStatusAt frame (slotValue frame SlotSourceOrigin)

exitWithStatusAt :: Frame -> FishExpr TStr -> FishExpr TStr -> FishStatement
exitWithStatusAt frame origin status = callFunction (helperCommand frame TrapExitHelper) [arg status, arg origin, arg (listVar "argv")]

errorHook :: Frame -> [ExprOrRedirect] -> FishStatement
errorHook frame location = callFunction (helperCommand frame TrapErrHelper) (location <> [arg (listVar "argv")])

definitions :: Frame -> [FishStatement]
definitions frame = [function TrapExitHelper exitBody, function TrapErrHelper errorBody]
  where
    value = slotValue frame
    sourceStatus = slot frame SlotStatus
    invoke role = Stmt (CommandExpr (variableExecutable (slot frame role)) [arg (listVar "argv")])
    function helper body = Stmt (Function (MkFishFunction (helperName frame helper) [FuncUnknownFlag "--no-scope-shadowing"] [] (bodyNE body)))
    equal role = testEquals (value role)
    present role = builtin "test" [literalArg "-n", arg (value role)]
    exitBody =
      [ assign [SetLocal] (slot frame SlotTrapExitStatus) (elementVar "argv" 1),
        assign [SetLocal] (slot frame SlotCallbackOrigin) (elementVar "argv" 2),
        assign [SetLocal] (slot frame SlotCallbackLine) (ExprLiteral "1"),
        assignList [] "argv" (elementsFrom "argv" 3),
        ifStatements
          [equal SlotTrapExitActive "0"]
          [ ifStatements
              [present SlotTrapExit]
              [assign [SetGlobal] (slot frame SlotTrapExitActive) (ExprLiteral "1"), assign [] sourceStatus (value SlotTrapExitStatus), invoke SlotTrapExit]
              []
          ]
          [],
        ifStatements [equal SlotPendingSignal "0"] [] [Session.request frame Request.FinishBrokenPipe],
        builtin "exit" [arg (value SlotTrapExitStatus)]
      ]
    errorBody =
      [ assign [SetLocal] (slot frame SlotTrapErrStatus) (value SlotStatus),
        assign [SetLocal] (slot frame SlotCallbackOrigin) (elementVar "argv" 1),
        assign [SetLocal] (slot frame SlotCallbackLine) (elementVar "argv" 2),
        assignList [] "argv" (elementsFrom "argv" 3),
        ifStatements
          [equal SlotTrapErrEnabled "1"]
          [ ifStatements
              [equal SlotTrapErrActive "0"]
              [ ifStatements
                  [present SlotTrapErr]
                  [assign [SetLocal] (slot frame SlotTrapErrActive) (ExprLiteral "1"), invoke SlotTrapErr, assign [] sourceStatus (value SlotTrapErrStatus)]
                  []
              ]
              []
          ]
          [],
        Stmt (ReturnScalar (value SlotTrapErrStatus))
      ]
