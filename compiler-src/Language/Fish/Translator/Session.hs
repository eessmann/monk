{-# LANGUAGE DataKinds #-}

-- | Structural control requests to the native session owner. User descriptors
-- are copied before the metadata pipe; replies use a private per-evaluator file.
module Language.Fish.Translator.Session
  ( requestHelperName,
    requestDefinition,
    request,
    endpointPath,
    endpointLease,
    launchSession,
  )
where

import Data.Bits (testBit)
import Language.Fish.DSL.Argument (argumentExpression)
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Frame
import Language.Fish.Translator.Session.Request qualified as Request
import Language.Fish.Translator.Statement
import Monk.Runtime.Abi2 (CliOpcode (CliDescriptorState, CliSessionClient, CliSessionPrepare, CliSessionRun))

requestHelperName :: Frame -> Text
requestHelperName frame = helperName frame SessionRequestHelper

request :: Frame -> Request.Request operation -> FishStatement
request frame operation = callFunction (helperCommand frame SessionRequestHelper) (map argumentExpression (toList (Request.requestArguments operation)))

endpointPath :: Frame -> FishExpr TStr
endpointPath frame = slotElement frame SlotSessionEndpoint 1

endpointLease :: Frame -> FishExpr TStr
endpointLease frame = slotElement frame SlotSessionEndpoint 2

requestDefinition :: Frame -> FishStatement
requestDefinition frame =
  Stmt (Function (MkFishFunction (requestHelperName frame) [FuncUnknownFlag "--no-scope-shadowing"] [] (bodyNE body)))
  where
    mask = slotValue frame SlotSessionMask
    packet = slot frame SlotSessionPacket
    packetMember = slotElement frame SlotSessionPacket
    probe = nativeCall frame ThroughHelper CliDescriptorState []
    input = builtin "printf" [literalArg "%s\\0", arg (elementVar "argv" 1), arg mask, arg (elementsFrom "argv" 2)]
    client = nativeCall frame ThroughPath CliSessionClient [literalArg "--reply"]
    pipeline = Stmt (Pipeline (MkFishJobPipeline False [] input [PipeTo [] client]))
    arm bits = MkCaseItem (ExprLiteral (show bits) :| []) (Stmt (Begin (pipeline :| [ifStatements [testEquals (elementVar "pipestatus" (-1)) "0"] [] failure]) [DuplicateRedirect (fromIntegral (fd + 3)) (if fd == 0 then ReadFrom else WriteTo) (fromIntegral fd) | fd <- [0 .. 2], testBit bits fd]) :| [])
    capture = ExprCommandSubst (builtin "string" [literalArg "split0", RedirectVal (FileRedirect 0 InputFile (scalarVar "MONK_SESSION_REPLY"))] :| [])
    body =
      [ probe,
        assign [SetLocal] (slot frame SlotSessionMask) (scalarVar "status"),
        Stmt (Switch mask (arm (0 :: Int) :| map arm [1 .. 7]) []),
        assign [SetLocal] "fish_read_limit" (ExprLiteral "0"),
        assignList [SetLocal] packet capture,
        ifStatements [builtin "test" [arg (countOf packet), literalArg "-ge", literalArg "2"]] [] failure,
        ifStatements
          [testEquals (elementVar "argv" 1) "read"]
          [assignList [SetGlobal] (slot frame SlotSessionFields) (elementsFrom packet 3)]
          [ ifStatements
              [testEquals (elementVar "argv" 1) "substitution"]
              [ ifStatements [testEquals (countOf packet) "5"] [] failure,
                assignList [SetGlobal] (slot frame SlotSessionEndpoint) (elementsFrom packet 4)
              ]
              [ifStatements [testEquals (countOf packet) "3"] [] failure]
          ],
        ifStatements [testEquals (packetMember 1) "ok"] [] failure,
        ifStatements [builtin "contains" [literalArg "--", arg (elementVar "argv" 1), literalArg "spawn", literalArg "substitution"]] [assign [SetGlobal] (slot frame SlotLastPid) (packetMember 3)] [],
        Stmt (ReturnScalar (packetMember 2))
      ]

-- | The launcher transfers compiled Fish bytes, then becomes the native owner.
-- The first evaluator argument pins the already validated executable capability.
launchSession :: Frame -> [FishStatement] -> [FishStatement]
launchSession frame body =
  [ assign [SetLocal] "fish_read_limit" (ExprLiteral "0"),
    assignList [SetLocal] capsule captured,
    ifStatements [testEquals (countOf capsule) "4"] [] failure,
    ifStatements [testEquals (capsuleMember 1) "ok"] [] failure,
    nativeCall frame ThroughExec CliSessionRun ([literalArg "--capsule"] <> [arg (capsuleMember 3), arg (capsuleMember 4), arg (slotValue frame SlotNativePath), arg (listVar "argv")])
  ]
  where
    capsule = slot frame SlotSessionCapsule
    capsuleMember = slotElement frame SlotSessionCapsule
    evaluator = MkScript ([assign [SetGlobal] (slot frame SlotNativePath) (elementVar "argv" 1), assignList [] "argv" (elementsFrom "argv" 2)] <> body)
    writer = builtin "printf" [literalArg "%s\\0", arg (ExprEmbeddedScript evaluator)]
    prepare = nativeCall frame ThroughPath CliSessionPrepare []
    captured = ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] writer [PipeTo [] prepare, PipeTo [] (builtin "string" [literalArg "split0"])])) :| [])

failure :: [FishStatement]
failure = [builtin "printf" [literalArg "%s\n", literalArg "monk.runtime: session control failed", RedirectVal (DuplicateRedirect 1 WriteTo 2)], builtin "exit" [literalArg "125"]]
