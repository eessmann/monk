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
import Language.Fish.Translator.Identifier (compilerCommandName)
import Language.Fish.Translator.Session.Request qualified as Request
import Monk.Runtime.Abi2 (CliOpcode (CliDescriptorState, CliSessionClient, CliSessionPrepare, CliSessionRun))

requestHelperName :: Frame -> Text
requestHelperName frame = helperName frame SessionRequestHelper

request :: Frame -> Request.Request operation -> FishStatement
request frame operation = Stmt (Command (helperCommand frame SessionRequestHelper) (map argumentExpression (toList (Request.requestArguments operation))))

endpointPath :: Frame -> FishExpr TStr
endpointPath frame = slotElement frame SlotSessionEndpoint 1

endpointLease :: Frame -> FishExpr TStr
endpointLease frame = slotElement frame SlotSessionEndpoint 2

requestDefinition :: Frame -> FishStatement
requestDefinition frame =
  Stmt (Function (MkFishFunction (requestHelperName frame) [FuncUnknownFlag "--no-scope-shadowing"] [] (nonempty body)))
  where
    mask = slotValue frame SlotSessionMask
    packet = slot frame SlotSessionPacket
    packetMember = slotElement frame SlotSessionPacket
    probe = nativeCall frame ThroughHelper CliDescriptorState []
    input = builtin "printf" [literal "%s\\0", ExprVal (member "argv" 1), ExprVal mask, ExprVal (ExprVariable (VarIndex "argv" (IndexRange (Just (ExprNumLiteral 2)) Nothing)))]
    client = nativeCall frame ThroughPath CliSessionClient [literal "--reply"]
    pipeline = Stmt (Pipeline (MkFishJobPipeline False [] input [PipeTo [] client]))
    arm bits = MkCaseItem (ExprLiteral (show bits) :| []) (Stmt (Begin (pipeline :| [choose (builtin "test" [ExprVal (member "pipestatus" (-1)), literal "=", literal "0"]) [] failure]) [DuplicateRedirect (fromIntegral (fd + 3)) (if fd == 0 then ReadFrom else WriteTo) (fromIntegral fd) | fd <- [0 .. 2], testBit bits fd]) :| [])
    capture = ExprCommandSubst (builtin "string" [literal "split0", RedirectVal (FileRedirect 0 InputFile (variable "MONK_SESSION_REPLY"))] :| [])
    body =
      [ probe,
        set [SetLocal] (slot frame SlotSessionMask) (variable "status"),
        Stmt (Switch mask (arm (0 :: Int) :| map arm [1 .. 7]) []),
        set [SetLocal] "fish_read_limit" (ExprLiteral "0"),
        Stmt (Decorated DecBuiltin (Set [SetLocal] packet capture)),
        choose (builtin "test" [ExprVal (ExprQuotedCommandSubst (builtin "count" [ExprVal (ExprVariable (VarAll packet))] :| [])), literal "-ge", literal "2"]) [] failure,
        choose
          (builtin "test" [ExprVal (member "argv" 1), literal "=", literal "read"])
          [Stmt (Decorated DecBuiltin (Set [SetGlobal] (slot frame SlotSessionFields) (ExprVariable (VarIndex packet (IndexRange (Just (ExprNumLiteral 3)) Nothing)))))]
          [ choose
              (builtin "test" [ExprVal (member "argv" 1), literal "=", literal "substitution"])
              [ choose (builtin "test" [ExprVal (ExprQuotedCommandSubst (builtin "count" [ExprVal (ExprVariable (VarAll packet))] :| [])), literal "=", literal "5"]) [] failure,
                Stmt (Decorated DecBuiltin (Set [SetGlobal] (slot frame SlotSessionEndpoint) (ExprVariable (VarIndex packet (IndexRange (Just (ExprNumLiteral 4)) Nothing)))))
              ]
              [choose (builtin "test" [ExprVal (ExprQuotedCommandSubst (builtin "count" [ExprVal (ExprVariable (VarAll packet))] :| [])), literal "=", literal "3"]) [] failure]
          ],
        choose (builtin "test" [ExprVal (packetMember 1), literal "=", literal "ok"]) [] failure,
        choose (builtin "contains" [literal "--", ExprVal (member "argv" 1), literal "spawn", literal "substitution"]) [set [SetGlobal] (slot frame SlotLastPid) (packetMember 3)] [],
        Stmt (ReturnScalar (packetMember 2))
      ]

-- | The launcher transfers compiled Fish bytes, then becomes the native owner.
-- The first evaluator argument pins the already validated executable capability.
launchSession :: Frame -> [FishStatement] -> [FishStatement]
launchSession frame body =
  [ set [SetLocal] "fish_read_limit" (ExprLiteral "0"),
    Stmt (Decorated DecBuiltin (Set [SetLocal] capsule captured)),
    choose (builtin "test" [ExprVal (ExprQuotedCommandSubst (builtin "count" [ExprVal (ExprVariable (VarAll capsule))] :| [])), literal "=", literal "4"]) [] failure,
    choose (builtin "test" [ExprVal (capsuleMember 1), literal "=", literal "ok"]) [] failure,
    nativeCall frame ThroughExec CliSessionRun ([literal "--capsule"] <> [ExprVal (capsuleMember 3), ExprVal (capsuleMember 4), ExprVal (slotValue frame SlotNativePath), ExprVal (ExprVariable (VarAll "argv"))])
  ]
  where
    capsule = slot frame SlotSessionCapsule
    capsuleMember = slotElement frame SlotSessionCapsule
    evaluator = MkScript ([set [SetGlobal] (slot frame SlotNativePath) (member "argv" 1), Stmt (Decorated DecBuiltin (Set [] "argv" (ExprVariable (VarIndex "argv" (IndexRange (Just (ExprNumLiteral 2)) Nothing)))))] <> body)
    writer = builtin "printf" [literal "%s\\0", ExprVal (ExprEmbeddedScript evaluator)]
    prepare = nativeCall frame ThroughPath CliSessionPrepare []
    captured = ExprCommandSubst (Stmt (Pipeline (MkFishJobPipeline False [] writer [PipeTo [] prepare, PipeTo [] (builtin "string" [literal "split0"])])) :| [])

failure :: [FishStatement]
failure = [builtin "printf" [literal "%s\n", literal "monk.runtime: session control failed", RedirectVal (DuplicateRedirect 1 WriteTo 2)], builtin "exit" [literal "125"]]

literal :: Text -> ExprOrRedirect
literal = ExprVal . ExprLiteral

variable :: Identifier -> FishExpr TStr
variable = ExprQuotedVariable . VarScalar

member :: Identifier -> Int -> FishExpr TStr
member name index = ExprQuotedVariable (VarIndex name (IndexSingle (ExprNumLiteral index)))

builtin :: Text -> [ExprOrRedirect] -> FishStatement
builtin name = Stmt . Decorated DecBuiltin . Command (compilerCommandName name)

set :: [SetFlag] -> Identifier -> FishExpr TStr -> FishStatement
set flags name value = Stmt (Decorated DecBuiltin (Set flags name (ExprListLiteral [value])))

nonempty :: [FishStatement] -> NonEmpty FishStatement
nonempty = fromMaybe (builtin "true" [] :| []) . nonEmpty

choose :: FishStatement -> [FishStatement] -> [FishStatement] -> FishStatement
choose predicate yes no = Stmt (If (MkFishJobList (MkFishJobConjunction Nothing (MkFishJobPipeline False [] predicate []) [] :| [])) (nonempty yes) no [])
