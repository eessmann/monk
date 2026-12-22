{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | Invocation effects consume the ordered arguments built by Words, whose
-- recursion parameter they share.
module Language.Fish.Translator.Invocation (materializeInvokeWords, materializePrefixedInvoke) where

import Control.Monad.State.Strict (gets)
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Name (SourceName, callCommand, callNameText, sourceIdentifier)
import Language.Fish.DSL.Argument
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Context
import Language.Fish.Translator.Emission (Emission, emit, renderEmission)
import Language.Fish.Translator.Frame
import Language.Fish.Translator.HelperRegistry qualified as Helpers
import Language.Fish.Translator.Native qualified as Native
import Language.Fish.Translator.NativeRuntime qualified as NativeRuntime
import Language.Fish.Translator.Region qualified as Region
import Language.Fish.Translator.Session qualified as Session
import Language.Fish.Translator.Session.Request qualified as Request
import Language.Fish.Translator.Statement
import Language.Fish.Translator.Traps qualified as Traps
import Language.Fish.Translator.Words qualified as Words
import Monk.Translation.Types
import Prelude hiding (gets)

-- | An invocation with temporary bindings, which its argument words do not see.
materializePrefixedInvoke :: Words.ChildMaterializer scope -> Bool -> [(P.Storage, SourceName, P.Scalar)] -> P.CallTarget -> [P.Word] -> Materialize scope (Emission [FishStatement])
materializePrefixedInvoke child suppressed assignments target wordsValue = do
  arguments <- Words.materializeWords child wordsValue
  frame <- gets materialFrame
  frozen <- forM assignments $ \(_, name, scalar) -> do
    value <- Words.materializeScalar child scalar
    actual <- bindingName name
    saved <- fresh "prefix_value"
    let installValue operand = [assign [SetLocal, SetExport, SetUnpath] actual operand, assign [SetLocal] (markerName frame ExportMarker actual) (ExprLiteral "--export"), assignList [SetLocal] (markerName frame EnvironmentMarker actual) (ExprListLiteral [])]
    pure (assign [SetLocal] saved (ExprLiteral ""), fmap (\expression -> installValue expression <> [assign [] saved (scalarVar actual)]) value, installValue (scalarVar saved))
  body <- lowerInvocation suppressed target
  let declarations = [declaration | (declaration, _, _) <- frozen]
      expansion = renderEmission (traverse_ (>>= emit) [statements | (_, statements, _) <- frozen] >> pure [])
      installation = concat [statements | (_, _, statements) <- frozen]
  pure $ do
    fields <- Region.fieldsEmission arguments
    emit (declarations <> [Stmt (Begin (bodyNE expansion) [])])
    pure [Stmt (Begin (bodyNE (installation <> body fields)) [])]

materializeInvokeWords :: Words.ChildMaterializer scope -> Bool -> P.CallTarget -> [P.Word] -> Materialize scope (Emission [FishStatement])
materializeInvokeWords child suppressed target wordsValue = do
  supervised <- gets materialSession
  case (supervised, target, traverse literalWord wordsValue >>= Native.nativeEcho) of
    (False, P.Builtin "echo", Just (newline, output)) -> do
      writer <- directWriter "echo-bytes"
      captured <- captureStatus
      guards <- errexitGuard suppressed
      let outputField = SomeArgument (ScalarArgument (ExprLiteral (T.intercalate " " output <> if newline then "\n" else "")))
      pure (pure ([writer [outputField], captured] <> guards))
    _ -> do
      arguments <- Words.materializeWords child wordsValue
      body <- lowerInvocation suppressed target
      frame <- gets materialFrame
      let endpoint = \case P.OneField P.ProcessSubstitution {} -> True; _ -> False
      pure (fmap (\fields -> body fields <> [Session.request frame Request.ReleaseSubstitutions | any endpoint wordsValue]) (Region.fieldsEmission arguments))

lowerInvocation :: Bool -> P.CallTarget -> Materialize scope ([SomeArgument] -> [FishStatement])
lowerInvocation suppressed target = do
  capture <- captureStatus
  guardStatements <- errexitGuard suppressed
  supervised <- gets materialSession
  frame <- gets materialFrame
  case target of
    P.Builtin name | supervised && name `elem` ["printf", "echo"] -> do
      site <- diagnosticSite
      origin <- diagnosticOriginExpression
      sourceStatus <- runtimeSlot SlotStatus
      traps <- gets materialTraps
      incoming <- fresh "writer_incoming"
      let terminate = if traps then [assign [SetGlobal] (slot frame SlotPendingSignal) (ExprLiteral "13"), Traps.exitWithStatusAt frame origin (scalarVar incoming)] else [Session.request frame Request.FinishBrokenPipe, builtin "exit" [literalArg "141"]]
      pure $ \fields -> [assign [SetLocal] incoming (scalarVar sourceStatus) | traps] <> [Session.request frame (Request.Run (Request.singleBody (Request.WriterStage site (if name == "printf" then Request.Printf else Request.Echo) fields))), capture, ifStatements [testEquals (scalarVar sourceStatus) "141"] terminate []] <> guardStatements
    P.Function name -> do
      suppression <- runtimeSlot SlotSuppress
      saved <- fresh "caller_suppression"
      pure $ \fields ->
        let call = callFunction (callCommand name) (map argumentExpression fields)
         in ( [assign [SetLocal] saved (scalarVar suppression)]
                <> [assign [] suppression (ExprLiteral "1") | suppressed]
                <> [call, capture, assign [] suppression (scalarVar saved)]
                <> guardStatements
            )
    P.Builtin name | name `elem` ["printf", "echo"] -> do
      writer <- directWriter (callNameText name)
      pure (\fields -> [writer fields, capture] <> guardStatements)
    P.Builtin name -> do
      let command = if name == ":" then "true" else callCommand name
      pure (\fields -> [builtin command (map argumentExpression fields), capture] <> guardStatements)
    P.External name -> do
      needProgram (RequiresCommand name) "Explicit external command dispatch"
      helper <- externalHelper name
      (origin, line) <- diagnosticOrigin
      pure (\fields -> [callFunction helper (map literalArg [origin, line] <> map argumentExpression fields), capture] <> guardStatements)

directWriter :: Text -> Materialize scope ([SomeArgument] -> FishStatement)
directWriter name = do
  needNative NativeWrite "Bash output errno and signal semantics"
  frame <- gets materialFrame
  helpers <- gets materialHelpers
  bindings <- gets materialBindings
  unless (NativeRuntime.nativeWriterName frame `elem` Helpers.names helpers) $
    registerHelpers [NativeRuntime.nativeWriterDefinition frame (S.map sourceIdentifier bindings)]
  range <- gets materialRange
  pure (NativeRuntime.nativeWriterInvocation frame range name . map argumentExpression)

literalWord :: P.Word -> Maybe Text
literalWord (P.OneField (P.Literal value)) = Just value
literalWord _ = Nothing
