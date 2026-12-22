{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | Owned and direct redirections, and the descriptor scopes that a return or
-- a loop jump has to unwind. Redirection operands reach child regions through
-- the one recursion parameter; the redirected body arrives as an action, so
-- its operand effects stay ahead of the first descriptor operation.
module Language.Fish.Translator.Descriptors
  ( lowerRedirected,
    withDescriptorRoot,
    withReturnBoundary,
    withLoop,
    unwindToReturn,
    unwindToLoop,
  )
where

import Control.Monad.State.Strict (gets)
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Control qualified as Control
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Context
import Language.Fish.Translator.Emission (Emission, renderEmission)
import Language.Fish.Translator.Session qualified as Session
import Language.Fish.Translator.Session.Request qualified as Request
import Language.Fish.Translator.Statement
import Language.Fish.Translator.Words (ChildMaterializer, materializeScalar)
import Monk.Translation.Types
import Prelude hiding (gets)

-- | Lower a statement's redirections around its body. The statement decides
-- how the body completes; the action materializes it.
lowerRedirected :: ChildMaterializer scope -> Bool -> [P.Redirection] -> P.Statement scope -> Materialize scope (Emission [FishStatement]) -> Materialize scope [FishStatement]
lowerRedirected child suppressed redirects statement body = do
  supervised <- gets materialSession
  if supervised
    then lowerOwned child suppressed redirects (completesAfterPop statement) body
    else lowerDirect redirects statement body

lowerOwned :: ChildMaterializer scope -> Bool -> [P.Redirection] -> Bool -> Materialize scope (Emission [FishStatement]) -> Materialize scope [FishStatement]
lowerOwned child suppressed redirects deferred body = do
  frame <- gets materialFrame
  failed <- fresh "redirect_status"
  operations <- traverse (lowerOwnedRedirect child) redirects
  invocation <- withPushedDescriptors deferred body
  failureStatus <- setSourceStatus (scalarVar failed)
  guards <- errexitGuard suppressed
  let pop = Session.request frame Request.FdPop
      opened = testEquals (scalarVar failed) "0"
      apply statements = ifStatements [opened] (statements <> [assign [] failed (scalarVar "status")]) []
      run statements =
        [Session.request frame Request.FdPush, assign [SetLocal] failed (scalarVar "status")]
          <> map apply operations
          <> [ifStatements [opened] (statements <> [pop] <> [statement | deferred, statement <- guards]) ([failureStatus, pop] <> guards)]
  pure (renderEmission (fmap run invocation))

-- | A simple statement's errexit check waits until its descriptors are popped.
-- A compound statement checks each of its own statements inside the scope.
completesAfterPop :: P.Statement scope -> Bool
completesAfterPop (P.Statement _ node) = case node of
  P.Sequence _ -> False
  P.Conditional {} -> False
  P.WhileLoop {} -> False
  P.ForLoop {} -> False
  P.ArithmeticFor {} -> False
  P.Case {} -> False
  P.And {} -> False
  P.Or {} -> False
  _ -> True

lowerOwnedRedirect :: ChildMaterializer scope -> P.Redirection -> Materialize scope [FishStatement]
lowerOwnedRedirect child redirect = do
  frame <- gets materialFrame
  site <- diagnosticSite
  let operand scalar request = do
        value <- materializeScalar child scalar
        pure (renderEmission (fmap (\expression -> [request expression]) value))
      open fd mode path = operand path (Session.request frame . Request.FdOpen site (fromIntegral fd) mode)
  case redirect of
    P.OpenDescriptor fd _ endpoint@P.ProcessSubstitution {} -> operand endpoint (const (Session.request frame (Request.FdEndpoint site (fromIntegral fd) (Session.endpointLease frame))))
    P.OpenDescriptor fd mode path -> open fd (openMode mode) path
    P.NullDescriptor fd input -> open fd (if input then Request.ReadFile else Request.WriteFile) nullDevice
    P.DuplicateDescriptor target from _ -> pure [Session.request frame (Request.FdDup site (fromIntegral target) (fromIntegral from))]
    P.CloseDescriptor fd _ -> pure [Session.request frame (Request.FdClose (fromIntegral fd))]
    P.InputDescriptor fd scalar newline -> operand scalar (\expression -> Session.request frame (Request.FdData (fromIntegral fd) (if newline then ExprStringConcat expression (ExprLiteral "\n") else expression)))
  where
    nullDevice = P.Literal nullDevicePath

openMode :: P.DescriptorMode -> Request.OpenMode
openMode = \case
  P.ReadFile -> Request.ReadFile
  P.WriteFile -> Request.WriteFile
  P.AppendFile -> Request.AppendFile
  P.ReadWriteFile -> Request.ReadWriteFile

lowerDirect :: [P.Redirection] -> P.Statement scope -> Materialize scope (Emission [FishStatement]) -> Materialize scope [FishStatement]
lowerDirect redirects statement body = do
  needProgram (RequiresPlatformCapability PosixOwnedDescriptors) "Standard descriptor and stable null device operations"
  invocation <- case statement of
    P.Statement _ P.DeclarationCommand {} -> lift (Left (planDiagnostic "redirect-declaration" "Redirected declarations require their own expansion and local-slot scope" :| []))
    _ -> body
  lowered <- either (\message -> lift (Left (planDiagnostic "redirect-materialization" message :| []))) pure (traverse lowerDirectRedirect redirects)
  pure (renderEmission (fmap (\statements -> [Stmt (Begin (bodyNE statements) lowered)]) invocation))

lowerDirectRedirect :: P.Redirection -> Either Text Redirect
lowerDirectRedirect = \case
  P.DuplicateDescriptor target from input -> pure (DuplicateRedirect (fromIntegral target) (direction input) (fromIntegral from))
  P.CloseDescriptor fd input -> pure (CloseRedirect (fromIntegral fd) (direction input))
  P.NullDescriptor fd input -> pure (FileRedirect (fromIntegral fd) (if input then InputFile else OverwriteFile) (ExprLiteral nullDevicePath))
  P.OpenDescriptor {} -> Left "File opens require an owned descriptor session"
  P.InputDescriptor {} -> Left "Input data requires an owned descriptor session"
  where
    direction input = if input then ReadFrom else WriteTo

nullDevicePath :: Text
nullDevicePath = "/dev/null"

-- | Materialize a body inside one more pushed descriptor scope, which every
-- return or jump out of it has to pop.
withPushedDescriptors :: Bool -> Materialize scope value -> Materialize scope value
withPushedDescriptors deferred action = do
  depth <- gets materialDescriptorDepth
  previous <- gets materialDeferCompletion
  modify' (\material -> material {materialDescriptorDepth = depth + 1, materialDeferCompletion = previous || deferred})
  result <- action
  modify' (\material -> material {materialDescriptorDepth = depth, materialDeferCompletion = previous})
  pure result

-- | A function, child or callback body starts with no scopes of its own to pop.
withDescriptorRoot :: Control.Root inner -> Materialize inner value -> Materialize outer value
withDescriptorRoot root action = withControlScope root $ do
  depth <- gets materialDescriptorDepth
  returnDepth <- gets materialReturnDepth
  deferred <- gets materialDeferCompletion
  modify' (\material -> material {materialDescriptorDepth = 0, materialReturnDepth = 0, materialDeferCompletion = False})
  result <- action
  modify' (\material -> material {materialDescriptorDepth = depth, materialReturnDepth = returnDepth, materialDeferCompletion = deferred})
  pure result

-- | A sourced body shares its caller's scopes, but its return stops at the
-- depth where the source call began.
withReturnBoundary :: Materialize scope value -> Materialize scope value
withReturnBoundary action = do
  depth <- gets materialDescriptorDepth
  returnDepth <- gets materialReturnDepth
  deferred <- gets materialDeferCompletion
  modify' (\material -> material {materialReturnDepth = depth, materialDeferCompletion = False})
  result <- action
  modify' (\material -> material {materialReturnDepth = returnDepth, materialDeferCompletion = deferred})
  pure result

-- | Enter a loop, recording the depth that a jump to it unwinds to.
withLoop :: Control.LoopTarget scope -> Identifier -> [FishStatement] -> Materialize scope value -> Materialize scope value
withLoop target result continue action = do
  previous <- gets materialLoops
  depth <- gets materialDescriptorDepth
  modify' (\material -> material {materialLoops = LoopFrame target result continue depth : previous})
  value <- action
  modify' (\material -> material {materialLoops = previous})
  pure value

unwindToReturn :: Materialize scope [FishStatement]
unwindToReturn = gets materialReturnDepth >>= unwindDescriptors

unwindToLoop :: LoopFrame scope -> Materialize scope [FishStatement]
unwindToLoop = unwindDescriptors . loopDescriptorDepth

unwindDescriptors :: Int -> Materialize scope [FishStatement]
unwindDescriptors remaining = do
  depth <- gets materialDescriptorDepth
  frame <- gets materialFrame
  pure (replicate (max 0 (depth - remaining)) (Session.request frame Request.FdPop))
