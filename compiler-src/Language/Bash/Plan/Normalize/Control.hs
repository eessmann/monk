{-# LANGUAGE RankNTypes #-}

-- | Normalization constructs semantic exits only with a witness retained in
-- the resulting same-scope node. The materializer consumes that witness again.
module Language.Bash.Plan.Normalize.Control
  ( module Control,
    breakStatement,
    continueStatement,
    returnStatement,
    shiftStatement,
    setArgumentsStatement,
    normalizeStatements,
    normalizeChild,
    normalizeNested,
    normalizeAndOr,
    normalizeIf,
    normalizeCase,
    normalizeLoop,
    normalizeForIn,
    normalizeArithmeticFor,
    normalizeLoopExit,
    normalizeFunction,
  )
where

import Control.Monad.State.Strict (MonadState (get, put), gets)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Bash.Arithmetic.Plan qualified as A
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Control as Control
import Language.Bash.Plan.Effects (closeChildRegion)
import Language.Bash.Plan.Identity
  ( DefinitionIdentity (SourceDefinition),
    occurrenceId,
    sourceId,
  )
import Language.Bash.Plan.Normalize.Context
import Language.Bash.Plan.Normalize.Expansion qualified as Expansion
import Language.Bash.Plan.Normalize.Literal (numericLiteral)
import Language.Bash.Plan.Normalize.State
import Monk.Source.Location (SourcePos (..), SourceRange (..))
import Monk.Translation.Types
import ShellCheck.AST
import Prelude hiding (get, gets, identity, local, put)

breakStatement :: LoopTarget scope -> P.StatementNode scope
breakStatement = P.Break

continueStatement :: LoopTarget scope -> P.StatementNode scope
continueStatement = P.Continue

returnStatement :: ReturnTarget scope -> Maybe P.Scalar -> P.StatementNode scope
returnStatement = P.Return

shiftStatement :: ShiftTarget scope -> Int -> P.StatementNode scope
shiftStatement = P.ShiftArguments

setArgumentsStatement :: SetArgumentsTarget scope -> [P.Word] -> P.StatementNode scope
setArgumentsStatement = P.SetArguments

normalizeStatements :: StatementNormalizer -> [Token] -> Normalize scope [P.Statement scope]
normalizeStatements _ [] = pure []
normalizeStatements statement (token : remaining) = do
  current <- statement token
  rest <- if continues current then normalizeStatements statement remaining else pure []
  pure (current : rest)
  where
    continues (P.Statement _ node) = case node of
      P.Return {} -> False
      P.Exit {} -> False
      P.Break _ -> False
      P.Continue _ -> False
      P.Sequence statements -> all continues statements
      P.Conditional _ yes no -> any continues yes || null no || any continues no
      _ -> True

-- | Every route from an expansion back to statements passes through here. The
-- child's definitions and writes end with it: 'leaveChild' restores the
-- caller's facts, so a call may read its function's facts after its words.
normalizeChild :: StatementNormalizer -> ChildNormalizer scope
normalizeChild statement token body = do
  range <- runtimeTokenRange token
  scopedControl withChildControl $ \bodyRoot before -> do
    modify' (enterBody ChildBody)
    bodyValue <- normalizeStatements statement body
    after <- get
    let owned = P.scopedBody bodyRoot bodyValue
    child <- either (reject token "child-snapshot") pure (closeChildRegion range (M.union (nFunctionBodies before) (nFunctionBodies after)) owned)
    pure (child, leaveChild before after)

normalizeNested :: StatementNormalizer -> Token -> Normalize scope (P.Statement scope)
normalizeNested statement token = do
  before <- get
  modify' enterNested
  value <- statement token
  modify' (leaveNested before)
  pure value

normalizeAndOr :: StatementNormalizer -> (P.Statement scope -> P.Statement scope -> P.StatementNode scope) -> Token -> Token -> Normalize scope (P.StatementNode scope)
normalizeAndOr statement constructor a b = do
  left <- normalizeNested statement a
  before <- get
  let (continued, skipped) = case constructor left left of P.And {} -> (Succeeded, Failed); _ -> (Failed, Succeeded)
  put (selectOutcome continued before)
  right <- normalizeNested statement b
  after <- get
  put (joinFlow (selectOutcome skipped before) after)
  pure (constructor left right)

normalizeIf :: StatementNormalizer -> [([Token], [Token])] -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeIf statement [] other = P.Sequence <$> traverse (normalizeNested statement) other
normalizeIf statement ((condition, body) : remaining) other = do
  conditionValue <- traverse (normalizeNested statement) condition
  before <- get
  modify' (selectOutcome Succeeded)
  bodyValue <- traverse (normalizeNested statement) body
  yes <- get
  put before
  modify' (selectOutcome Failed)
  otherValue <- normalizeIf statement remaining other
  no <- get
  put (leaveNested before (joinFlow yes no))
  pure (P.Conditional conditionValue bodyValue [P.Statement Nothing otherValue])

normalizeCase :: StatementNormalizer -> Token -> [(CaseType, [Token], [Token])] -> Normalize scope (P.StatementNode scope)
normalizeCase statement value arms = do
  scalar <- Expansion.normalizeScalar (normalizeChild statement) value
  before <- get
  put (enterNested before)
  armValues <- forM arms $ \(ending, patterns, body) -> do
    entry <- get
    patternsValue <- forM patterns $ \patternToken -> do
      prefix <- get
      patternValue <- Expansion.normalizePattern (normalizeChild statement) patternToken
      afterPattern <- get
      put (joinFlow prefix afterPattern)
      pure patternValue
    bodyValue <- traverse statement body
    afterBody <- get
    put (joinFlow entry afterBody)
    pure (P.CaseArm patternsValue bodyValue (case ending of CaseBreak -> P.StopCase; CaseFallThrough -> P.FallThrough; CaseContinue -> P.Retest))
  modify' (leaveCase before)
  pure (P.Case scalar armValues)

normalizeLoop :: StatementNormalizer -> Token -> Bool -> [Token] -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeLoop statement token inverted condition body = scopedLoop ConditionLoop $ \target before -> do
  conditionValue <- traverse statement condition
  bodyValue <- traverse statement body
  modify' (admitBackedge ConditionLoop)
  after <- get
  unless
    (loopPreservesNumeric ConditionLoop before after)
    (reject token "loop-numeric-flow" "Loop body invalidates a numeric fact required by the next iteration")
  checkDirectoryLoop token before after (any varyingSource (conditionValue <> bodyValue))
  let owned = P.whileBody (Control.rootWitness (nControl after)) target conditionValue bodyValue
  pure (P.WhileLoop inverted owned, leaveLoop before after)

normalizeForIn :: StatementNormalizer -> Token -> Text -> [Token] -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeForIn statement token spelling values body = do
  binder <- if spelling == "_" then pure "_" else checkedName token spelling
  rejectArrayScalar token binder
  storage <- storageFor token False binder
  wordsValue <- Expansion.normalizeWords (normalizeChild statement) values
  let numericWords = all (\case P.OneField (P.Literal value) -> numericLiteral value; _ -> False) wordsValue
      kind = ForInLoop binder numericWords
  scopedLoop kind $ \target before -> do
    bodyValue <- traverse statement body
    modify' (admitBackedge kind)
    after <- get
    unless (loopPreservesNumeric kind before after) (reject token "loop-numeric-flow" "Loop body invalidates a numeric fact required at the next iteration")
    checkDirectoryLoop token before after (any varyingSource bodyValue)
    let owned = P.forBody (rootWitness (nControl after)) target bodyValue
    pure (P.ForLoop storage binder wordsValue owned, leaveLoop before after)

normalizeArithmeticFor :: StatementNormalizer -> Token -> Token -> Token -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeArithmeticFor statement token initial predicate increment body = do
  (initialValue, initialExit) <- arithmeticStatement initial
  scopedLoop ArithmeticLoop $ \target before -> do
    (predicateValue0, predicateExit) <- arithmeticStatement predicate
    let predicateValue = case (predicate, predicateValue0) of
          (TA_Sequence _ [], P.Statement location (P.ArithmeticCommand site _ bindings)) -> P.Statement location (P.ArithmeticCommand site (A.ArithmeticLiteral 1) bindings)
          _ -> predicateValue0
    bodyValue <- normalizeStatements statement body
    modify' (admitBackedge ArithmeticLoop)
    (incrementValue, incrementExit) <- arithmeticStatement increment
    after <- get
    unless (loopPreservesNumeric ArithmeticLoop before after) (reject token "loop-numeric-flow" "Arithmetic loop invalidates an integer fact required by the next iteration")
    checkDirectoryLoop token before after (varyingSource initialValue || any varyingSource (predicateValue : incrementValue : bodyValue))
    let exits = foldl' joinFlow (foldl' joinFlow (leaveLoop before after) initialExit) (predicateExit <> incrementExit)
        restored = closeLoopEdges before exits
        owned = P.arithmeticBody (rootWitness (nControl after)) target predicateValue incrementValue bodyValue
    pure (P.ArithmeticFor initialValue owned, restored)
  where
    arithmeticStatement value = do
      ((site, expression, bindings), success, potentialFailure) <- Expansion.normalizeArithmeticRegion value
      errorExit <- get
      -- The next loop clause executes only after successful header evaluation.
      modify' (selectArithmeticSuccess success)
      range <- runtimeTokenRange value
      pure (P.Statement range (P.ArithmeticCommand site expression bindings), [errorExit | potentialFailure])

-- | Break and continue record their edge facts against the immediate owned loop.
normalizeLoopExit :: LoopEdge -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeLoopExit edge token [] = do
  control <- gets nControl
  target <- maybe (reject token "loop-control" "Loop control has no owned target") pure (loopTarget control)
  modify' (recordLoopEdge edge target)
  pure $ case edge of
    BreakEdge -> breakStatement target
    ContinueEdge -> continueStatement target
normalizeLoopExit _ token _ = reject token "loop-control-depth" "Only the immediate owned loop target is currently admitted"

-- A relative dependency cannot freeze the first iteration's cwd when a
-- directory transition invalidates that fact on the loop backedge.
checkDirectoryLoop :: Token -> Normalization before -> Normalization after -> Bool -> Normalize scope ()
checkDirectoryLoop token before after varying = do
  unless (sameArrayShapes before after) (reject token "array-loop-shape" "Array shape must remain invariant across loop backedges")
  when
    (nDirectoryFacts before /= nDirectoryFacts after && varying)
    (reject token "source-directory-loop" "A relative source in a directory-changing loop requires an invariant absolute execution cwd")

varyingSource :: P.Statement scope -> Bool
varyingSource (P.Statement _ node) = case node of
  P.SourceBody request nestedBody ->
    (not (T.isPrefixOf "/" (P.sourceRequestTarget request)) && not (maybe False (T.isPrefixOf "/") (P.sourceRequestWorkingDirectory request))) || P.withScopedBody nestedBody (\_ -> any varyingSource)
  P.Sequence values -> any varyingSource values
  P.AssignmentCommand _ values -> any varyingSource values
  P.Redirected _ value -> varyingSource value
  P.And left right -> any varyingSource [left, right]
  P.Or left right -> any varyingSource [left, right]
  P.Negate value -> varyingSource value
  P.Conditional condition yes no -> any varyingSource (condition <> yes <> no)
  P.WhileLoop _ body -> P.withWhileBody body (\_ _ condition values -> any varyingSource (condition <> values))
  P.ForLoop _ _ _ body -> P.withForBody body (\_ _ -> any varyingSource)
  P.ArithmeticFor initial body -> varyingSource initial || P.withArithmeticBody body (\_ _ predicate increment values -> any varyingSource (predicate : increment : values))
  P.Case _ arms -> any (\(P.CaseArm _ values _) -> any varyingSource values) arms
  P.Approximate _ values -> any varyingSource values
  _ -> False

-- | Redirections on a definition apply at each call, so they arrive as part of
-- the body.
normalizeFunction :: StatementNormalizer -> Token -> Text -> Token -> Normalize scope (P.StatementNode scope)
normalizeFunction statement token name body = do
  _ <- checkedName token name
  _ <- checkedFunctionCommand token name
  cfg <- gets nConfig
  when
    (entryMode cfg == Sourceable && not (S.member name (callerExportedFunctions (callerContract cfg))))
    (reject token "undeclared-function-export" "Sourceable function definitions must be declared caller exports")
  direct <- gets nDirect
  active <- gets nFunction
  unless (direct && isNothing active) (reject token "function-context" "Conditional or nested function definitions need call-time binding analysis")
  stack <- gets nSourceStack
  location <- tokenRange token
  let Id definitionId = getId token
      source = sourceId (maybe (fromMaybe "<input>" (viaNonEmpty last stack)) (srcFile . rangeStart) location)
  occurrence <- maybe (reject token "definition-occurrence" "Function definition requires a valid parser occurrence identity") pure (occurrenceId definitionId)
  let identity = SourceDefinition source occurrence
  modify' (defineFunction name identity)
  scopedControl (Control.withFunctionControl name) $ \bodyRoot before -> do
    modify' (enterBody FunctionBody)
    bodyValue <- case body of
      T_BraceGroup _ statements -> normalizeStatements statement statements
      T_Redirecting _ [] (T_BraceGroup _ statements) -> normalizeStatements statement statements
      _ -> (: []) <$> statement body
    after <- get
    let owned = P.scopedBody bodyRoot bodyValue
    pure (P.DefineFunction name owned, leaveFunction name owned before after)
