{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}

module Language.Bash.Plan.Normalize
  ( normalizeSource,
    normalizeDocument,
    beginNormalization,
    beginNormalizationWithOrigin,
    NormalizationResult (..),
    SourceDocument (..),
  )
where

import Control.Monad.State.Strict (get, gets)
import Data.List.NonEmpty qualified as NE
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Effects (admitPipeline)
import Language.Bash.Plan.Effects qualified as Effects
import Language.Bash.Plan.Name (callNameText, sourceName, sourceNameText)
import Language.Bash.Plan.Normalize.Commands qualified as Commands
import Language.Bash.Plan.Normalize.Context
import Language.Bash.Plan.Normalize.Control qualified as Control
import Language.Bash.Plan.Normalize.Descriptors qualified as Descriptors
import Language.Bash.Plan.Normalize.Expansion qualified as Expansion
import Language.Bash.Plan.Normalize.Sources qualified as Sources
import Language.Bash.Plan.Normalize.State
import Language.Bash.Plan.Normalize.Syntax
import Monk.Compiler.Context
  ( Context,
    Phase (Parsed),
    withContext,
  )
import Monk.Compiler.Context qualified as Compilation
import Monk.Source.Location (SourcePos (..), SourceRange (..))
import Monk.Translation.Contract (validateCallerContract)
import Monk.Translation.Types
import ShellCheck.AST
import ShellCheck.ASTLib (getLiteralString)
import ShellCheck.Interface (ParseResult (..))
import Prelude hiding (get, gets, identity, local, put)

normalizeSource :: TranslateConfig -> ParseResult -> Either (NonEmpty Diagnostic) P.SourcePlan
normalizeSource cfg = withoutSources . startNormalization cfg Nothing Nothing

normalizeDocument :: TranslateConfig -> Text -> ParseResult -> Either (NonEmpty Diagnostic) P.SourcePlan
normalizeDocument cfg document = withoutSources . startNormalization cfg (Just document) Nothing

beginNormalization :: TranslateConfig -> Text -> ParseResult -> NormalizationResult P.SourcePlan
beginNormalization cfg document = startNormalization cfg (Just document) Nothing

beginNormalizationWithOrigin :: TranslateConfig -> Text -> Text -> ParseResult -> NormalizationResult P.SourcePlan
beginNormalizationWithOrigin cfg origin document = startNormalization cfg (Just document) (Just origin)

withoutSources :: NormalizationResult a -> Either (NonEmpty Diagnostic) a
withoutSources = \case
  NormalizationFailed errors -> Left errors
  NormalizationComplete value -> Right value
  NormalizationNeedsSource request _ -> Left (diagnostic (P.sourceRequestRange request) "source-environment" "Literal source requires an explicit graph environment" :| [])

startNormalization :: TranslateConfig -> Maybe Text -> Maybe Text -> ParseResult -> NormalizationResult P.SourcePlan
startNormalization cfg document origin parsed =
  withContext cfg $ \context -> normalizeParsed (ParsedInput context document origin parsed)

-- The parsed input and the source-resumption continuation retain one owner.
data ParsedInput owner target entry provider (phase :: Phase) where
  ParsedInput :: Context owner target entry provider -> Maybe Text -> Maybe Text -> ParseResult -> ParsedInput owner target entry provider Parsed

normalizeParsed :: ParsedInput owner target entry provider Parsed -> NormalizationResult P.SourcePlan
normalizeParsed (ParsedInput compilation document origin parsed) = Control.withContextControl compilation $ \entryRoot control -> do
  let cfg = Compilation.contextConfig compilation
  when
    (entryMode cfg == Standalone && callerContract cfg /= emptyCallerContract)
    (NormalizationFailed (diagnostic Nothing "caller-contract-mode" "Standalone execution cannot carry a caller contract" :| []))
  either
    (\message -> NormalizationFailed (diagnostic Nothing "caller-contract" message :| []))
    pure
    (validateCallerContract (callerContract cfg))
  importedNames <-
    either
      (\message -> NormalizationFailed (diagnostic Nothing "caller-contract" message :| []))
      (pure . S.fromList)
      (traverse sourceName (M.keys (callerVariables (callerContract cfg))))
  root <- maybe (NormalizationFailed (diagnostic Nothing "parse-root" "Missing Bash parse root" :| [])) pure (prRoot parsed)
  let imports = callerContract cfg
      initial =
        initialFlow
          FlowInput
            { inputConfig = cfg,
              inputControl = control,
              inputPositions = prTokenPositions parsed,
              inputRuntimeOrigin = fromMaybe (documentName parsed) origin,
              inputDocument = document,
              inputDocumentName = documentName parsed,
              inputFunctions = functionNames root,
              inputReserved = sourceNames root <> contractNames imports,
              inputImports = importedNames
            }
  when
    (entryMode cfg == Sourceable && callerAmbientEffects imports /= NoRelevantAmbientEffects)
    (NormalizationFailed (diagnostic Nothing "caller-effects" "Sourceable execution requires explicit no-relevant-ambient-effects obligations" :| []))
  (statement, final) <- runStateT (normalizeStatement root) initial
  pure (P.ownSourcePlan (P.sealSourcePlan compilation (P.entryBody entryRoot [statement]) (nReserved final) importedNames))

normalizeStatement :: Token -> Normalize scope (P.Statement scope)
normalizeStatement token = do
  range <- runtimeTokenRange token
  modify' (beginStatement (maybe 1 (srcLine . rangeStart) range))
  node <- case token of
    T_Script _ _ body -> P.Sequence <$> Control.normalizeStatements normalizeStatement body
    T_BraceGroup _ body -> P.Sequence <$> Control.normalizeStatements normalizeStatement body
    T_Redirecting _ [] body -> statementNode <$> normalizeStatement body
    T_Redirecting _ redirects function@(T_Function _ _ _ name body) -> Control.normalizeFunction normalizeStatement function (toText name) (T_Redirecting (getId function) redirects body)
    T_Redirecting _ redirects body -> Descriptors.normalizeRedirected normalizeStatement token redirects body
    T_Annotation _ _ body -> statementNode <$> normalizeStatement body
    T_Pipeline _ [] [body] -> statementNode <$> normalizeStatement body
    T_Pipeline _ pipes body
      | all ordinaryPipe pipes,
        length body > 1 -> do
          childrenValue <- traverse (normalizeChild token . (: [])) body
          stages <- maybe (reject token "empty-pipeline" "A pipeline needs stages") pure (NE.nonEmpty childrenValue)
          case admitPipeline stages of
            Right () -> pure (P.Pipeline stages)
            Left message -> do
              mode <- gets (entryMode . nConfig)
              if mode == Standalone then pure (P.SupervisedPipeline stages) else reject token "pipeline-signal-lifetime" message
    T_Subshell _ body -> P.Subshell <$> normalizeChild token body
    T_Backgrounded _ body -> do
      requireSession token
      P.Background <$> normalizeChild token [body]
    T_Banged _ body -> do
      value <- Control.normalizeNested normalizeStatement body
      modify' invertOutcome
      pure (P.Negate value)
    T_AndIf _ a b -> Control.normalizeAndOr normalizeStatement P.And a b
    T_OrIf _ a b -> Control.normalizeAndOr normalizeStatement P.Or a b
    T_IfExpression _ branches other -> Control.normalizeIf normalizeStatement branches other
    T_WhileExpression _ condition body -> Control.normalizeLoop normalizeStatement token False condition body
    T_UntilExpression _ condition body -> Control.normalizeLoop normalizeStatement token True condition body
    T_ForArithmetic _ initial predicate increment body -> Control.normalizeArithmeticFor normalizeStatement token initial predicate increment body
    T_ForIn _ name values body -> Control.normalizeForIn normalizeStatement token (toText name) values body
    T_Function _ _ _ name body -> Control.normalizeFunction normalizeStatement token (toText name) body
    T_CaseExpression _ value arms -> Control.normalizeCase normalizeStatement value arms
    T_SimpleCommand _ assignments command -> normalizeCommand token assignments command
    T_Condition _ _ condition -> Commands.normalizeCondition normalizeChild condition
    T_Arithmetic {} -> do
      (site, expression, bindings) <- Expansion.normalizeArithmetic token
      pure (P.ArithmeticCommand site expression bindings)
    _ -> reject token "unsupported-syntax" ("No admitted semantics for " <> tokenKind token <> " in statement context")
  modify' (invalidate AfterErrCallbacks)
  pure (P.Statement range node)
  where
    statementNode (P.Statement _ node) = node
    ordinaryPipe (T_Pipe _ "|") = True
    ordinaryPipe _ = False

normalizeCommand :: Token -> [Token] -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeCommand token assignments commands
  | not (null assignments), not (null commands) = normalizePrefixed token assignments commands
normalizeCommand token assignments commands = case commands of
  [] -> P.AssignmentCommand False <$> traverse (Commands.normalizeAssignment normalizeChild False) assignments
  headToken : arguments -> do
    unless (null assignments) (reject token "command-prefix" "Command-prefix assignment lifetime is not yet materialized")
    name <- Commands.resolveHead normalizeChild headToken
    defined <- gets (`isDefinedFunction` name)
    if defined
      then Commands.normalizeFunctionCall normalizeChild token name arguments
      else do
        allFunctions <- gets nAllFunctions
        when (S.member name allFunctions) (reject token "call-binding" "The function's call-time definition is not definite")
        active <- gets nFunction
        unless (isNothing active || name `elem` ["command", "builtin"]) $
          modify' (recordExternalDispatch name)
        builtinCommand name arguments
  where
    -- Builtins that the @builtin@ and @command@ prefixes may select.
    dispatched name = name `elem` ["trap", "read", "wait", "eval", "local", "export", "cd", "pwd", "pushd", "popd"] || isJust (Commands.safeBuiltin name)
    builtinCommand name arguments = case name of
      "eval" -> Sources.normalizeEval normalizeStatement token arguments
      "read" -> Commands.normalizeRead normalizeChild token arguments
      "trap" -> Sources.normalizeTrap normalizeStatement token arguments
      "local" -> Commands.normalizeLocal normalizeChild token arguments
      "export" -> Commands.normalizeExport normalizeChild token arguments
      "readonly" -> Commands.normalizeReadonly normalizeChild token arguments
      "unset" -> Commands.normalizeUnset token arguments
      "shift" -> Commands.normalizeShift token arguments
      "cd" -> Commands.normalizeDirectory normalizeChild token name arguments
      "pwd" -> Commands.normalizeDirectory normalizeChild token name arguments
      "pushd" -> Commands.normalizeDirectory normalizeChild token name arguments
      "popd" -> Commands.normalizeDirectory normalizeChild token name arguments
      "test" -> Commands.normalizeFixedTest normalizeChild token "test" arguments
      "[" -> Commands.normalizeFixedTest normalizeChild token "[" arguments
      "set" -> Commands.normalizeSet normalizeChild token arguments
      "wait" -> Commands.normalizeWait normalizeChild token arguments
      "return" -> Commands.normalizeReturn normalizeChild token arguments
      "exit" -> Commands.normalizeExit normalizeChild token arguments
      "break" -> Control.normalizeLoopExit BreakEdge token arguments
      "continue" -> Control.normalizeLoopExit ContinueEdge token arguments
      "source" -> Sources.normalizeSourceCall normalizeStatement token arguments
      "." -> Sources.normalizeSourceCall normalizeStatement token arguments
      "builtin" -> case arguments of
        next : rest -> do
          selected <- sourceNameText <$> literalName token next
          unless (dispatched selected) (reject token "builtin" "The selected builtin has no admitted operand semantics")
          builtinCommand selected rest
        [] -> reject token "builtin" "Builtin requires a command operand"
      "command" -> case arguments of
        next : rest -> do
          selected <- Commands.resolveHead normalizeChild next
          if dispatched selected
            then builtinCommand selected rest
            else do
              when (selected `elem` Commands.unsupportedBuiltins) (reject token "command-builtin" "This dispatched builtin has no admitted semantics")
              P.Invoke (P.External selected) <$> Expansion.normalizeConsumerWords normalizeChild selected rest
        [] -> reject token "command" "Command requires an executable operand"
      _ -> do
        when (name `elem` Commands.unsupportedBuiltins) (reject token "builtin" ("No admitted semantics for builtin " <> name))
        when (name == "printf") (Commands.validatePrintf token arguments)
        cfg <- gets nConfig
        when
          (entryMode cfg == Sourceable && isNothing (Commands.safeBuiltin name))
          (reject token "ambient-dispatch" "Sourceable external dispatch requires an explicit import")
        P.Invoke (maybe (P.External name) P.Builtin (Commands.safeBuiltin name)) <$> Expansion.normalizeConsumerWords normalizeChild name arguments

normalizePrefixed :: Token -> [Token] -> [Token] -> Normalize scope (P.StatementNode scope)
normalizePrefixed token assignments command = do
  requireSession token
  case command of
    headToken : _ | isJust (getLiteralString headToken) -> pure ()
    _ -> reject token "prefix-command" "Temporary command bindings require a literal executable identity"
  invocation <- normalizeCommand token [] command
  makeInvocation <- case invocation of
    P.Invoke callTarget@(P.External _) wordsValue -> pure (\values -> P.PrefixedInvoke values callTarget wordsValue)
    P.Invoke callTarget@(P.Builtin name) wordsValue | isJust (Commands.safeBuiltin (callNameText name)) -> pure (\values -> P.PrefixedInvoke values callTarget wordsValue)
    P.Read options target | all ifsAssignment assignments, not (targetIsIfs target) -> pure (\values -> P.PrefixedRead values options target)
    _ -> reject token "prefix-command" "Temporary bindings require ordinary calls or an IFS-only read prefix"
  before <- get
  names <- forM assignments $ \assignment -> case assignment of
    T_Assignment _ Assign spelling [] _ -> do
      name <- checkedName assignment (toText spelling)
      rejectArrayScalar assignment name
      pure name
    _ -> reject token "prefix-assignment" "Temporary command bindings require replacing scalar assignments"
  let nameSet = S.fromList names
  values <- forM assignments $ \assignment -> do
    planned <- Commands.normalizeAssignment normalizeChild False assignment
    case planned of
      P.Statement _ (P.Assign storage name scalar) -> do
        unless (S.null (Effects.effectWrites (Effects.scalarEffects scalar) `S.intersection` nameSet)) (reject assignment "prefix-rhs-write" "Prefix RHS writes to temporary binding names require a separate scope proof")
        pure (storage, name, scalar)
      _ -> reject assignment "prefix-assignment" "Temporary command bindings require scalar values"
  let rhsWrites = foldMap (Effects.effectWrites . Effects.scalarEffects . (\(_, _, value) -> value)) values
  modify' (leaveTemporaryBindings nameSet rhsWrites before)
  pure (makeInvocation values)
  where
    ifsAssignment (T_Assignment _ Assign "IFS" [] _) = True
    ifsAssignment _ = False
    targetIsIfs (P.ReadScalars names) = any ((== "IFS") . snd) names
    targetIsIfs (P.ReadArray _ name) = name == "IFS"
    targetIsIfs _ = False

-- | The one child normalizer every expansion uses to re-enter statements.
normalizeChild :: ChildNormalizer scope
normalizeChild = Control.normalizeChild normalizeStatement
