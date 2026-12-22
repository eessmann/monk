{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Text normalized as its own document: sourced files, proved eval programs
-- and literal trap handlers.
module Language.Bash.Plan.Normalize.Sources
  ( normalizeSourceCall,
    normalizeEval,
    normalizeTrap,
  )
where

import Control.Monad.State.Strict (MonadState (get))
import Data.Text qualified as T
import Language.Bash.Parser (parseBashFragment)
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Directory qualified as Directory
import Language.Bash.Plan.Effects qualified as Effects
import Language.Bash.Plan.Normalize.Context
import Language.Bash.Plan.Normalize.Control qualified as Control
import Language.Bash.Plan.Normalize.Expansion qualified as Expansion
import Language.Bash.Plan.Normalize.State
import Language.Bash.Plan.Normalize.Syntax
import Monk.Source.Location (SourcePos (..), SourceRange (..))
import ShellCheck.AST
import ShellCheck.ASTLib (getLiteralString)
import ShellCheck.Interface
  ( ParseResult (prRoot, prTokenPositions),
  )
import Prelude hiding (get, gets, identity, local, put)

normalizeSourceCall :: StatementNormalizer -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeSourceCall statement token arguments = case arguments of
  pathToken : argv -> do
    literal <- maybe (reject token "computed-source" "Source requires a literal immutable dependency") (pure . toText) (getLiteralString pathToken)
    when (T.null literal) (reject token "source-target" "Source requires a nonempty target")
    before <- get
    unless (resolutionStable before || T.isPrefixOf "/" literal) (reject token "source-resolution-state" "Source resolution follows an unsupported environment mutation")
    unless
      (isNothing (nFunction before) || T.isPrefixOf "/" literal)
      (reject token "source-function-context" "A function source requires an absolute immutable target independent of invocation cwd")
    when
      (Directory.directoryLocation (nDirectoryFacts before) == Directory.UnknownDirectory && not (T.isPrefixOf "/" literal))
      (reject token "source-directory-state" "Relative source resolution requires a known execution cwd on this control edge")
    argvValue <- Expansion.normalizeWords (Control.normalizeChild statement) argv
    range <- tokenRange token
    let Id ordinal = getId token
        entry = entryContext before
        request = P.SourceRequest ordinal range literal argvValue P.SharedSource (nSourceStack before) entry (case Directory.directoryLocation (nDirectoryFacts before) of Directory.KnownDirectory path -> Just path; Directory.RelativeDirectory path -> Just path; _ -> Nothing)
    SourceDocument text parsed origin <- lift (NormalizationNeedsSource request NormalizationComplete)
    let name = documentName parsed
    when (name `elem` nSourceStack before) (reject token "source-cycle" "Recursive source cycles are outside the initial envelope")
    root <- maybe (reject token "source-parse" "Dependency has no parse root") pure (prRoot parsed)
    scopedControl (Control.withSourceControl (if any P.guaranteesField argvValue then Control.OwnSourceArguments else Control.BorrowCallerArguments)) $ \bodyRoot _ -> do
      modify' (enterBody (SourcedBody SourcedDocument {sourcedText = DocumentText text (prTokenPositions parsed), sourcedNames = documentNames root, sourcedOrigin = origin, sourcedPath = name}))
      body <- statement root
      after <- get
      let owned = P.scopedBody bodyRoot [body]
      pure (P.SourceBody request owned, leaveSource before after)
  [] -> reject token "source-target" "Source requires a target operand"

documentNames :: Token -> DocumentNames
documentNames root = DocumentNames {documentFunctions = functionNames root, documentReserved = sourceNames root}

-- | Proved operands are parsed once during translation and then use the same
-- statement normalizer as the enclosing script. No eval reaches the renderer.
normalizeEval :: StatementNormalizer -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeEval statement token operands = do
  arguments <- Expansion.normalizeWords (Control.normalizeChild statement) operands
  before <- get
  let known = \case
        P.Literal text -> Just text
        P.Variable name -> knownConstant before name
        P.Concat parts -> T.concat <$> traverse known parts
        _ -> Nothing
      knownWord = \case P.OneField value -> known value; _ -> Nothing
  values <- maybe (reject token "eval" "Eval operands need pure, single-field, compile-time-proved source text") pure (traverse knownWord arguments)
  let sourceArguments = case values of "--" : rest -> rest; _ -> values
  when (maybe False (T.isPrefixOf "-") (listToMaybe sourceArguments)) (reject token "eval-option" "Eval option errors need a separate diagnostic contract")
  let source = T.intercalate " " sourceArguments
  when
    (source `elem` nEvaluatedPrograms before || length (nEvaluatedPrograms before) >= 64)
    (reject token "eval-recursion" "Eval source exceeds the finite compilation nesting envelope")
  range <- tokenRange token
  let Id ordinal = getId token
      name = maybe "<input>" (srcFile . rangeStart) range <> ":eval:" <> show ordinal
      parsed = parseBashFragment (toString name) source
  root <- maybe (reject token "eval-parse" "Proved eval source is not a valid Bash program") pure (prRoot parsed)
  modify' (enterBody (EvalBody (DocumentText source (prTokenPositions parsed)) (documentNames root)))
  body <- statement root
  modify' (leaveEval before)
  pure $ case body of
    P.Statement _ (P.Sequence []) -> P.Invoke (P.Builtin "true") []
    _ -> P.Sequence [body]

-- | A literal handler is its own document, normalized when it is installed.
normalizeTrap :: StatementNormalizer -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeTrap statement token operands = do
  requireSession token
  arguments <- traverse (\operand -> maybe (reject operand "trap-handler" "Trap operands require literal source text and signal names") (pure . toText) (getLiteralString operand)) operands
  (handler, kind) <- case arguments of
    [source, signal] -> (source,) <$> trapKind signal
    ["--", source, signal] -> (source,) <$> trapKind signal
    _ -> reject token "trap-form" "Trap requires one literal handler and EXIT or ERR"
  if handler == "-"
    then pure (P.SetTrap kind Nothing)
    else do
      before <- get
      when (length (nEvaluatedPrograms before) >= 64) (reject token "trap-depth" "Nested compiled callback definitions exceed the finite admission bound")
      let Id ordinal = getId token
          file = documentNameFrom before <> ":trap:" <> show ordinal
          parsed = parseBashFragment (toString file) handler
      root <- maybe (reject token "trap-parse" "Literal trap body is not valid Bash syntax") pure (prRoot parsed)
      scopedControl Control.withHandlerControl $ \bodyRoot _ -> do
        modify' (enterBody (HandlerBody (DocumentText handler (prTokenPositions parsed))))
        body <- statement root
        unless (admittedHandler body) (reject token "trap-body" "Initial callbacks require builtin/scalar control flow without external lookup or context transfers")
        after <- get
        let effects = Effects.statementEffects body
            writes = if kind == P.ErrTrap then Effects.effectWrites effects else mempty
        let owned = P.scopedBody bodyRoot [body]
        pure (P.SetTrap kind (Just owned), leaveHandler writes before after)
  where
    trapKind "EXIT" = pure P.ExitTrap
    trapKind "0" = pure P.ExitTrap
    trapKind "ERR" = pure P.ErrTrap
    trapKind _ = reject token "trap-signal" "Only deferred EXIT and ERR callbacks are admitted"
    documentNameFrom flow = fromMaybe "<input>" (viaNonEmpty last (nSourceStack flow))
    admittedHandler :: P.Statement scope -> Bool
    admittedHandler (P.Statement _ node) = case node of
      P.Sequence values -> all admittedHandler values
      P.AssignmentCommand _ values -> all admittedHandler values
      P.Assign {} -> True
      P.AssignArray {} -> True
      P.AppendArray {} -> True
      P.AssignArrayElement {} -> True
      P.Invoke (P.Builtin _) _ -> True
      P.And left right -> all admittedHandler [left, right]
      P.Or left right -> all admittedHandler [left, right]
      P.Negate value -> admittedHandler value
      P.Conditional condition yes no -> all admittedHandler (condition <> yes <> no)
      P.WhileLoop _ body -> P.withWhileBody body (\_ _ condition values -> all admittedHandler (condition <> values))
      P.ForLoop _ _ _ body -> P.withForBody body (\_ _ -> all admittedHandler)
      P.Case _ arms -> all (\(P.CaseArm _ body _) -> all admittedHandler body) arms
      P.PatternCondition {} -> True
      P.NumericCondition {} -> True
      P.ArithmeticCommand {} -> True
      P.SetTrap _ body -> maybe True (\owned -> P.withScopedBody owned (\_ -> all admittedHandler)) body
      P.Exit {} -> True
      _ -> False
