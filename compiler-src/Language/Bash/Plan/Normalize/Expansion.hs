{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Words, in-word arithmetic and process substitution. An expansion re-enters
-- statement syntax only through an isolated child, its one recursion parameter.
module Language.Bash.Plan.Normalize.Expansion
  ( normalizeWords,
    normalizeConsumerWords,
    normalizeScalar,
    normalizePattern,
    normalizeProcess,
    processToken,
    normalizeArithmetic,
    normalizeArithmeticRegion,
  )
where

import Control.Monad.State.Strict (get, gets, put)
import Data.Char (isAlphaNum, isDigit)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Bash.Arithmetic.Plan qualified as A
import Language.Bash.Arithmetic.Source qualified as ArithmeticSource
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Name (SourceName, sourceName)
import Language.Bash.Plan.Normalize.Context
import Language.Bash.Plan.Normalize.Literal
import Language.Bash.Plan.Normalize.State
import Language.Bash.Plan.Normalize.Syntax
import Language.Bash.Plan.Operator qualified as Operator
import Monk.Runtime.Integer qualified as Integer
import ShellCheck.AST
import ShellCheck.Interface (Position (..))
import Prelude hiding (get, gets, identity, local, put)

-- Brace distribution precedes every expansion. Duplicated parser occurrences
-- are normalized afresh, so writes and command substitutions run per result.
normalizeWords :: ChildNormalizer scope -> [Token] -> Normalize scope [P.Word]
normalizeWords child values = concat <$> traverse (expandBraces >=> traverse (normalizeWord child)) values

-- Endpoint pathnames may only reach commands whose admitted use consumes bytes.
normalizeConsumerWords :: ChildNormalizer scope -> Text -> [Token] -> Normalize scope [P.Word]
normalizeConsumerWords child command = fmap concat . traverse operand
  where
    operand value = case processToken value of
      Just endpoint | command `elem` ["cat", "diff", "cmp", "tee", "wc"] -> (: []) . P.OneField <$> normalizeProcess child endpoint
      _ -> normalizeWords child [value]

normalizeProcess :: ChildNormalizer scope -> Token -> Normalize scope P.Scalar
normalizeProcess child token@(T_ProcSub _ direction body) = do
  requireSession token
  evaluated <- gets nEvaluatedPrograms
  unless (null evaluated) (reject token "eval-process-diagnostic" "Deferred source cannot own process substitution diagnostics")
  mode <- case direction of
    "<" -> pure P.ProcessInput
    ">" -> pure P.ProcessOutput
    _ -> reject token "process-direction" "Unknown process substitution direction"
  P.ProcessSubstitution mode <$> child token body
normalizeProcess _ token = reject token "process-shape" "Process substitution requires an entire endpoint word"

expandBraces :: Token -> Normalize scope [Token]
expandBraces token = case token of
  T_BraceExpansion _ alternatives -> concat <$> traverse expandBraces alternatives
  T_NormalWord identity parts -> do
    alternatives <- traverse expandBraces parts
    pure [T_NormalWord identity combination | combination <- sequence alternatives]
  _ -> pure [token]

normalizeWord :: ChildNormalizer scope -> Token -> Normalize scope P.Word
normalizeWord child token = case token of
  T_NormalWord _ parts | any isGlobPart parts && all simplePatternPart parts -> P.PathnameFields <$> literalPathname token parts
  T_NormalWord _ parts -> normalizeParts child token parts
  other -> normalizeParts child token [other]
  where
    isGlobPart T_Glob {} = True
    isGlobPart _ = False
    simplePatternPart (T_Glob _ value) = value `elem` ["*", "?"]
    simplePatternPart T_Literal {} = True
    simplePatternPart T_SingleQuoted {} = True
    simplePatternPart (T_DoubleQuoted _ values) = all (\case T_Literal {} -> True; T_SingleQuoted {} -> True; _ -> False) values
    simplePatternPart _ = False

literalPathname :: Token -> [Token] -> Normalize scope P.Pattern
literalPathname token parts = P.MkPattern . concat <$> traverse fragment parts
  where
    fragment node@(T_Glob _ value) = do
      unless
        (toText value `elem` ["*", "?"])
        (reject node "pathname-pattern" "The initial pathname envelope supports only active star and question mark")
      pure [P.ActivePattern (P.Literal (toText value))]
    fragment (T_DoubleQuoted _ values) = concat <$> traverse quoted values
    fragment node = quoted node
    quoted (T_Literal _ value) = pure [P.LiteralPattern (P.Literal (toText value))]
    quoted (T_SingleQuoted _ value) = pure [P.LiteralPattern (P.Literal (toText value))]
    quoted _ = reject token "pathname-fragments" "Literal pathname patterns cannot contain dynamic expansion fragments"

normalizeParts :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope P.Word
normalizeParts child token parts = do
  pieces <- concat <$> traverse (wordPieces child) parts
  case [piece | piece <- pieces, isArgv piece] of
    [] -> do
      constant <- gets knownConstant
      let knownIfs = constant "IFS"
          inert (ScalarPiece True (P.Variable name)) = maybe False (\ifs -> maybe False (\value -> not (T.null value) && not (T.any (`T.elem` (ifs <> "*?[")) value)) (constant name)) knownIfs
          inert (ScalarPiece True (P.ArithmeticValue {})) = maybe False (\ifs -> not (T.any (`T.elem` ifs) "0123456789-")) knownIfs
          inert (ScalarPiece False _) = True
          inert _ = False
          split = any isSplit pieces && not (all inert pieces)
      let value = compact [scalar | ScalarPiece _ scalar <- pieces]
          composed = any isGlob pieces || (split && (length pieces /= 1 || not (noPathnameExpansion constant value)))
          expansion = \case
            ScalarPiece True scalar -> P.SplitExpansion scalar
            ScalarPiece False scalar -> P.QuotedExpansion scalar
            GlobPiece patternValue -> P.LiteralExpansion (P.Literal patternValue)
            _ -> P.QuotedExpansion (P.Literal "")
      pure (if composed then P.ExpandedWord (map expansion pieces) else (if split then P.SplitFields else P.OneField) value)
    [splice] -> do
      let (before, after0) = break isArgv pieces
          after = drop 1 after0
      when (any isSplit (before <> after) || any isGlob (before <> after)) (reject token "argv-splitting" "Quoted argv cannot share an unquoted splitting region")
      let prefix = compact [value | ScalarPiece _ value <- before]
          suffix = compact [value | ScalarPiece _ value <- after]
          forceField = not (null before && null after)
      pure (case splice of ArrayPiece name -> P.QuotedArray name prefix suffix forceField; _ -> P.QuotedArguments prefix suffix forceField)
    _ -> reject token "argv-products" "Multiple argv splices require an explicit product plan"
  where
    isSplit (ScalarPiece split _) = split
    isSplit ArgvPiece = False
    isSplit (ArrayPiece _) = False
    isSplit (GlobPiece _) = False
    isGlob (GlobPiece _) = True
    isGlob _ = False
    isArgv ArgvPiece = True
    isArgv (ArrayPiece _) = True
    isArgv _ = False

wordPieces :: ChildNormalizer scope -> Token -> Normalize scope [Piece]
wordPieces child = \case
  T_Glob _ value -> pure [GlobPiece (toText value)]
  T_DoubleQuoted _ [] -> pure [ScalarPiece False (P.Literal "")]
  T_DoubleQuoted _ parts -> concat <$> traverse quotedPiece parts
  token@(T_DollarBraced _ _ inner) -> do
    if parameterText inner == Just "@" then reject token "unquoted-argv" "Unquoted argv needs per-argument field splitting" else (: []) . ScalarPiece True <$> normalizeScalar child token
  token@(T_DollarExpansion {}) -> (: []) . ScalarPiece True <$> normalizeScalar child token
  token -> (: []) . ScalarPiece False <$> normalizeScalar child token
  where
    quotedPiece (T_DollarBraced _ _ inner) | parameterText inner == Just "@" = pure [ArgvPiece]
    quotedPiece token@(T_DollarBraced _ _ inner)
      | Just name <- parameterText inner >>= T.stripSuffix "[@]" >>= rightToMaybe . sourceName = readableArray token name >> pure [ArrayPiece name]
    quotedPiece token = (: []) . ScalarPiece False <$> normalizeScalarIn child True token

normalizeScalar :: ChildNormalizer scope -> Token -> Normalize scope P.Scalar
normalizeScalar child = normalizeScalarIn child False

normalizeScalarIn :: ChildNormalizer scope -> Bool -> Token -> Normalize scope P.Scalar
normalizeScalarIn child quoted token = case token of
  T_Literal _ value -> pure (P.Literal (toText value))
  T_SingleQuoted _ value -> pure (P.Literal (if quoted then "'" <> toText value <> "'" else toText value))
  T_DollarSingleQuoted _ value -> do
    darwin <- either (reject token "ansi-quoted-escape") pure (ansiBytes True value)
    linux <- either (reject token "ansi-quoted-escape") pure (ansiBytes False value)
    pure (if darwin /= linux then P.PlatformBytes darwin linux else either (const (P.ByteLiteral darwin)) P.Literal (decodeUtf8' darwin))
  T_NormalWord _ parts -> compact <$> traverse (normalizeScalarIn child quoted) parts
  T_DoubleQuoted _ parts -> compact <$> traverse (normalizeScalarIn child True) parts
  T_DollarBraced _ _ inner -> normalizeParameter child quoted token inner
  T_DollarExpansion _ body -> do
    evaluated <- gets nEvaluatedPrograms
    unless (null evaluated) (reject token "eval-substitution-diagnostic" "Eval command substitution needs exact nested warning source locations")
    P.Substitute <$> child token body
  T_DollarBracket {} -> do
    (site, expression, bindings) <- normalizeArithmetic token
    pure (P.ArithmeticValue site expression bindings)
  T_DollarArithmetic {} -> do
    (site, expression, bindings) <- normalizeArithmetic token
    pure (P.ArithmeticValue site expression bindings)
  _ -> reject token "word" ("No scalar semantics for " <> tokenKind token)

normalizeParameter :: ChildNormalizer scope -> Bool -> Token -> Token -> Normalize scope P.Scalar
normalizeParameter child quoted token inner = case parameterText inner of
  Just "?" -> pure P.LastStatus
  Just "!" -> requireSession token >> pure P.LastBackgroundPid
  Just "#" -> pure P.ArgumentCount
  Just name | Just index <- positional name -> pure (P.Positional index)
  Just spelling | Right name <- sourceName spelling -> do
    admitName token name
    readBinding token name
    array <- gets (`isArray` name)
    if array then arrayReadable token name >> pure (P.ArrayElement name 0) else pure (P.Variable name)
  Just spelling | Just name <- T.stripPrefix "#" spelling >>= T.stripSuffix "[@]" >>= rightToMaybe . sourceName -> readableArray token name >> pure (P.ArrayLength name)
  Just spelling | Just (name, index) <- indexedParameter spelling -> do
    readableArray token name
    pure (P.ArrayElement name index)
  _ -> do
    (spelling, suffix, remaining) <- case inner of
      T_NormalWord _ (T_Literal _ leading : rest) -> let (name, suffix) = T.span (\c -> isAlphaNum c || c == '_') (toText leading) in pure (name, suffix, rest)
      T_Literal _ leading -> let (name, suffix) = T.span (\c -> isAlphaNum c || c == '_') (toText leading) in pure (name, suffix, [])
      _ -> reject token "parameter" "Parameter operation needs a literal scalar name and operator"
    operand <- case positional spelling of
      Just index -> pure (PositionalOperand index)
      Nothing -> do
        name <- checkedName token spelling
        rejectArrayScalar token name
        readBinding token name
        pure (BindingOperand name)
    let target = case operand of PositionalOperand index -> P.Positional index; BindingOperand name -> P.Variable name
    case asum [(operator,) <$> T.stripPrefix operator suffix | operator <- [":=", ":-", ":+", "=", "-", "+"]] of
      Just (operator, literalPrefix) -> do
        before <- get
        alternative <- compact . (P.Literal literalPrefix :) <$> traverse (normalizeScalarIn child quoted) remaining
        after <- get
        put (joinFlow before after)
        let nullSensitive = T.isPrefixOf ":" operator
            assigning = T.isSuffixOf "=" operator
            alternate = T.isSuffixOf "+" operator
        case operand of
          PositionalOperand index -> do
            when assigning (reject token "positional-modifier" "Positional assignment cannot modify an ordinary scalar binding")
            pure ((if alternate then P.PositionalAlternate else P.PositionalDefault) index nullSensitive alternative)
          BindingOperand name -> do
            when assigning (modify' (assign (AssignScalar OrdinaryBinding name (ScalarFact Nothing False))))
            storage <- if assigning then storageFor token False name else pure P.Visible
            pure (if alternate then P.AlternateValue name nullSensitive alternative else P.DefaultValue storage name nullSensitive assigning alternative)
      Nothing ->
        case asum [(operation,) <$> T.stripPrefix operator suffix | (operator, operation) <- [("##", Operator.PrefixLong), ("#", Operator.PrefixShort), ("%%", Operator.SuffixLong), ("%", Operator.SuffixShort)]] of
          Just (operation, literalPrefix) -> P.ParameterPatternTransform operation target <$> normalizeTrimPattern child token literalPrefix remaining
          Nothing -> do
            literalTail <- maybe (reject token "parameter-pattern" "Parameter replacements must be literal") (pure . mconcat) (traverse parameterText remaining)
            case T.stripPrefix "/" (suffix <> literalTail) of
              Just replacementSpec -> do
                let (operation, spec) = maybe (Operator.ReplaceFirst, replacementSpec) (Operator.ReplaceAll,) (T.stripPrefix "/" replacementSpec)
                    (needle, tailValue) = T.breakOn "/" spec
                    replacement = fromMaybe "" (T.stripPrefix "/" tailValue)
                when (T.null needle || T.any (`elem` ['*', '?', '[', '\\', '#', '%']) needle || T.any (`elem` ['&', '\\']) replacement) (reject token "parameter-replacement" "Replacement requires a nonempty literal needle and literal replacement bytes")
                pure (P.ParameterTransform operation target needle replacement)
              Nothing -> reject token "parameter" "Parameter modifier has no admitted scalar operation"
  where
    positional :: Text -> Maybe Int
    positional name | T.all isDigit name, not (T.null name), Just index <- readMaybe (toString name), index > 0 = Just index
    positional _ = Nothing

-- | The parameter that a @${...}@ operator applies to.
data ParameterOperand = PositionalOperand Int | BindingOperand SourceName

-- | An array use names a binding that must be admitted before its shape counts.
readableArray :: Token -> SourceName -> Normalize scope ()
readableArray token name = admitName token name >> arrayReadable token name

-- Parameter trim syntax keeps source backslashes in literal AST fragments.
-- The runtime pattern tokenizer consumes them once; quotes instead protect the
-- enclosed fragment, independently of outer quotes around the expansion.
normalizeTrimPattern :: ChildNormalizer scope -> Token -> Text -> [Token] -> Normalize scope P.Pattern
normalizeTrimPattern child token leading rest = do
  prefix <- active token (P.Literal leading)
  P.MkPattern . (prefix <>) . concat <$> traverse fragment rest
  where
    fragment node = case node of
      T_NormalWord _ values -> concat <$> traverse fragment values
      T_Literal _ value -> active node (P.Literal (toText value))
      T_Glob _ value -> active node (P.Literal (toText value))
      T_ParamSubSpecialChar _ value -> active node (P.Literal (toText value))
      T_SingleQuoted _ value -> pure [P.LiteralPattern (P.Literal (toText value))]
      T_DoubleQuoted _ values -> (: []) . P.LiteralPattern . compact <$> traverse (normalizeScalarIn child True) values
      T_DollarSingleQuoted {} -> (: []) . P.LiteralPattern <$> normalizeScalar child node
      _ -> normalizeScalar child node >>= active node
    active node value = do
      flow <- get
      let safe = \case
            P.Literal literal -> not (T.any (`elem` ("()" :: String)) literal)
            P.Variable name -> maybe False (not . T.any (`elem` ("()" :: String))) (knownConstant flow name) || isNumeric flow name
            P.ArithmeticValue {} -> True
            P.ArgumentCount -> True
            P.LastStatus -> True
            P.Concat values -> all safe values
            _ -> False
      unless (safe value) (reject node "parameter-pattern" "Active trim patterns require a proof excluding extended-pattern syntax")
      pure [P.ActivePattern value]

normalizePattern :: ChildNormalizer scope -> Token -> Normalize scope P.Pattern
normalizePattern child token = P.MkPattern <$> patternParts token
  where
    patternParts node = case node of
      T_NormalWord _ parts -> concat <$> traverse patternParts parts
      T_DoubleQuoted _ parts -> traverse (fmap P.LiteralPattern . normalizeScalarIn child True) parts
      T_Glob _ value -> get >>= \before -> active before node (P.Literal (toText value))
      T_DollarBraced {} -> expanded node
      T_DollarExpansion {} -> expanded node
      _ -> (: []) . P.LiteralPattern <$> normalizeScalar child node
    expanded node = do
      before <- get
      value <- normalizeScalar child node
      active before node value
    active before node value = do
      unless
        (simpleValue before value)
        (reject node "pattern-envelope" "Active patterns require proven star/question-mark semantics; bracket, escape, and unknown patterns are excluded")
      pure [P.ActivePattern value]
    simpleValue :: Normalization scope -> P.Scalar -> Bool
    simpleValue before = \case
      P.Literal literal -> simplePattern literal
      P.Variable name -> simpleBinding before name
      P.DefaultValue _ name _ _ fallback -> simpleBinding before name && simpleValue before fallback
      P.ArithmeticValue {} -> True
      P.ArgumentCount -> True
      P.LastStatus -> True
      P.Concat parts -> all (simpleValue before) parts
      _ -> False
    simpleBinding before name = maybe False simplePattern (knownConstant before name) || isNumeric before name
    simplePattern = not . T.any (`elem` ("[\\" :: String))

data Piece = ScalarPiece Bool P.Scalar | ArgvPiece | ArrayPiece SourceName | GlobPiece Text

processToken :: Token -> Maybe Token
processToken value@T_ProcSub {} = Just value
processToken (T_NormalWord _ [value]) = processToken value
processToken _ = Nothing

-- Arithmetic operands are literals and proved numeric bindings, so evaluation
-- order and write facts are settled here without re-entering statements.
normalizeArithmetic :: Token -> Normalize scope (ArithmeticSource.ArithmeticSite, A.ArithmeticExpr SourceName, M.Map SourceName P.Storage)
normalizeArithmetic token = do
  (value, _, _) <- normalizeArithmeticRegion token
  pure value

normalizeArithmeticRegion :: Token -> Normalize scope ((ArithmeticSource.ArithmeticSite, A.ArithmeticExpr SourceName, M.Map SourceName P.Storage), Normalization scope, Bool)
normalizeArithmeticRegion token = do
  expression <- either (reject token "arithmetic-shape") pure (A.normalizeArithmetic token)
  source <- gets nDocument >>= maybe (reject token "arithmetic-source" "Exact arithmetic errors require the immutable original source document") pure
  origin <- gets nRuntimeOrigin
  positions <- gets (M.map (\(start, end) -> (start {posFile = toString origin}, end {posFile = toString origin})) . nPositions)
  commandLine <- gets nCommandLine
  site <- either (reject token "arithmetic-source") pure (ArithmeticSource.arithmeticSite commandLine source positions token expression)
  before <- get
  let constants name = if S.member name (writes expression) then Nothing else knownConstant before name
  validate expression
  success <- get
  let potentialFailure = mayFail (freezeConstants constants expression)
  when
    (potentialFailure && not (null (nEvaluatedPrograms before)))
    (reject token "eval-arithmetic-diagnostic" "Potential eval arithmetic errors need exact nested diagnostic source locations")
  when potentialFailure $ do
    after <- get
    -- A failed arithmetic command may continue its enclosing statement list.
    -- Writes after the failure are not definite; partial writes before it also
    -- prevent restoring an entry constant even when the final value agrees.
    put (forgetConstants (writes expression) (joinFlow before after))
  bindings <- M.fromList <$> traverse (\name -> (name,) <$> storageFor token False name) (S.toList (writes expression))
  pure ((site, freezeConstants constants expression, bindings), success, potentialFailure)
  where
    mayFail expression | isJust (A.constantValue expression) = False
    mayFail expression = case expression of
      A.ArithmeticLocated _ inner -> mayFail inner
      A.ArithmeticUnary _ inner -> mayFail inner
      A.ArithmeticBinary operator left right -> failingOperator operator right || mayFail left || mayFail right
      A.ArithmeticAssign _ operator right -> maybe False (`failingOperator` right) operator || mayFail right
      A.ArithmeticConditional predicate yes no -> any mayFail [predicate, yes, no]
      A.ArithmeticSequence expressions -> any mayFail expressions
      _ -> False
    failingOperator operator right = case operator of
      A.Divide -> maybe True (== 0) (A.constantValue right)
      A.Remainder -> maybe True (== 0) (A.constantValue right)
      A.Power -> maybe True (< 0) (A.constantValue right)
      _ -> False
    -- Freeze only reads whose binding is not written anywhere in this region.
    -- Source validation and error origins use the original operation tree.
    freezeConstants constants = \case
      A.ArithmeticLocated location inner -> A.ArithmeticLocated location (freezeConstants constants inner)
      original@(A.ArithmeticVariable (A.ReadBinding name)) -> maybe original A.ArithmeticLiteral (constants name >>= rightToMaybe . Integer.parseNumber . encodeUtf8)
      A.ArithmeticUnary operator inner -> A.ArithmeticUnary operator (freezeConstants constants inner)
      A.ArithmeticBinary operator left right -> A.ArithmeticBinary operator (freezeConstants constants left) (freezeConstants constants right)
      A.ArithmeticAssign name operator right -> A.ArithmeticAssign name operator (freezeConstants constants right)
      A.ArithmeticConditional predicate yes no -> A.ArithmeticConditional (freezeConstants constants predicate) (freezeConstants constants yes) (freezeConstants constants no)
      A.ArithmeticSequence expressions -> A.ArithmeticSequence (fmap (freezeConstants constants) expressions)
      other -> other
    readNumeric name = do
      rejectArrayScalar token name
      readBinding token name
      known <- gets (`isNumeric` name)
      unless known (reject token "arithmetic-binding" "Arithmetic variable values must be proven numeric, not runtime expression strings")
    written name = do
      admitName token name
      rejectArrayScalar token name
      modify' (assign (AssignScalar OrdinaryBinding name (ScalarFact Nothing True)))
    validate = \case
      A.ArithmeticLocated _ expression -> validate expression
      A.ArithmeticLiteral _ -> pure ()
      A.ArithmeticVariable A.ReadArgumentCount -> pure ()
      A.ArithmeticVariable (A.ReadBinding name) -> readNumeric name
      A.ArithmeticUnary _ expression -> validate expression
      A.ArithmeticBinary operator left right -> do
        validate left
        before <- get
        validate right
        when (operator `elem` [A.LogicalAnd, A.LogicalOr]) (get >>= put . joinFlow before)
      A.ArithmeticAssign name operator expression -> do
        when (isJust operator) (readNumeric name)
        validate expression
        written name
      A.ArithmeticUpdate _ _ name -> readNumeric name >> written name
      A.ArithmeticConditional predicate yes no -> do
        validate predicate
        before <- get
        validate yes
        firstBranch <- get
        put before
        validate no
        secondBranch <- get
        put (joinFlow firstBranch secondBranch)
      A.ArithmeticSequence expressions -> traverse_ validate expressions
    writes = \case
      A.ArithmeticLocated _ expression -> writes expression
      A.ArithmeticLiteral _ -> mempty
      A.ArithmeticVariable _ -> mempty
      A.ArithmeticUnary _ expression -> writes expression
      A.ArithmeticBinary _ left right -> writes left <> writes right
      A.ArithmeticAssign name _ expression -> S.insert name (writes expression)
      A.ArithmeticUpdate _ _ name -> S.singleton name
      A.ArithmeticConditional predicate yes no -> writes predicate <> writes yes <> writes no
      A.ArithmeticSequence expressions -> foldMap writes expressions
