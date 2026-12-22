{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Language.Bash.Plan.Normalize.Commands
  ( resolveHead,
    normalizeFunctionCall,
    normalizeAssignment,
    normalizeLocal,
    normalizeExport,
    normalizeReadonly,
    normalizeUnset,
    normalizeRead,
    normalizeDirectory,
    normalizeCondition,
    normalizeFixedTest,
    normalizeSet,
    normalizeShift,
    normalizeWait,
    normalizeReturn,
    normalizeExit,
    safeBuiltin,
    unsupportedBuiltins,
    validatePrintf,
  )
where

import Control.Monad.State.Strict (get, gets, put)
import Data.Char (isDigit, isHexDigit, isOctDigit)
import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Directory qualified as Directory
import Language.Bash.Plan.Effects qualified as Effects
import Language.Bash.Plan.Facts (DenseLength (..))
import Language.Bash.Plan.Name (CallName, SourceName, callNameText, sourceNameText)
import Language.Bash.Plan.Normalize.Context
import Language.Bash.Plan.Normalize.Control qualified as Control
import Language.Bash.Plan.Normalize.Expansion qualified as Expansion
import Language.Bash.Plan.Normalize.Literal
import Language.Bash.Plan.Normalize.State
import Language.Bash.Plan.Operator qualified as Operator
import Monk.Translation.Types
import ShellCheck.AST
import ShellCheck.ASTLib (getLiteralString)
import Prelude hiding (get, gets, identity, local, put)

-- | Call an owned or imported function. Argument words are normalized first;
-- the call then reads the function's facts, which no argument can change.
normalizeFunctionCall :: ChildNormalizer scope -> Token -> Text -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeFunctionCall child token name arguments = do
  active <- gets nFunction
  descriptors <- gets nDescriptors
  writable <- gets nWritableDescriptors
  unless (descriptors == S.fromList [0, 1, 2] && S.fromList [1, 2] `S.isSubsetOf` writable) (reject token "call-descriptor-context" "Function invocation requires its admitted open standard descriptor context")
  when (Just name == active) (reject token "recursion" "Recursive calls are outside the finite initial call envelope")
  cfg <- gets nConfig
  localDefinition <- gets (`isLocalFunction` name)
  current <- gets (`dependenciesCurrent` name)
  unless current (reject token "call-binding-context" "A function dependency was redefined after this body was normalized")
  initializedLocals <- gets localsInitialized
  imports <- gets nImports
  when
    (not localDefinition && not initializedLocals)
    (reject token "import-unset-environment" "Imported functions cannot observe an uninitialized local environment fallback")
  let imported = M.lookup name (callerFunctions (callerContract cfg))
      -- The contract admits only declared variables as function writes.
      importedWrites = S.filter (\variable -> maybe False (S.member (sourceNameText variable) . functionWrites) imported) imports
      target
        | localDefinition = name
        | otherwise = maybe name functionTarget imported
      importedDirectoryEffects = M.findWithDefault noDirectoryPermissions name (callerFunctionDirectories (callerContract cfg))
  command <- checkedFunctionCommand token target
  wordsValue <- Expansion.normalizeWords child arguments
  modify' (invalidate (AfterFunctionCall name (CallEffects importedWrites importedDirectoryEffects)))
  pure (P.Invoke (P.Function command) wordsValue)

normalizeReadonly :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeReadonly child token arguments = do
  cfg <- gets nConfig
  unless
    (allowsApproximation cfg ReadonlyUnchecked)
    (reject token "readonly" "Readonly enforcement requires the named readonly-unchecked approximation")
  when
    (entryMode cfg == Sourceable)
    (reject token "readonly-caller" "Readonly caller binding attributes cannot be approximated by this sourceable contract")
  unless (length arguments == 1) (reject token "readonly-form" "Readonly approximation admits one explicit assignment; multiple operands need declaration expansion sequencing")
  values <- traverse (normalizeAssignment child False) arguments
  range <- runtimeTokenRange token
  pure (P.Approximate ReadonlyUnchecked [P.Statement range (P.AssignmentCommand True values)])

normalizeUnset :: Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeUnset token arguments = do
  names <- traverse (literalName token) arguments
  traverse_ (storageFor token False) names
  active <- gets nFunction
  unless (isNothing active) (reject token "unset-dynamic-local" "Function unset needs a modeled dynamic binding deletion")
  flow <- get
  when (any (isLocal flow) names) (reject token "unset-local" "Deleting local bindings requires explicit frame restoration")
  modify' (unsetBindings names)
  pure (P.Sequence [P.Statement Nothing (P.Erase nameValue) | nameValue <- names])

normalizeShift :: Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeShift token arguments = do
  control <- gets nControl
  target <-
    maybe
      (reject token "source-argv-mutation" "Shift requires an owned argv; literal sources need a provably nonempty effective argument list")
      pure
      (Control.shiftTarget control)
  count <- case traverse getLiteralString arguments of
    Just [] -> pure 1
    Just [literal]
      | not (null literal),
        all isDigit literal,
        Just value <- readMaybe literal :: Maybe Integer,
        value <= min (toInteger (maxBound :: Int)) (2 ^ (63 :: Int) - 1) ->
          pure (fromInteger value)
    _ -> reject token "shift-operand" "Shift requires one nonnegative literal count"
  pure (Control.shiftStatement target count)

normalizeWait :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeWait child token arguments = do
  requireSession token
  evaluated <- gets nEvaluatedPrograms
  unless (null evaluated) (reject token "eval-wait-diagnostic" "Eval wait needs exact nested diagnostic source locations")
  values <- Expansion.normalizeWords child (case arguments of marker : rest | getLiteralString marker == Just "--" -> rest; _ -> arguments)
  numeric <- gets isNumeric
  let pidScalar = \case
        P.LastBackgroundPid -> True
        P.Literal value -> T.all isDigit value
        P.Variable bindingName -> numeric bindingName
        P.ArithmeticValue {} -> True
        P.ArgumentCount -> True
        P.LastStatus -> True
        _ -> False
      pidWord = \case P.OneField value -> pidScalar value; P.SplitFields value -> pidScalar value; _ -> False
  unless (all pidWord values) (reject token "wait-operand" "Wait operands require proved numeric PID values; job specs and options are outside this envelope")
  pure (P.Wait values)

normalizeReturn :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeReturn child token arguments = do
  control <- gets nControl
  target <- maybe (reject token "return-context" "Return requires an owned function or source boundary") pure (Control.returnTarget control)
  value <- statusOperand child token arguments
  when (Control.returnsFromSource target) $ modify' recordSourceReturn
  pure (Control.returnStatement target value)

normalizeExit :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeExit child token arguments = P.Exit <$> statusOperand child token arguments

statusOperand :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope (Maybe P.Scalar)
statusOperand _ _ [] = pure Nothing
statusOperand child token [value] = do
  scalar <- Expansion.normalizeScalar child value
  constant <- gets knownConstant
  let literal text = case readMaybe (toString text) :: Maybe Integer of
        Just number | show number == text, number >= negate (2 ^ (63 :: Int)), number < 2 ^ (63 :: Int) -> pure (Just (P.Literal (show (number `mod` 256))))
        _ -> reject token "status-argument" "Status operands require canonical signed-64-bit decimal data"
  case scalar of
    P.Literal text -> literal text
    P.Variable name | Just text <- constant name -> literal text
    P.LastStatus -> pure (Just scalar)
    _ -> reject token "status-argument" "A status operand needs a proven bounded decimal value or the previous status"
statusOperand _ token _ = reject token "status-argument" "Exit and return accept at most one status argument"

normalizeLocal :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeLocal child token arguments = do
  direct <- gets nDirect
  active <- gets nFunction
  sourced <- gets (Control.inSource . nControl)
  when sourced (reject token "source-local-context" "A sourced local declaration needs its caller function's declaration scope")
  unless
    (direct && isJust active)
    (reject token "local-context" "Local bindings require a direct function-body declaration")
  normalizeDeclarations child True token arguments

normalizeExport :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeExport child = normalizeDeclarations child False

normalizeDeclarations :: ChildNormalizer scope -> Bool -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeDeclarations child local parent operands = do
  when (null operands) (reject parent "declaration-inspection" "Declaration inspection requires an explicit binding operation")
  -- Expansions observe the command-entry binding scope, with expansion effects
  -- sequenced, before any declaration installs its destination.
  values <- forM operands $ \operand -> do
    (name, value) <- case operand of
      T_Assignment _ Assign spelling [] value -> (,Just value) <$> checkedName operand (toText spelling)
      _ -> (,Nothing) <$> literalName parent operand
    rejectArrayScalar operand name
    when (not local && name == "IFS") (reject operand "export-ifs" "Exported IFS requires an explicit source environment alias")
    storage <- storageFor operand local name
    scalar <- traverse (Expansion.normalizeScalar child) value
    cfg <- gets nConfig
    flow <- get
    when
      (not local && entryMode cfg == Sourceable && isNothing scalar && not (isInitialized flow name || isLocal flow name))
      (reject operand "export-unset-caller" "Exporting an unset caller binding requires a persistent caller attribute contract")
    pure (name, storage, scalar)
  declarations <- forM values $ \(name, storage, value) -> do
    existing <- gets (`isLocal` name)
    let freshLocal = local && not existing
        locality = if local then LocalBinding else OrdinaryBinding
    modify' . assign $ case value of
      Just scalar -> AssignScalar locality name (ScalarFact (scalarLiteral scalar) (numericScalar scalar))
      Nothing | freshLocal -> DeclareUnsetLocal name
      Nothing -> DeclareAttribute locality name
    pure (if local then P.DeclareLocal freshLocal name value else P.DeclareExport storage name value)
  pure (P.DeclarationCommand declarations)

-- A write is proved only after its RHS has established the current facts.
updateArray :: Token -> SourceName -> DenseWrite -> Normalize scope ()
updateArray token name write = do
  flow <- get
  case updateDense name write flow of
    Left UnprovedShape -> reject token "array-shape" "An indexed array requires a proved dense owned shape"
    Left SparseWrite -> reject token "array-sparse-write" "Indexed assignment cannot create a sparse array"
    Right updated -> put updated

literalArrayIndex :: Token -> Normalize scope Int
literalArrayIndex token = case token of
  TA_Sequence _ [value] -> literalArrayIndex value
  TA_Expansion _ [value] -> literalArrayIndex value
  T_Literal _ value -> maybe invalid pure (decimalIndex (toText value))
  _ -> invalid
  where
    invalid = reject token "array-index" "Indexed array writes require a nonnegative decimal literal index"

normalizeAssignment :: ChildNormalizer scope -> Bool -> Token -> Normalize scope (P.Statement scope)
normalizeAssignment child local token = do
  node <- case token of
    T_Assignment _ operation rawName [] (T_Array _ elements) -> do
      arrayContext token
      name <- checkedName token (toText rawName)
      storage <- arrayStorage token local name
      wordsValue <- Expansion.normalizeWords child elements
      unless (all (\case P.OneField _ -> True; _ -> False) wordsValue) (reject token "array-construction-cardinality" "Dense array construction currently needs one field per element")
      if operation == Append
        then updateArray token name (AppendElements (fromIntegral (length wordsValue)))
        else modify' (assign (AssignDenseArray name (KnownLength (fromIntegral (length wordsValue)))))
      pure ((if operation == Append then P.AppendArray else P.AssignArray) storage name wordsValue)
    T_Assignment _ Assign rawName [index] value -> do
      arrayContext token
      name <- checkedName token (toText rawName)
      storage <- arrayStorage token local name
      offset <- literalArrayIndex index
      scalar <- Expansion.normalizeScalar child value
      updateArray token name (WriteElement offset)
      pure (P.AssignArrayElement storage name offset scalar)
    _ -> do
      (spelling, value, appendValue) <- case token of
        T_Assignment _ Assign name [] value -> pure (toText name, value, False)
        T_Assignment _ Append name [] value -> pure (toText name, value, True)
        _ | local, isJust (getLiteralString token) -> reject token "unset-local-declaration" "Bare local declarations require an unset binding with owned scope lifetime"
        _ -> reject token "assignment-shape" "Assignment has no proved scalar or dense indexed storage plan"
      name <- checkedName token spelling
      array <- gets (`isArray` name)
      if array
        then do
          when appendValue (reject token "array-scalar-append" "Appending to element zero requires a separate array element update")
          arrayContext token
          storage <- arrayStorage token local name
          scalar <- Expansion.normalizeScalar child value
          updateArray token name (WriteElement 0)
          pure (P.AssignArrayElement storage name 0 scalar)
        else do
          rhs <- Expansion.normalizeScalar child value
          when appendValue (readBinding token name)
          let valuePlan = if appendValue then P.AppendValue name rhs else rhs
          storage <- storageFor token local name
          modify' (assign (AssignScalar (if local then LocalBinding else OrdinaryBinding) name (ScalarFact (scalarLiteral valuePlan) (numericScalar valuePlan))))
          pure (P.Assign storage name valuePlan)
  range <- runtimeTokenRange token
  pure (P.Statement range node)

resolveHead :: ChildNormalizer scope -> Token -> Normalize scope Text
resolveHead child token = case getLiteralString token of
  Just name -> checkedCommand token (toText name) >> pure (toText name)
  Nothing -> do
    scalar <- Expansion.normalizeScalar child token
    constant <- gets knownConstant
    case scalar of
      P.Variable name | Just value <- constant name -> checkedCommand token value >> pure value
      _ -> reject token "dynamic-command" "The command head has no single proven binding"

normalizeCondition :: ChildNormalizer scope -> Token -> Normalize scope (P.StatementNode scope)
normalizeCondition child token = case token of
  TC_Nullary _ SingleBracket value -> normalizeFixedTest child token "test" [value]
  TC_Unary _ SingleBracket "!" value -> P.Negate . P.Statement Nothing <$> normalizeCondition child value
  TC_Unary _ SingleBracket operator value -> normalizeFixedTest child token "test" [T_NormalWord (getId token) [T_Literal (getId token) operator], value]
  TC_Binary _ SingleBracket operator left right -> normalizeFixedTest child token "test" [left, T_NormalWord (getId token) [T_Literal (getId token) operator], right]
  TC_Group _ DoubleBracket inner -> normalizeCondition child inner
  TC_And _ DoubleBracket "&&" left right -> lazyCondition P.And left right
  TC_Or _ DoubleBracket "||" left right -> lazyCondition P.Or left right
  TC_Unary _ DoubleBracket "!" value -> P.Negate . P.Statement Nothing <$> normalizeCondition child value
  TC_Nullary _ _ value -> P.Invoke (P.Builtin "test") . (P.OneField (P.Literal "-n") :) . (: []) . P.OneField <$> Expansion.normalizeScalar child value
  TC_Unary _ _ operator value
    | toText operator `elem` ["-n", "-z", "-e", "-f", "-d", "-r", "-w", "-x"] ->
        P.Invoke (P.Builtin "test") . (P.OneField (P.Literal (toText operator)) :) . (: []) . P.OneField <$> Expansion.normalizeScalar child value
  TC_Binary _ _ operator left right
    | toText operator `elem` ["=", "==", "!="] ->
        P.PatternCondition (operator == "!=") <$> Expansion.normalizeScalar child left <*> Expansion.normalizePattern child right
  TC_Binary _ _ operator left right | Just comparison <- Operator.parseNumericComparison (toText operator) -> do
    a <- Expansion.normalizeScalar child left
    b <- Expansion.normalizeScalar child right
    known <- gets isNumeric
    let valid = \case
          P.Literal value -> numericLiteral value
          P.Variable name -> known name
          P.LastStatus -> True
          P.ArgumentCount -> True
          P.ArithmeticValue {} -> True
          _ -> False
    unless
      (valid a && valid b)
      (reject token "arithmetic-comparison" "Numeric comparison operands must be proven integer data, not runtime expression strings")
    constant <- gets knownConstant
    pure (freezeComparison constant comparison a b)
  _ -> reject token "condition" "Condition operators require exact operand and pattern semantics"
  where
    lazyCondition constructor left right = do
      leftValue <- normalizeCondition child left
      before <- get
      rightValue <- normalizeCondition child right
      after <- get
      put (joinFlow before after)
      pure (constructor (P.Statement Nothing leftValue) (P.Statement Nothing rightValue))

normalizeRead :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeRead child token arguments = do
  requireSession token
  evaluated <- gets nEvaluatedPrograms
  unless (null evaluated) (reject token "eval-read-diagnostic" "Eval read needs exact nested diagnostic source locations")
  (options, arrayTarget, names) <- parseOptions (P.ReadOptions False "\n" Nothing 0) Nothing arguments
  descriptors <- gets nDescriptors
  unless (S.member (P.readDescriptor options) descriptors) (reject token "read-descriptor" "Read requires an explicitly owned descriptor")
  target <- case arrayTarget of
    Just name -> do
      unless (null names) (reject token "read-array-operands" "Array reads currently require no additional scalar destinations")
      arrayContext token
      storage <- arrayStorage token False name
      modify' (assign (AssignDenseArray name DynamicLength))
      pure (P.ReadArray storage name)
    Nothing -> case names of
      [] -> P.ReadReply . fst <$> destination "REPLY"
      _ -> P.ReadScalars <$> traverse destination names
  pure (P.Read options target)
  where
    destination spelling = do
      name <- checkedName token spelling
      rejectArrayScalar token name
      storage <- storageFor token False name
      modify' (assign (AssignScalar OrdinaryBinding name (ScalarFact Nothing False)))
      pure (storage, name)
    literal operand = do
      scalar <- Expansion.normalizeScalar child operand
      maybe (reject operand "read-operand" "Read options and destination names require literal operands") pure (scalarLiteral scalar)
    parseOptions options arrayTarget [] = pure (options, arrayTarget, [])
    parseOptions options arrayTarget (operand : rest) = do
      spelling <- literal operand
      if spelling == "--"
        then (options,arrayTarget,) <$> traverse literal rest
        else case T.stripPrefix "-" spelling of
          Just flags | not (T.null flags) -> parseFlags options arrayTarget (T.unpack flags) rest
          _ -> (options,arrayTarget,) <$> traverse literal (operand : rest)
    parseFlags options arrayTarget [] rest = parseOptions options arrayTarget rest
    parseFlags options arrayTarget ('r' : flags) rest = parseFlags options {P.readRaw = True} arrayTarget flags rest
    parseFlags options arrayTarget (flag : flags) rest
      | flag `elem` ("duna" :: String) = do
          (value, remaining) <-
            if null flags
              then case rest of
                operand : tailTokens -> (,tailTokens) <$> literal operand
                [] -> reject token "read-option-argument" "Read option is missing its literal operand"
              else pure (toText flags, rest)
          case flag of
            'd' -> parseOptions options {P.readDelimiter = value} arrayTarget remaining
            'u' -> do
              descriptor <- descriptorNumber token value
              parseOptions options {P.readDescriptor = descriptor} arrayTarget remaining
            'n' -> do
              count <- maybe (reject token "read-count" "Read character counts require a bounded nonnegative decimal literal") pure (decimalIndex value)
              parseOptions options {P.readCount = Just count} arrayTarget remaining
            _ -> checkedName token value >>= \name -> parseOptions options (Just name) remaining
    parseFlags _ _ _ _ = reject token "read-option" "Read admits only literal -r, -d, -n, -u and -a options"

normalizeDirectory :: ChildNormalizer scope -> Token -> Text -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeDirectory child token command operands = do
  cfg <- gets nConfig
  unless (stableDirectoryEnabled cfg) (reject token "directory-contract" "Directory operations require the stable directory contract")
  arguments <- Expansion.normalizeWords child operands
  constant <- gets knownConstant
  directoryFacts <- gets nDirectoryFacts
  let known = \case
        P.Literal text -> Just text
        P.Variable name -> constant name
        P.Concat parts -> T.concat <$> traverse known parts
        _ -> Nothing
      literalWord = \case P.OneField value -> known value; _ -> Nothing
  values <- maybe (reject token "directory-path" "Directory operands require one proved ordinary path") pure (traverse literalWord arguments)
  operation <- case (command, values) of
    ("pwd", []) -> pure (Directory.PrintDirectory False)
    ("pwd", ["-L"]) -> pure (Directory.PrintDirectory False)
    ("pwd", ["-P"]) -> pure (Directory.PrintDirectory True)
    ("popd", []) -> pure Directory.PopDirectory
    ("pushd", [path]) -> Directory.PushDirectory <$> proved path
    ("cd", ["-"]) | Directory.directoryPreviousProved directoryFacts -> pure Directory.ChangePreviousDirectory
    ("cd", ["-"]) -> case constant "OLDPWD" of
      Just path | Directory.proveDirectoryPath path -> pure Directory.ChangePreviousDirectory
      _ -> reject token "directory-oldpwd" "cd - requires a proved ordinary OLDPWD path"
    ("cd", [path]) | not (T.isPrefixOf "-" path) -> Directory.ChangeDirectory <$> proved path
    ("cd", ["--", path]) -> Directory.ChangeDirectory <$> proved path
    ("cd", ["-L", path]) -> Directory.ChangeDirectory <$> proved path
    ("cd", ["-L", "--", path]) -> Directory.ChangeDirectory <$> proved path
    _ -> reject token "directory-form" "Directory options or implicit operands are outside the stable directory envelope"
  when (entryMode cfg == Sourceable) $
    unless
      (maybe False (`Directory.permitsDirectory` Directory.directoryPermissionsFor operation) (callerDirectory (callerContract cfg)))
      (reject token "directory-permission" "The caller contract does not grant this operation's cwd/PWD/OLDPWD/stack access")
  case operation of
    Directory.PrintDirectory _ -> pure ()
    _ -> modify' (recordDirectory (DirectoryChanged operation))
  pure (P.DirectoryOperation operation)
  where
    proved path = if Directory.proveDirectoryPath path then pure path else reject token "directory-path" "Directory path has interior parent cancellation or an unsupported shape"

-- | Builtins whose own semantics a call keeps.
safeBuiltins :: [CallName]
safeBuiltins = ["echo", "printf", "true", "false", ":", "test", "["]

safeBuiltin :: Text -> Maybe CallName
safeBuiltin name = find ((== name) . callNameText) safeBuiltins

unsupportedBuiltins :: [Text]
unsupportedBuiltins = ["read", "declare", "typeset", "readonly", "export", "shopt", "trap", "exec", "shift", "wait", "cd", "pushd", "popd", "enable", "hash", "alias", "unalias", "getopts", "readarray", "mapfile", "let", "caller", "jobs", "fg", "bg", "disown", "umask", "ulimit", "bind", "help", "history", "complete", "compgen", "compopt", "dirs", "fc", "kill", "logout", "pwd", "suspend", "times", "type"]

normalizeFixedTest :: ChildNormalizer scope -> Token -> Text -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeFixedTest child token name arguments = do
  operands <-
    if name == "["
      then case reverse arguments of
        end : rest | getLiteralString end == Just "]" -> pure (reverse rest)
        _ -> reject token "test-terminator" "Bracket test needs a literal closing bracket"
      else pure arguments
  wordsValue <- Expansion.normalizeWords child operands
  values <- forM wordsValue $ \case
    P.OneField scalar -> pure scalar
    _ -> reject token "test-cardinality" "Fixed-arity tests require one field per operand"
  fixed values
  where
    invoke values = P.Invoke (P.Builtin "test") (map P.OneField values)
    fixed [] = pure (P.Invoke (P.Builtin "false") [])
    fixed [value] = pure (invoke [P.Literal "-n", value])
    fixed [P.Literal "!", value] = P.Negate . P.Statement Nothing <$> fixed [value]
    fixed [P.Literal operator, value] | operator `elem` ["-n", "-z", "-e", "-f", "-d", "-r", "-w", "-x", "-s", "-L", "-h"] = pure (invoke [P.Literal operator, value])
    fixed [left, P.Literal operator, right]
      | operator `elem` ["=", "!="] = pure (invoke [left, P.Literal operator, right])
      | Just comparison <- Operator.parseNumericComparison operator = do
          constant <- gets knownConstant
          let canonical text = case readMaybe (toString text) :: Maybe Integer of
                Just value -> show value == text && value >= negate (2 ^ (63 :: Int)) && value < 2 ^ (63 :: Int)
                Nothing -> False
              admitted = \case
                P.Literal value -> canonical value
                P.Variable variable -> maybe False canonical (constant variable)
                P.ArithmeticValue {} -> True
                P.ArgumentCount -> True
                P.LastStatus -> True
                _ -> False
          unless (admitted left && admitted right) (reject token "test-number" "Numeric test requires proven canonical signed decimal data")
          pure (freezeComparison constant comparison left right)
    fixed (P.Literal "!" : values) | length values `elem` [2, 3] = P.Negate . P.Statement Nothing <$> fixed values
    fixed _ = reject token "test-operands" "Test requires an admitted fixed-arity operation"

validatePrintf :: Token -> [Token] -> Normalize scope ()
validatePrintf token arguments = case arguments of
  marker : remaining | getLiteralString marker == Just "--" -> validatePrintf token remaining
  formatToken : operands -> do
    formatValue <- maybe invalidFormat (pure . toText) (getLiteralString formatToken)
    when (T.isPrefixOf "-" formatValue) (reject token "printf-option" "Printf options require an owned builtin operation")
    conversions <- maybe invalidFormat pure (formatConversions formatValue)
    unless (null conversions) $ forM_ (zip [0 :: Int ..] operands) $ \(index, operand) ->
      when (listToMaybe (drop (index `mod` length conversions) conversions) == Just 'd') $ do
        literal <- maybe invalidNumber (pure . toText) (getLiteralString operand)
        unless (canonicalDecimal literal) invalidNumber
  [] -> reject token "printf-format" "Printf needs a format operand"
  where
    invalidFormat :: Normalize scope a
    invalidFormat = reject token "printf-format" "Printf requires a literal %s/%d/%% format with admitted byte escapes"
    invalidNumber :: Normalize scope a
    invalidNumber = reject token "printf-number" "Numeric printf requires literal canonical signed-64-bit decimal data"
    canonicalDecimal value = case readMaybe (toString value) :: Maybe Integer of
      Just number -> show number == value && number >= negate (2 ^ (63 :: Int)) && number < 2 ^ (63 :: Int)
      Nothing -> False
    formatConversions value = case T.uncons value of
      Nothing -> Just []
      Just ('%', rest) -> case T.uncons rest of
        Just ('%', remaining) -> formatConversions remaining
        Just (conversion, remaining) | conversion `elem` ("sd" :: String) -> (conversion :) <$> formatConversions remaining
        _ -> Nothing
      Just ('\\', rest) -> case T.uncons rest of
        Just (escape, remaining) | escape `elem` ("abefnrtv\\" :: String) -> formatConversions remaining
        Just (escape, remaining) | isOctDigit escape -> formatConversions (dropDigits 2 isOctDigit remaining)
        Just ('x', remaining) | Just (digit, _) <- T.uncons remaining, isHexDigit digit -> formatConversions (dropDigits 2 isHexDigit remaining)
        _ -> Nothing
      Just (_, remaining) -> formatConversions remaining
    dropDigits :: Int -> (Char -> Bool) -> Text -> Text
    dropDigits maximumCount predicate = go maximumCount
      where
        go 0 value = value
        go count value = case T.uncons value of
          Just (character, remaining) | predicate character -> go (count - 1) remaining
          _ -> value

normalizeSet :: ChildNormalizer scope -> Token -> [Token] -> Normalize scope (P.StatementNode scope)
normalizeSet child token arguments = case traverse getLiteralString arguments of
  Just ["-e"] -> setOption P.Errexit True
  Just ["+e"] -> setOption P.Errexit False
  Just ["-o", "pipefail"] -> setOption P.Pipefail True
  Just ["+o", "pipefail"] -> setOption P.Pipefail False
  _ -> case arguments of
    marker : rest | getLiteralString marker == Just "--" -> do
      control <- gets nControl
      target <- maybe (reject token "source-argv-mutation" "Source may not mutate the caller argv through a generated boundary") pure (Control.setArgumentsTarget control)
      P.SetArguments target <$> Expansion.normalizeWords child rest
    _ -> reject token "set-option" "Only explicit argv and errexit/pipefail option transitions are admitted"
  where
    setOption option enabled = do
      sourceable <- gets ((== Sourceable) . entryMode . nConfig)
      when sourceable (reject token "sourceable-option-effect" "Persistent caller option effects are not yet represented by the sourceable contract")
      pure (P.SetOption option enabled)

freezeComparison :: (SourceName -> Maybe Text) -> Operator.NumericComparison -> P.Scalar -> P.Scalar -> P.StatementNode scope
freezeComparison constant comparison left right =
  let writes = Effects.effectWrites (Effects.scalarEffects left <> Effects.scalarEffects right)
      freeze original@(P.Variable name) | S.notMember name writes = maybe original P.Literal (constant name)
      freeze value = value
   in P.NumericCondition comparison (freeze left) (freeze right)
