{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | Materialize an integer operation tree through bounded native primitives.
-- Evaluation order and lazy branches remain structural Fish statements.
module Language.Fish.Translator.ArithmeticPlan
  ( ArithmeticMaterialization (..),
    materializeArithmetic,
  )
where

import Control.Monad.State.Strict qualified as State
import Data.List.NonEmpty qualified as NE
import Language.Bash.Arithmetic.Plan
import Language.Fish.DSL.Argument (argumentExpression)
import Language.Fish.DSL.Internal
import Language.Fish.DSL.Name (numberedIdentifier)
import Language.Fish.Translator.Frame (Frame, Helper (IntegerHelper), NativeEntry (ThroughHelper), helperCommand, helperName, nativeCall)
import Language.Fish.Translator.Primitive qualified as Primitive
import Language.Fish.Translator.Statement
import Monk.Runtime.Abi2 (CliOpcode (CliInteger))
import Monk.Runtime.Integer qualified as Integer
import Monk.Translation.Types (NativeOperation (NativeInteger), RuntimeRequirement, nativeRuntimeRequirement)

data ArithmeticMaterialization = MkArithmeticMaterialization
  { arithmeticStatements :: [FishStatement],
    arithmeticValue :: FishExpr TStr,
    arithmeticStatus :: FishExpr TStr,
    arithmeticError :: FishExpr TStr,
    arithmeticErrorOrigin :: FishExpr TStr,
    arithmeticHelpers :: [FishStatement],
    arithmeticRequirements :: [RuntimeRequirement]
  }
  deriving stock (Eq, Show)

materializeArithmetic ::
  Frame ->
  Identifier ->
  (Text -> Either Text (FishExpr TStr)) ->
  (Text -> FishExpr TStr -> Either Text [FishStatement]) ->
  ArithmeticExpr ->
  Either Text ArithmeticMaterialization
materializeArithmetic frame prefix getter setter expression
  | Just value <- constantValue expression =
      pure (MkArithmeticMaterialization [] (ExprLiteral (show value)) (ExprLiteral (if value == 0 then "1" else "0")) (ExprLiteral "") (ExprLiteral "") [] [])
  | otherwise = materialize
  where
    materialize = do
      ((statements, value), temporaryCount) <- State.runStateT (lower Nothing (foldConstants expression)) 0
      let initialization = [declare (temporary index) (ExprLiteral "") | index <- takeWhile (< temporaryCount) [0 ..]]
          status = prefix <> "_status"
          resultName = prefix <> "_result"
          finish = [guardSuccess [store resultName value, store status (ExprLiteral "0"), ifStatements [testEquals value "0"] [store status (ExprLiteral "1")] []]]
      pure
        MkArithmeticMaterialization
          { arithmeticStatements = declare errorName (ExprLiteral "") : declare originName (ExprLiteral "") : declare status (ExprLiteral "2") : declare resultName (ExprLiteral "") : initialization <> statements <> finish,
            arithmeticValue = scalarVar resultName,
            arithmeticStatus = scalarVar status,
            arithmeticError = scalarVar errorName,
            arithmeticErrorOrigin = scalarVar originName,
            arithmeticHelpers = [helperDefinition | temporaryCount > 0],
            arithmeticRequirements = [nativeRuntimeRequirement NativeInteger "Bash signed-64-bit integer primitives" | temporaryCount > 0]
          }
    errorName = prefix <> "_error"
    originName = prefix <> "_error_origin"
    temporary = numberedIdentifier (prefix <> "_v")
    fresh = do
      index <- State.get
      State.put (index + 1)
      pure (temporary index)
    guardSuccess = ifStatements [testEquals (scalarVar errorName) ""] `flip` []
    retainOrigin origin = store originName (ExprLiteral (maybe "" (\(MkArithmeticOrigin tokenIdentity) -> show tokenIdentity) origin))
    failure origin code = [store errorName (ExprLiteral code), retainOrigin origin]
    operation :: Maybe ArithmeticOrigin -> Primitive.Primitive CliInteger -> Lowering ([FishStatement], FishExpr TStr)
    operation origin request = do
      valueName <- fresh
      packetName <- fresh
      let member = elementVar packetName
          capture = builtin "set" [nameArg packetName, arg (ExprCommandSubst (callFunction (helperCommand frame IntegerHelper) (map argumentExpression (Primitive.primitiveFields request)) :| []))]
          validPacket = builtin "test" [arg (ExprCommandSubst (builtin "count" [arg (listVar packetName)] :| [])), literalArg "=", literalArg "3"]
          accepted = ifStatements [testEquals (member 1) "ok"] [store valueName (member 2)] [store errorName (member 3), retainOrigin origin]
      pure ([guardSuccess [capture, ifStatements [validPacket] [accepted] (failure origin "runtime-helper-failure")]], scalarVar valueName)
    lower :: Maybe ArithmeticOrigin -> ArithmeticExpr -> Lowering ([FishStatement], FishExpr TStr)
    lower origin candidate
      | Just count <- pureCost candidate,
        count >= 1 = do
          (before, frames) <- pureFrames origin candidate
          (after, result) <- operation origin (Primitive.BatchInteger frames)
          pure (before <> after, result)
      | otherwise = lowerNode origin candidate
    -- Admission proves numeric scalar reads (including unset-as-zero). The
    -- batch contains only total operations and no lazy or mutation boundary.
    pureFrames origin = \case
      ArithmeticLocated location inner -> pureFrames (Just location) inner
      ArithmeticLiteral value -> pure ([], Primitive.PushInteger (ExprLiteral (show (wrapInteger value))))
      ArithmeticVariable name -> do
        value <- lift (getter name)
        pure ([], Primitive.PushInteger value)
      ArithmeticUnary operator inner -> do
        (before, frames) <- pureFrames origin inner
        pure (before, Primitive.ApplyUnary operator frames)
      ArithmeticBinary operator left right -> do
        (beforeLeft, leftFrames) <- pureFrames origin left
        (beforeRight, rightFrames) <- pureFrames origin right
        pure (beforeLeft <> beforeRight, Primitive.ApplyBinary operator leftFrames rightFrames)
      value -> do
        (before, result) <- lower origin value
        pure (before, Primitive.PushInteger result)
    lowerNode origin = \case
      ArithmeticLocated location inner -> lower (Just location) inner
      ArithmeticLiteral value -> pure ([], ExprLiteral (show (wrapInteger value)))
      ArithmeticVariable name -> lift (getter name) >>= operation origin . Primitive.ReadInteger
      ArithmeticUnary operator inner -> do
        (before, value) <- lower origin inner
        (after, result) <- operation origin (Primitive.UnaryInteger operator value)
        pure (before <> after, result)
      ArithmeticBinary LogicalAnd left right -> lazyBinary origin False left right
      ArithmeticBinary LogicalOr left right -> lazyBinary origin True left right
      ArithmeticBinary operator left right -> do
        (beforeLeft, leftValue) <- lower origin left
        (beforeRight, rightValue) <- lower origin right
        (after, result) <- operation origin (Primitive.BinaryInteger operator leftValue rightValue)
        pure (beforeLeft <> beforeRight <> after, result)
      ArithmeticAssign name Nothing right -> do
        (before, result) <- lower origin right
        write <- lift (setter name result)
        pure (before <> [guardSuccess write], result)
      ArithmeticAssign name (Just operator) right -> do
        (beforeLeft, leftValue) <- lower origin (ArithmeticVariable name)
        (beforeRight, rightValue) <- lower origin right
        (after, result) <- operation origin (Primitive.BinaryInteger operator leftValue rightValue)
        write <- lift (setter name result)
        pure (beforeLeft <> beforeRight <> after <> [guardSuccess write], result)
      ArithmeticUpdate position direction name -> do
        (before, oldValue) <- lower origin (ArithmeticVariable name)
        (after, newValue) <- operation origin (Primitive.BinaryInteger (if direction == Increment then Add else Subtract) oldValue (ExprLiteral "1"))
        write <- lift (setter name newValue)
        pure (before <> after <> [guardSuccess write], if position == PrefixUpdate then newValue else oldValue)
      ArithmeticConditional predicate yes no -> do
        (before, conditionValue) <- lower origin predicate
        (yesStatements, yesValue) <- lower origin yes
        (noStatements, noValue) <- lower origin no
        result <- fresh
        let branch = ifStatements [testDiffers conditionValue "0"] (yesStatements <> [guardSuccess [store result yesValue]]) (noStatements <> [guardSuccess [store result noValue]])
        pure (before <> [guardSuccess [branch]], scalarVar result)
      ArithmeticSequence values -> do
        evaluated <- traverse (lower origin) values
        pure (concatMap fst (toList evaluated), snd (NE.last evaluated))
    lazyBinary origin truthy left right = do
      (beforeLeft, leftValue) <- lower origin left
      (beforeRight, rightValue) <- lower origin right
      result <- fresh
      let shortValue = if truthy then "1" else "0"
          continue = beforeRight <> [guardSuccess [store result (ExprLiteral "0"), ifStatements [testDiffers rightValue "0"] [store result (ExprLiteral "1")] []]]
          shortCondition = (if truthy then testDiffers else testEquals) leftValue "0"
      pure (beforeLeft <> [guardSuccess [ifStatements [shortCondition] [store result (ExprLiteral shortValue)] continue]], scalarVar result)
    helperDefinition =
      Stmt
        ( Function
            MkFishFunction
              { funcName = helperName frame IntegerHelper,
                funcFlags = [FuncUnknownFlag "--no-scope-shadowing"],
                funcParams = [],
                funcBody =
                  Stmt
                    ( Pipeline
                        ( MkFishJobPipeline
                            False
                            []
                            (builtin "printf" [literalArg "%s\\0", arg (listVar "argv")])
                            [PipeTo [] (nativeCall frame ThroughHelper CliInteger [])]
                        )
                    )
                    :| []
              }
        )

-- | Lowering allocates numbered temporaries and fails only on a binding name
-- the caller cannot resolve.
type Lowering = State.StateT Word (Either Text)

-- Operation temporaries are ordinary @set@ commands, so the statistics keep
-- counting them as statements and not as owned bindings.
declare :: Identifier -> FishExpr TStr -> FishStatement
declare name value = builtin "set" [literalArg "--local", nameArg name, arg value]

store :: Identifier -> FishExpr TStr -> FishStatement
store name value = builtin "set" [nameArg name, arg value]

wrapInteger :: Integer -> Integer
wrapInteger = Integer.wrap

-- Only successful closed operations are folded. Failed operations keep their
-- original origin and remain in the runtime error/control region.
foldConstants :: ArithmeticExpr -> ArithmeticExpr
foldConstants expression =
  let simplified = case expression of
        ArithmeticLocated origin inner -> ArithmeticLocated origin (foldConstants inner)
        ArithmeticUnary operator inner -> ArithmeticUnary operator (foldConstants inner)
        ArithmeticBinary operator left right -> ArithmeticBinary operator (foldConstants left) (foldConstants right)
        ArithmeticAssign name operator right -> ArithmeticAssign name operator (foldConstants right)
        ArithmeticConditional predicate yes no -> ArithmeticConditional (foldConstants predicate) (foldConstants yes) (foldConstants no)
        ArithmeticSequence values -> ArithmeticSequence (fmap foldConstants values)
        other -> other
   in maybe simplified ArithmeticLiteral (constantValue simplified)

pureCost :: ArithmeticExpr -> Maybe Int
pureCost = \case
  ArithmeticLocated _ inner -> pureCost inner
  ArithmeticLiteral _ -> Just 0
  ArithmeticVariable _ -> Just 0
  ArithmeticUnary _ inner -> (1 +) <$> pureCost inner
  ArithmeticBinary operator left right
    | operator `notElem` [Divide, Remainder, Power, LogicalAnd, LogicalOr] -> (\a b -> 1 + a + b) <$> pureCost left <*> pureCost right
  _ -> Nothing
