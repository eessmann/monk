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

data ArithmeticMaterialization = MkArithmeticMaterialization
  { arithmeticStatements :: [FishStatement],
    arithmeticValue :: FishExpr TStr,
    arithmeticStatus :: FishExpr TStr,
    arithmeticError :: FishExpr TStr,
    arithmeticErrorOrigin :: FishExpr TStr,
    -- | The integer helper, present exactly when an operation runs natively.
    arithmeticHelpers :: [FishStatement]
  }
  deriving stock (Eq, Show)

materializeArithmetic ::
  forall name.
  Frame ->
  Identifier ->
  (name -> FishExpr TStr) ->
  (name -> FishExpr TStr -> [FishStatement]) ->
  ArithmeticExpr name ->
  ArithmeticMaterialization
materializeArithmetic frame prefix getter setter expression
  | Just value <- constantValue expression =
      MkArithmeticMaterialization [] (ExprLiteral (show value)) (ExprLiteral (if value == 0 then "1" else "0")) (ExprLiteral "") (ExprLiteral "") []
  | otherwise = materialize
  where
    materialize =
      let ((statements, value), temporaryCount) = State.runState (lower Nothing (foldConstants expression)) 0
          initialization = [setCommand ["--local"] (temporary index) [arg (ExprLiteral "")] | index <- takeWhile (< temporaryCount) [0 ..]]
          status = prefix <> "_status"
          resultName = prefix <> "_result"
          finish = [guardSuccess [setCommand [] resultName [arg value], setCommand [] status [arg (ExprLiteral "0")], ifStatements [testEquals value "0"] [setCommand [] status [arg (ExprLiteral "1")]] []]]
       in MkArithmeticMaterialization
            { arithmeticStatements = setCommand ["--local"] errorName [arg (ExprLiteral "")] : setCommand ["--local"] originName [arg (ExprLiteral "")] : setCommand ["--local"] status [arg (ExprLiteral "2")] : setCommand ["--local"] resultName [arg (ExprLiteral "")] : initialization <> statements <> finish,
              arithmeticValue = scalarVar resultName,
              arithmeticStatus = scalarVar status,
              arithmeticError = scalarVar errorName,
              arithmeticErrorOrigin = scalarVar originName,
              arithmeticHelpers = [helperDefinition | temporaryCount > 0]
            }
    errorName = prefix <> "_error"
    originName = prefix <> "_error_origin"
    temporary = numberedIdentifier (prefix <> "_v")
    fresh = do
      index <- State.get
      State.put (index + 1)
      pure (temporary index)
    guardSuccess = ifStatements [testEquals (scalarVar errorName) ""] `flip` []
    retainOrigin origin = setCommand [] originName [arg (ExprLiteral (maybe "" (\(MkArithmeticOrigin tokenIdentity) -> show tokenIdentity) origin))]
    failure origin code = [setCommand [] errorName [arg (ExprLiteral code)], retainOrigin origin]
    operation :: Maybe ArithmeticOrigin -> Primitive.Primitive CliInteger -> Lowering ([FishStatement], FishExpr TStr)
    operation origin request = do
      valueName <- fresh
      packetName <- fresh
      let member = elementVar packetName
          capture = setCommand [] packetName [arg (ExprCommandSubst (callFunction (helperCommand frame IntegerHelper) (map argumentExpression (Primitive.primitiveFields request)) :| []))]
          accepted = ifStatements [testEquals (member 1) "ok"] [setCommand [] valueName [arg (member 2)]] [setCommand [] errorName [arg (member 3)], retainOrigin origin]
      pure ([guardSuccess [capture, ifStatements [testCount packetName 3] [accepted] (failure origin "runtime-helper-failure")]], scalarVar valueName)
    readName :: ArithmeticRead name -> FishExpr TStr
    readName = \case
      ReadBinding name -> getter name
      ReadArgumentCount -> countOf "argv"
    lower :: Maybe ArithmeticOrigin -> ArithmeticExpr name -> Lowering ([FishStatement], FishExpr TStr)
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
      ArithmeticVariable source -> pure ([], Primitive.PushInteger (readName source))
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
      ArithmeticVariable source -> operation origin (Primitive.ReadInteger (readName source))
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
        pure (before <> [guardSuccess (setter name result)], result)
      ArithmeticAssign name (Just operator) right -> do
        (beforeLeft, leftValue) <- lower origin (ArithmeticVariable (ReadBinding name))
        (beforeRight, rightValue) <- lower origin right
        (after, result) <- operation origin (Primitive.BinaryInteger operator leftValue rightValue)
        pure (beforeLeft <> beforeRight <> after <> [guardSuccess (setter name result)], result)
      ArithmeticUpdate position direction name -> do
        (before, oldValue) <- lower origin (ArithmeticVariable (ReadBinding name))
        (after, newValue) <- operation origin (Primitive.BinaryInteger (if direction == Increment then Add else Subtract) oldValue (ExprLiteral "1"))
        pure (before <> after <> [guardSuccess (setter name newValue)], if position == PrefixUpdate then newValue else oldValue)
      ArithmeticConditional predicate yes no -> do
        (before, conditionValue) <- lower origin predicate
        (yesStatements, yesValue) <- lower origin yes
        (noStatements, noValue) <- lower origin no
        result <- fresh
        let branch = ifStatements [testDiffers conditionValue "0"] (yesStatements <> [guardSuccess [setCommand [] result [arg yesValue]]]) (noStatements <> [guardSuccess [setCommand [] result [arg noValue]]])
        pure (before <> [guardSuccess [branch]], scalarVar result)
      ArithmeticSequence values -> do
        evaluated <- traverse (lower origin) values
        pure (concatMap fst (toList evaluated), snd (NE.last evaluated))
    lazyBinary origin truthy left right = do
      (beforeLeft, leftValue) <- lower origin left
      (beforeRight, rightValue) <- lower origin right
      result <- fresh
      let shortValue = if truthy then "1" else "0"
          continue = beforeRight <> [guardSuccess [setCommand [] result [arg (ExprLiteral "0")], ifStatements [testDiffers rightValue "0"] [setCommand [] result [arg (ExprLiteral "1")]] []]]
          shortCondition = (if truthy then testDiffers else testEquals) leftValue "0"
      pure (beforeLeft <> [guardSuccess [ifStatements [shortCondition] [setCommand [] result [arg (ExprLiteral shortValue)]] continue]], scalarVar result)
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

-- | Lowering allocates numbered temporaries.
type Lowering = State.State Word

wrapInteger :: Integer -> Integer
wrapInteger = Integer.wrap

-- Only successful closed operations are folded. Failed operations keep their
-- original origin and remain in the runtime error/control region.
foldConstants :: ArithmeticExpr name -> ArithmeticExpr name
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

pureCost :: ArithmeticExpr name -> Maybe Int
pureCost = \case
  ArithmeticLocated _ inner -> pureCost inner
  ArithmeticLiteral _ -> Just 0
  ArithmeticVariable _ -> Just 0
  ArithmeticUnary _ inner -> (1 +) <$> pureCost inner
  ArithmeticBinary operator left right
    | operator `notElem` [Divide, Remainder, Power, LogicalAnd, LogicalOr] -> (\a b -> 1 + a + b) <$> pureCost left <*> pureCost right
  _ -> Nothing
