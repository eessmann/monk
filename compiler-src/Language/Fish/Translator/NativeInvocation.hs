{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | Turn a primitive or arithmetic request into a value emission. A request's
-- contract supplies its native capability, Fish features and capture transport,
-- so a call site cannot use a native value without registering what it needs.
module Language.Fish.Translator.NativeInvocation
  ( invokePrimitive,
    captureNulFields,
    matchPattern,
    ArithmeticRequest (..),
    ArithmeticContext (..),
    invokeArithmetic,
  )
where

import Control.Monad.State.Strict (gets)
import Data.Map.Strict qualified as M
import Data.Text qualified as T
import Language.Bash.Arithmetic.Plan (ArithmeticExpr (..), ArithmeticOrigin (..), ArithmeticRead (..))
import Language.Bash.Arithmetic.Source (ArithmeticSite, arithmeticSiteMessages)
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Name (SourceName)
import Language.Bash.Plan.Operator qualified as Operator
import Language.Fish.DSL.Internal
import Language.Fish.Translator.ArithmeticPlan
import Language.Fish.Translator.Binding qualified as Binding
import Language.Fish.Translator.Boundary (helperNames)
import Language.Fish.Translator.Context
import Language.Fish.Translator.Emission (Emission, emit)
import Language.Fish.Translator.HelperRegistry qualified as Helpers
import Language.Fish.Translator.Primitive
import Language.Fish.Translator.Statement
import Monk.Runtime.Abi2 (CliOpcode (CliInteger))
import Monk.Translation.Types
import Prelude hiding (gets)

-- | Run a request and capture its output into a fresh block-local list, named
-- after the role. The emission's value is that list's identifier.
invokePrimitive :: (KnownPrimitive operation) => Identifier -> Emission (Primitive operation) -> Materialize scope (Emission Identifier)
invokePrimitive role request = do
  let contract = primitiveContract request
  registerPrimitive (contractRequirement contract)
  frame <- gets materialFrame
  temporary <- fresh role
  let capture primitive = case contractTransport contract of
        NulBlock -> captureNulFields temporary (primitiveStatement frame primitive)
        NulPipeline -> captureList temporary (Stmt (primitiveCommand frame primitive [splitNul]))
        PacketLines -> captureList temporary (primitiveStatement frame primitive)
  pure ((request >>= capture) $> temporary)

-- | The one registration that native values, matches and arithmetic share.
registerPrimitive :: PrimitiveRequirement -> Materialize scope ()
registerPrimitive requirement = do
  needNative (requiredOperation requirement) (requiredReason requirement)
  traverse_ (needProgram (RequiresFishFeature NulDelimitedCapture)) (requiredTransport requirement)

-- | Capture the NUL-delimited fields one statement writes, without a byte limit.
captureNulFields :: Identifier -> FishStatement -> Emission ()
captureNulFields name producer = captureList name (Stmt (Pipeline (MkFishJobPipeline False [] producer [splitNul])))

splitNul :: JobPipeCont
splitNul = PipeTo [] (builtin "string" [literalArg "split0"])

captureList :: Identifier -> FishStatement -> Emission ()
captureList name producer =
  emit
    [ assignList [SetLocal] name (ExprListLiteral []),
      Stmt (Begin (assign [SetLocal] "fish_read_limit" (ExprLiteral "0") :| [assignList [] name (ExprCommandSubst (producer :| []))]) [])
    ]

-- | Match a subject against a quote-aware byte pattern. The normalized envelope
-- permits active @*@ and @?@ only; literal fragments retain all bytes. Input
-- travels through a framed pipe rather than process argv, so large scalar
-- values do not hit ARG_MAX. The result statement reports the match as its
-- status. A pattern without active wildcards is a plain string comparison and
-- needs no native capability.
matchPattern :: PatternUse -> P.Pattern -> Materialize scope (FishExpr TStr -> [(Bool, FishExpr TStr)] -> FishStatement)
matchPattern use (P.MkPattern source) = do
  frame <- gets materialFrame
  if any active source
    then do
      registerPrimitive (matchRequirement use)
      pure (\subject parts -> primitiveStatement frame (MatchPattern subject parts))
    else pure (\subject parts -> builtin "test" [arg subject, literalArg "=", arg (foldl' ExprStringConcat (ExprLiteral "") (map snd parts))])
  where
    active = \case
      P.LiteralPattern _ -> False
      P.ActivePattern (P.Literal value) -> T.any (`elem` ['*', '?']) value
      P.ActivePattern _ -> True

-- | Where a failing operation is reported. Bash spells an arithmetic command's
-- diagnostic with a @((: @ prefix and its closing line, and an expansion's with
-- neither.
data ArithmeticContext = ArithmeticExpansion | ArithmeticInCommand

-- | A Bash integer expression to evaluate. Only a comparison may omit the
-- statements that run after a failed operation.
data ArithmeticRequest
  = -- | An expression with its source site, the storage of the variables it
    -- assigns, and the statements that follow its failure diagnostic.
    Evaluate ArithmeticContext ArithmeticSite (ArithmeticExpr SourceName) (M.Map SourceName P.Storage) [FishStatement]
  | -- | A @test@ or @[[@ comparison of two captured operands. It reports no
    -- failure because Bash has none here: normalization admits only proven integer
    -- operands, and comparing integers cannot fail. An operand such as
    -- @$((1/0))@ is its own 'Evaluate' request, which reports the error and
    -- leaves the shell before the comparison starts, as Bash does. Operands
    -- that Bash itself would reject while comparing (@[[ 1/0 -eq 1 ]]@,
    -- @[ abc -lt 1 ]@) never reach materialization. The one failure left is the
    -- native helper's own (@runtime-helper-failure@): the comparison drops its
    -- code without a diagnostic and leaves status 2.
    CompareIntegers Operator.NumericComparison Identifier Identifier

-- | Evaluate a request. The success statements receive the Bash status (0 for a
-- nonzero value) and run only if no operation failed; otherwise the diagnostic
-- and the request's failure statements run. The emission's value is the result.
invokeArithmetic :: ArithmeticRequest -> (FishExpr TStr -> [FishStatement]) -> Materialize scope (Emission (FishExpr TStr))
invokeArithmetic request success = case request of
  Evaluate context site expression bindings failure -> do
    frame <- gets materialFrame
    let actual = bindingSlot frame
        store name = Binding.writeBinding (Binding.bindingRuntime frame (actual name)) (M.findWithDefault P.Global name bindings)
    result <- evaluate (scalarVar . actual) store expression
    let check = ifStatements [testEquals (arithmeticError result) ""] (success (arithmeticStatus result)) (diagnostic context site result <> failure)
    pure (emit (arithmeticStatements result <> [check]) $> arithmeticValue result)
  CompareIntegers operator left right -> do
    let operand = ArithmeticVariable . ReadBinding
    result <- evaluate scalarVar (\name value -> [assign [] name value]) (ArithmeticBinary (Operator.comparisonArithmetic operator) (operand left) (operand right))
    pure (emit (arithmeticStatements result <> success (arithmeticStatus result)) $> arithmeticValue result)

-- | Emit the exact source diagnostic selected by the first failing operation.
diagnostic :: ArithmeticContext -> ArithmeticSite -> ArithmeticMaterialization -> [FishStatement]
diagnostic context site result =
  [ ifStatements
      [testEquals (arithmeticErrorOrigin result) (show tokenIdentity)]
      [ifStatements [testEquals (arithmeticError result) code] [report message] []]
      []
  | (MkArithmeticOrigin tokenIdentity, code, message) <- arithmeticSiteMessages inCommand site
  ]
  where
    inCommand = case context of ArithmeticExpansion -> False; ArithmeticInCommand -> True
    report message = builtin "printf" [literalArg "%s", literalArg message, RedirectVal (DuplicateRedirect 1 WriteTo 2)]

-- | Lower an expression with the given ways to read and write its names.
evaluate :: (name -> FishExpr TStr) -> (name -> FishExpr TStr -> [FishStatement]) -> ArithmeticExpr name -> Materialize scope ArithmeticMaterialization
evaluate getter setter expression = do
  prefix <- fresh "arithmetic"
  frame <- gets materialFrame
  let requirement = contractRequirement (primitiveContract (Proxy :: Proxy (Primitive CliInteger)))
      result = materializeArithmetic frame prefix getter setter expression
      native = not (null (arithmeticHelpers result))
  when native (registerPrimitive requirement)
  existing <- gets (Helpers.names . materialHelpers)
  registerHelpers [helper | helper <- arithmeticHelpers result, all (`notElem` existing) (helperNames [helper])]
  -- The helper's own native call is a second recorded use.
  when native (needOperation (requiredOperation requirement) (requiredReason requirement))
  pure result
