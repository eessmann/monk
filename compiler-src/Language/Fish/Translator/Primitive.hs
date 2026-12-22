{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RoleAnnotations #-}

-- | Complete framed requests for bounded byte and field primitives. Every
-- required operand is scalar; only the argv tail may contribute many fields.
module Language.Fish.Translator.Primitive
  ( Primitive (..),
    ExpansionMode (..),
    IntegerProgram (..),
    CaptureTransport (..),
    PrimitiveRequirement (..),
    PrimitiveContract (..),
    KnownPrimitive (..),
    PatternUse (..),
    matchRequirement,
    primitiveFields,
    primitiveOpcode,
    primitiveCommand,
    primitiveStatement,
  )
where

import Data.ByteString qualified as BS
import Data.Text qualified as T
import Language.Bash.Arithmetic.Plan (BinaryOperator, UnaryOperator, binaryOpcode, unaryOpcode)
import Language.Bash.Plan.Operator (PatternTrim (..), Replacement (..))
import Language.Fish.DSL.Argument
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Frame (Frame, NativeEntry (ThroughHelper), nativeCall)
import Language.Fish.Translator.Statement (builtin, literalArg)
import Monk.Runtime.Abi2
import Numeric (showHex)

data ExpansionMode = QuotedExpansion | LiteralExpansion | SplitExpansion

-- A postfix program is constructed as an expression tree, so the encoder
-- cannot emit a stack-underflowing sequence or a mismatched operation arity.
data IntegerProgram
  = PushInteger (FishExpr TStr)
  | ApplyUnary UnaryOperator IntegerProgram
  | ApplyBinary BinaryOperator IntegerProgram IntegerProgram

type role Primitive nominal

data Primitive (operation :: CliOpcode) where
  SplitFields :: FishExpr TStr -> FishExpr TStr -> Primitive CliSplit
  QuotedArguments :: FishExpr TStr -> FishExpr TStr -> Bool -> FishExpr (TList TStr) -> Primitive CliArgv
  PlatformBytes :: ByteString -> ByteString -> Primitive CliBytesPlatform
  ExpandFields :: FishExpr TStr -> [(ExpansionMode, FishExpr TStr)] -> Primitive CliExpansion
  MatchPattern :: FishExpr TStr -> [(Bool, FishExpr TStr)] -> Primitive CliPattern
  ReplacePattern :: Replacement -> FishExpr TStr -> Text -> Text -> Primitive CliPattern
  TrimPattern :: PatternTrim -> FishExpr TStr -> [(Bool, FishExpr TStr)] -> Primitive CliPatternParts
  ExpandPathname :: [(Bool, FishExpr TStr)] -> Primitive CliGlob
  ReadInteger :: FishExpr TStr -> Primitive CliInteger
  UnaryInteger :: UnaryOperator -> FishExpr TStr -> Primitive CliInteger
  BinaryInteger :: BinaryOperator -> FishExpr TStr -> FishExpr TStr -> Primitive CliInteger
  BatchInteger :: IntegerProgram -> Primitive CliInteger

-- | How a consumer reads the fields a request writes.
data CaptureTransport
  = -- | NUL-delimited fields, split after a block that runs the request.
    NulBlock
  | -- | The same bytes, split in the request's own pipeline.
    NulPipeline
  | -- | The three newline-delimited lines of an integer result packet.
    PacketLines

-- | What the generated Fish needs before it can run a request, with the
-- reasons it reports.
data PrimitiveRequirement = MkPrimitiveRequirement
  { requiredOperation :: NativeOperation,
    requiredReason :: Text,
    -- | An additional recorded use of the transport's Fish feature.
    requiredTransport :: Maybe Text
  }

-- | A request's requirement and how a consumer captures its fields.
data PrimitiveContract = MkPrimitiveContract
  { contractRequirement :: PrimitiveRequirement,
    contractTransport :: CaptureTransport
  }

-- | The operation index fixes the contract, so it is known while the operands
-- are still sealed in an emission. A primitive without a contract cannot be
-- invoked.
class KnownPrimitive (operation :: CliOpcode) where
  primitiveContract :: request (Primitive operation) -> PrimitiveContract

instance KnownPrimitive CliSplit where
  primitiveContract _ = MkPrimitiveContract (MkPrimitiveRequirement NativeSplit "Bash IFS field splitting" (Just "IFS field transport")) NulBlock

instance KnownPrimitive CliArgv where
  primitiveContract _ = MkPrimitiveContract (MkPrimitiveRequirement NativeArgv "Quoted argument prefix and suffix cardinality" (Just "Quoted argument field transport")) NulBlock

instance KnownPrimitive CliBytesPlatform where
  primitiveContract _ = MkPrimitiveContract (MkPrimitiveRequirement NativePlatformBytes "Platform-dependent Bash ANSI quoted bytes" Nothing) NulBlock

instance KnownPrimitive CliExpansion where
  primitiveContract _ = MkPrimitiveContract (MkPrimitiveRequirement NativeExpansion "Composed quote-aware splitting and pathname expansion" Nothing) NulBlock

instance KnownPrimitive CliPattern where
  primitiveContract _ = MkPrimitiveContract (MkPrimitiveRequirement NativePattern "Bounded byte parameter operation" (Just "Parameter byte transport")) NulBlock

instance KnownPrimitive CliPatternParts where
  primitiveContract _ = MkPrimitiveContract (MkPrimitiveRequirement NativePatternParts "Quote-aware byte parameter pattern" (Just "Parameter byte transport")) NulBlock

instance KnownPrimitive CliGlob where
  primitiveContract _ = MkPrimitiveContract (MkPrimitiveRequirement NativeGlob "Quote-aware pathname expansion" (Just "Pathname byte transport")) NulPipeline

instance KnownPrimitive CliInteger where
  primitiveContract _ = MkPrimitiveContract (MkPrimitiveRequirement NativeInteger "Bash signed-64-bit integer primitives" Nothing) PacketLines

-- | Where a pattern match decides control flow.
data PatternUse = CasePattern | ConditionPattern

-- | A match shares its opcode with replacement, but its status is its result
-- and nothing is captured. Its use fixes the reason it reports.
matchRequirement :: PatternUse -> PrimitiveRequirement
matchRequirement use = MkPrimitiveRequirement NativePattern reason Nothing
  where
    reason = case use of
      CasePattern -> "Lazy quote-aware case pattern"
      ConditionPattern -> "Quote-aware conditional byte pattern"

primitiveOpcode :: Primitive operation -> CliOpcode
primitiveOpcode = \case
  SplitFields {} -> CliSplit
  QuotedArguments {} -> CliArgv
  PlatformBytes {} -> CliBytesPlatform
  ExpandFields {} -> CliExpansion
  MatchPattern {} -> CliPattern
  ReplacePattern {} -> CliPattern
  TrimPattern {} -> CliPatternParts
  ExpandPathname {} -> CliGlob
  ReadInteger {} -> CliInteger
  UnaryInteger {} -> CliInteger
  BinaryInteger {} -> CliInteger
  BatchInteger {} -> CliInteger

primitiveFields :: Primitive operation -> [SomeArgument]
primitiveFields = \case
  SplitFields ifs value -> map scalar [ifs, value]
  QuotedArguments prefix suffix forceField values -> [scalar prefix, scalar suffix, literal (if forceField then "1" else "0"), SomeArgument (ListArgument values)]
  PlatformBytes darwin linux -> map (literal . hexBytes) [darwin, linux]
  ExpandFields ifs parts -> scalar ifs : concatMap expansionFields parts
  MatchPattern subject parts -> literal (toText (patternOpcodeName PatternMatch)) : scalar subject : patternFields parts
  ReplacePattern operation subject patternValue replacement ->
    [literal (toText (patternOpcodeName (case operation of ReplaceFirst -> PatternReplaceFirst; ReplaceAll -> PatternReplaceAll))), scalar subject, literal patternValue, literal replacement]
  TrimPattern operation subject parts ->
    literal (toText (patternOpcodeName (case operation of PrefixShort -> PatternTrimPrefixShort; PrefixLong -> PatternTrimPrefixLong; SuffixShort -> PatternTrimSuffixShort; SuffixLong -> PatternTrimSuffixLong))) : scalar subject : patternFields parts
  ExpandPathname parts -> patternFields parts
  ReadInteger value -> [integerOperation IntegerRead, scalar value]
  UnaryInteger operation value -> [integerOperation (unaryOpcode operation), scalar value]
  BinaryInteger operation left right -> [integerOperation (binaryOpcode operation), scalar left, scalar right]
  BatchInteger program -> integerOperation IntegerBatch : programFields program
  where
    integerOperation = literal . toText . integerOpcodeName
    programFields = \case
      PushInteger value -> [integerOperation IntegerPush, scalar value]
      ApplyUnary operation inner -> programFields inner <> [integerOperation (unaryOpcode operation)]
      ApplyBinary operation left right -> programFields left <> programFields right <> [integerOperation (binaryOpcode operation)]
    expansionFields (mode, value) = [literal (case mode of QuotedExpansion -> "q"; LiteralExpansion -> "l"; SplitExpansion -> "e"), scalar value]
    patternFields = concatMap (\(active, value) -> [literal (if active then "1" else "0"), scalar value])
    hexBytes = T.concat . map (\byte -> let digits = toText (showHex byte "") in T.justifyRight 2 '0' digits) . BS.unpack
    scalar = SomeArgument . ScalarArgument
    literal = scalar . ExprLiteral

primitiveCommand :: Frame -> Primitive operation -> [JobPipeCont] -> FishCommand Compound TStatus
primitiveCommand frame request continuations =
  Pipeline
    ( MkFishJobPipeline
        False
        []
        (builtin "printf" (literalArg "%s\\0" : map argumentExpression (primitiveFields request)))
        (PipeTo [] (nativeCall frame ThroughHelper (primitiveOpcode request) []) : continuations)
    )

primitiveStatement :: Frame -> Primitive operation -> FishStatement
primitiveStatement frame request = Stmt (primitiveCommand frame request [])
