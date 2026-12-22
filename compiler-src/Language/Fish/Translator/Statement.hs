{-# LANGUAGE DataKinds #-}

-- | The construction kit for compiler-owned Fish statements. Names arrive as
-- identifiers, frame slots or command names, already valid; 'Text' is literalArg
-- argument data only. These helpers never render or interpret syntax and do
-- not own semantic state.
module Language.Fish.Translator.Statement
  ( -- * Arguments and variable references
    arg,
    literalArg,
    nameArg,
    scalarVar,
    elementVar,
    listVar,
    elementsFrom,
    countOf,
    quotedCapture,

    -- * Commands
    builtin,
    external,
    callFunction,
    assign,
    assignList,
    queryVariable,
    queryElement,

    -- * Bodies and conditions
    bodyNE,
    jobOf,
    condition,
    asCommand,
    ifStatements,
    testEquals,
    testDiffers,
  )
where

import Data.List.NonEmpty qualified as NE
import Language.Fish.DSL.Internal

arg :: (Typeable t) => FishExpr t -> ExprOrRedirect
arg = ExprVal

literalArg :: Text -> ExprOrRedirect
literalArg = arg . ExprLiteral

-- | A variable's name as an argument, for builtins that take names.
nameArg :: Identifier -> ExprOrRedirect
nameArg = literalArg . identifierText

-- | One quoted field, including an unset or empty scalar.
scalarVar :: Identifier -> FishExpr TStr
scalarVar = ExprQuotedVariable . VarScalar

-- | One quoted element; a negative index counts from the end.
elementVar :: Identifier -> Int -> FishExpr TStr
elementVar name index = ExprQuotedVariable (VarIndex name (IndexSingle (ExprNumLiteral index)))

-- | Every element as its own field.
listVar :: Identifier -> FishExpr (TList TStr)
listVar = ExprVariable . VarAll

-- | The elements from an index to the end.
elementsFrom :: Identifier -> Int -> FishExpr (TList TStr)
elementsFrom name start = ExprVariable (VarIndex name (IndexRange (Just (ExprNumLiteral start)) Nothing))

-- | The number of elements, as one quoted field.
countOf :: Identifier -> FishExpr TStr
countOf name = quotedCapture (builtin "count" [arg (listVar name)])

quotedCapture :: FishStatement -> FishExpr TStr
quotedCapture statement = ExprQuotedCommandSubst (statement :| [])

builtin :: CommandName -> [ExprOrRedirect] -> FishStatement
builtin name arguments = Stmt (Decorated DecBuiltin (Command name arguments))

external :: CommandName -> [ExprOrRedirect] -> FishStatement
external name arguments = Stmt (Decorated DecCommand (Command name arguments))

-- | An undecorated call, which reaches Fish functions.
callFunction :: CommandName -> [ExprOrRedirect] -> FishStatement
callFunction name arguments = Stmt (Command name arguments)

assign :: [SetFlag] -> Identifier -> FishExpr TStr -> FishStatement
assign flags name value = assignList flags name (ExprListLiteral [value])

assignList :: [SetFlag] -> Identifier -> FishExpr (TList TStr) -> FishStatement
assignList flags name value = Stmt (Decorated DecBuiltin (Set flags name value))

-- | Whether a variable exists under the given @set@ flags.
queryVariable :: [Text] -> Identifier -> FishStatement
queryVariable flags name = builtin "set" (map literalArg ("--query" : flags) <> [nameArg name])

-- | Whether a variable has the given element.
queryElement :: [Text] -> Identifier -> Int -> FishStatement
queryElement flags name index = builtin "set" (map literalArg ("--query" : flags <> [identifierText name <> "[" <> show index <> "]"]))

bodyNE :: [FishStatement] -> NonEmpty FishStatement
bodyNE = fromMaybe (builtin "true" [] :| []) . NE.nonEmpty

jobOf :: FishStatement -> FishJobPipeline
jobOf statement = MkFishJobPipeline False [] statement []

condition :: [FishStatement] -> FishJobList
condition statements = MkFishJobList (MkFishJobConjunction Nothing (jobOf (asCommand statements)) [] :| [])

asCommand :: [FishStatement] -> FishStatement
asCommand [statement] = statement
asCommand statements = Stmt (Begin (bodyNE statements) [])

ifStatements :: [FishStatement] -> [FishStatement] -> [FishStatement] -> FishStatement
ifStatements predicate yes no = Stmt (If (condition predicate) (bodyNE yes) no [])

testEquals :: FishExpr TStr -> Text -> FishStatement
testEquals = testOperator "="

testDiffers :: FishExpr TStr -> Text -> FishStatement
testDiffers = testOperator "!="

testOperator :: Text -> FishExpr TStr -> Text -> FishStatement
testOperator operator value expected = builtin "test" [arg value, literalArg operator, literalArg expected]
