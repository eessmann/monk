{-# LANGUAGE DataKinds #-}

-- | The construction kit for compiler-owned Fish statements. Names arrive as
-- identifiers, frame slots or command names, already valid; 'Text' is only
-- literal argument data. These helpers never render or interpret syntax and do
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
    elementsBetween,
    countOf,
    countFrom,
    quotedCapture,

    -- * Commands
    builtin,
    external,
    externalPath,
    callFunction,
    assign,
    assignList,
    setCommand,
    setCommandWith,
    setElement,
    eraseVariable,
    eraseElements,
    variableNames,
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
    testNonempty,
    testCount,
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
elementsFrom name start = elementsBetween name (ExprNumLiteral start) Nothing

-- | The elements from an index to another, or to the end.
elementsBetween :: Identifier -> FishExpr TInt -> Maybe (FishExpr TInt) -> FishExpr (TList TStr)
elementsBetween name start end = ExprVariable (VarIndex name (IndexRange (Just start) end))

-- | The number of elements, as one quoted field.
countOf :: Identifier -> FishExpr TStr
countOf = quotedCapture . countFields . listVar

-- | The number of elements from an index to the end, as one quoted field.
countFrom :: Identifier -> Int -> FishExpr TStr
countFrom name = quotedCapture . countFields . elementsFrom name

countFields :: FishExpr (TList TStr) -> FishStatement
countFields fields = builtin "count" [arg fields]

quotedCapture :: FishStatement -> FishExpr TStr
quotedCapture statement = ExprQuotedCommandSubst (statement :| [])

builtin :: CommandName -> [ExprOrRedirect] -> FishStatement
builtin name arguments = Stmt (Decorated DecBuiltin (Command name arguments))

external :: CommandName -> [ExprOrRedirect] -> FishStatement
external name arguments = Stmt (Decorated DecCommand (Command name arguments))

-- | An external command whose path a variable holds.
externalPath :: Identifier -> [ExprOrRedirect] -> FishStatement
externalPath name arguments = Stmt (Decorated DecCommand (CommandExpr (variableExecutable name) arguments))

-- | An undecorated call, which reaches Fish functions.
callFunction :: CommandName -> [ExprOrRedirect] -> FishStatement
callFunction name arguments = Stmt (Command name arguments)

assign :: [SetFlag] -> Identifier -> FishExpr TStr -> FishStatement
assign flags name value = assignList flags name (ExprListLiteral [value])

assignList :: [SetFlag] -> Identifier -> FishExpr (TList TStr) -> FishStatement
assignList flags name value = Stmt (Decorated DecBuiltin (Set flags name value))

-- | A @set@ of any number of fields, written as an ordinary command. The
-- statistics count it as a statement, where 'assign' is an owned binding.
setCommand :: [Text] -> Identifier -> [ExprOrRedirect] -> FishStatement
setCommand flags name = setFlagged (map literalArg flags) (identifierText name)

-- | A 'setCommand' with one more flag, which the generated program selects.
setCommandWith :: [Text] -> FishExpr TStr -> Identifier -> [ExprOrRedirect] -> FishStatement
setCommandWith flags selected name = setFlagged (map literalArg flags <> [arg selected]) (identifierText name)

-- | A 'setCommand' of one element.
setElement :: [Text] -> Identifier -> Int -> [ExprOrRedirect] -> FishStatement
setElement flags name index = setFlagged (map literalArg flags) (elementText name index)

setFlagged :: [ExprOrRedirect] -> Text -> [ExprOrRedirect] -> FishStatement
setFlagged flags target values = builtin "set" (flags <> [literalArg target] <> values)

elementText :: Identifier -> Int -> Text
elementText name index = identifierText name <> "[" <> show index <> "]"

eraseVariable :: Identifier -> FishStatement
eraseVariable name = setCommand ["--erase"] name []

-- | Erase the elements between two indices, both included.
eraseElements :: Identifier -> Int -> Int -> FishStatement
eraseElements name start end = setFlagged [literalArg "--erase"] (identifierText name <> "[" <> show start <> ".." <> show end <> "]") []

-- | The names of every visible variable.
variableNames :: FishStatement
variableNames = builtin "set" [literalArg "--names"]

-- | Whether a variable exists under the given @set@ flags.
queryVariable :: [Text] -> Identifier -> FishStatement
queryVariable flags name = setCommand ("--query" : flags) name []

-- | Whether a variable has the given element.
queryElement :: [Text] -> Identifier -> Int -> FishStatement
queryElement flags name index = setElement ("--query" : flags) name index []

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

testNonempty :: FishExpr TStr -> FishStatement
testNonempty value = builtin "test" [literalArg "-n", arg value]

-- | Whether a list has exactly the given number of elements.
testCount :: Identifier -> Int -> FishStatement
testCount name expected = builtin "test" [arg (ExprCommandSubst (countFields (listVar name) :| [])), literalArg "=", literalArg (show expected)]
