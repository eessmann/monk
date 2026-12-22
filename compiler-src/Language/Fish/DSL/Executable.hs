-- | Executable tokens cannot introduce Fish control grammar. Dynamic command
-- selection is restricted to a quoted scalar variable, never shell source or
-- a command substitution (which Fish rejects in command position).
module Language.Fish.DSL.Executable
  ( CommandName,
    commandName,
    commandNameText,
    OwnedName,
    ownedName,
    ownedIdentifier,
    ownedCommand,
    extendOwned,
    Executable,
    literalExecutable,
    variableExecutable,
    foldExecutable,
  )
where

import Data.Text qualified as T
import Language.Fish.DSL.Name (Identifier, identifier, identifierText)

newtype CommandName = CommandName Text
  deriving stock (Show, Eq, Ord)

commandName :: Text -> Either Text CommandName
commandName value
  | T.null value = Left "An executable name cannot be empty"
  | T.any (== '\0') value = Left "An executable name cannot contain NUL"
  | value `elem` reserved = Left "Fish control words require their dedicated structural command"
  | otherwise = Right (CommandName value)
  where
    reserved = ["!", "and", "begin", "break", "builtin", "case", "command", "continue", "else", "end", "exec", "for", "function", "if", "in", "not", "or", "return", "switch", "then", "time", "while"]

commandNameText :: CommandName -> Text
commandNameText (CommandName value) = value

instance IsString CommandName where
  fromString value = either error id (commandName (toText value))

-- | A name in a compiler-owned namespace: an identifier that contains an
-- underscore and is not @_@ itself, the one Fish reserved word that has one.
-- The name can therefore name a variable and a function alike, and so can any
-- extension of it.
newtype OwnedName = OwnedName Identifier
  deriving stock (Show, Eq, Ord)

ownedName :: Text -> Either Text OwnedName
ownedName value = do
  name <- identifier value
  if T.any (== '_') value && value /= "_"
    then Right (OwnedName name)
    else Left "A compiler-owned name must contain an underscore and cannot be Fish's reserved _"

ownedIdentifier :: OwnedName -> Identifier
ownedIdentifier (OwnedName name) = name

ownedCommand :: OwnedName -> CommandName
ownedCommand (OwnedName name) = CommandName (identifierText name)

extendOwned :: OwnedName -> Identifier -> OwnedName
extendOwned (OwnedName name) suffix = OwnedName (name <> suffix)

data Executable
  = LiteralExecutable CommandName
  | VariableExecutable Identifier
  deriving stock (Show, Eq)

literalExecutable :: CommandName -> Executable
literalExecutable = LiteralExecutable

variableExecutable :: Identifier -> Executable
variableExecutable = VariableExecutable

foldExecutable :: (CommandName -> result) -> (Identifier -> result) -> Executable -> result
foldExecutable literal variable value = case value of
  LiteralExecutable name -> literal name
  VariableExecutable name -> variable name
