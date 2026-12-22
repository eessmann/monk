-- | Names that normalization has parsed. A plan carries these instead of text,
-- so materialization cannot meet an invalid name and has none to reject.
module Language.Bash.Plan.Name
  ( SourceName,
    sourceName,
    sourceNameText,
    sourceIdentifier,
    CallName,
    callName,
    callNameText,
    callCommand,
  )
where

import GHC.Show (Show (showsPrec))
import Language.Fish.DSL.Executable (CommandName, commandName, commandNameText)
import Language.Fish.DSL.Name (Identifier, identifier, identifierText)

-- | A portable Bash binding name. It is not yet a Fish variable: the
-- materializer chooses the variable that carries it.
newtype SourceName = SourceName Identifier
  deriving newtype (Eq, Ord, IsString)

sourceName :: Text -> Either Text SourceName
sourceName = fmap SourceName . identifier

sourceNameText :: SourceName -> Text
sourceNameText = identifierText . sourceIdentifier

sourceIdentifier :: SourceName -> Identifier
sourceIdentifier (SourceName name) = name

-- | A plan's shown form identifies a sourceable frame, so a name shows as its
-- text.
instance Show SourceName where
  showsPrec precedence = showsPrec precedence . sourceNameText

-- | The name of a function or builtin that a plan calls.
newtype CallName = CallName CommandName
  deriving newtype (Eq, Ord, IsString)

callName :: Text -> Either Text CallName
callName = fmap CallName . commandName

callNameText :: CallName -> Text
callNameText = commandNameText . callCommand

callCommand :: CallName -> CommandName
callCommand (CallName name) = name

instance Show CallName where
  showsPrec precedence = showsPrec precedence . callNameText
