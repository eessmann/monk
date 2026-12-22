module UpdateResult where

import Language.Fish.DSL (script)
import Monk.Translation

forge :: TranslationResult -> TranslationResult
forge value = value {translationScript = script []}
