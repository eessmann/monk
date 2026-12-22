module ForgeResult where

import Language.Fish.DSL (script)
import Monk.Translation

forged :: TranslationResult
forged = MkTranslationResult (script []) [] []
