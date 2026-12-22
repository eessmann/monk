{-# LANGUAGE OverloadedStrings #-}

module IncompleteSessionRequest where

import Language.Fish.DSL.Internal (FishExpr (ExprLiteral), FishStatement)
import Language.Fish.Translator.Frame (Frame)
import qualified Language.Fish.Translator.Session as Session
import qualified Language.Fish.Translator.Session.Request as Request

-- An open request cannot omit its path, even inside the private compiler.
invalid :: Frame -> FishStatement
invalid frame = Session.request frame (Request.FdOpen (Request.Site (ExprLiteral "source") (ExprLiteral "1")) 3 Request.WriteFile)
