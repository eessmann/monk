{-# LANGUAGE DataKinds #-}

module SessionReplyCardinality where

import Language.Fish.DSL.Internal (FishExpr, FishType (TStr), Script (MkScript))
import Language.Fish.Translator.Frame (Frame)
import qualified Language.Fish.Translator.Session.Request as Request

-- An endpoint response contains two fields, never a scalar executable value.
invalid :: Frame -> FishExpr TStr
invalid = Request.replyExpression (Request.Substitution Request.Input (Request.singleBody (Request.BodyStage (MkScript []) [])))
