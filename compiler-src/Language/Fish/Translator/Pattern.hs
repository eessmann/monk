{-# LANGUAGE DataKinds #-}

-- | Quote-aware byte patterns. The normalized envelope permits active @*@ and
-- @?@ only; literal fragments retain all bytes. Input travels through a framed
-- pipe rather than process argv, so large scalar values do not hit ARG_MAX.
module Language.Fish.Translator.Pattern
  ( matchPattern,
    expandPathname,
    requiresRuntime,
    sourceRequiresRuntime,
  )
where

import Data.List.NonEmpty qualified as NE
import Data.Text qualified as T
import Language.Bash.Plan qualified as P
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Frame (Frame)
import Language.Fish.Translator.Primitive qualified as Primitive

matchPattern :: Frame -> FishExpr TStr -> [(Bool, FishExpr TStr)] -> FishStatement
matchPattern frame subject parts
  | not (requiresRuntime parts) = Stmt (Decorated DecBuiltin (Command "test" [ExprVal subject, ExprVal (ExprLiteral "="), ExprVal (foldl' ExprStringConcat (ExprLiteral "") (map snd parts))]))
  | otherwise = Primitive.primitiveStatement frame (Primitive.MatchPattern subject parts)

requiresRuntime :: [(Bool, FishExpr TStr)] -> Bool
requiresRuntime = any (\case (False, _) -> False; (True, ExprLiteral value) -> T.any (`elem` ['*', '?']) value; _ -> True)

expandPathname :: Frame -> [(Bool, FishExpr TStr)] -> FishExpr (TList TStr)
expandPathname frame parts =
  ExprCommandSubst
    ( Stmt
        (Primitive.primitiveCommand frame (Primitive.ExpandPathname parts) [PipeTo [] (Stmt (Decorated DecBuiltin (Command "string" [ExprVal (ExprLiteral "split0")])))])
        NE.:| []
    )

-- The normalized pattern already records which fragments are active; choosing
-- its capability before emission does not inspect or detach generated values.
sourceRequiresRuntime :: P.Pattern -> Bool
sourceRequiresRuntime (P.MkPattern parts) = any active parts
  where
    active (P.LiteralPattern _) = False
    active (P.ActivePattern (P.Literal value)) = T.any (`elem` ['*', '?']) value
    active (P.ActivePattern _) = True
