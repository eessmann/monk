{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

-- | Structural materialization statistics. Literal text is never executable
-- syntax here, including rendered child programs carried as transport frames.
module Language.Fish.Translator.Statistics
  ( materializationStatistics,
    commandReferences,
  )
where

import Data.ByteString qualified as BS
import Data.Set qualified as S
import Data.Text qualified as T
import Language.Fish.DSL (renderScript)
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Frame (Frame, NativeCall (..), framePrefix, recogniseNativeCall)
import Monk.Runtime.Abi2 (CliOpcode (CliExecSite))
import Monk.Translation.Types (TranslationStatistics (..))

-- | The frame is allocated by materialization, disjoint from user function
-- names, and recognises its own native calls. Counts include sites in function
-- bodies once per definition, whether reached or not. They never represent
-- execution counts.
materializationStatistics :: Frame -> Script -> TranslationStatistics
materializationStatistics frame script@(MkScript statements) =
  let Sites definitions calls native bindings nodes captures external = collectSites (Just frame) statements
      prefix = framePrefix frame
      owned name = not (T.null prefix) && T.isPrefixOf prefix name
   in MkTranslationStatistics (length (filter owned definitions)) (length (filter owned calls)) native (BS.length (encodeUtf8 (renderScript script))) nodes (length (filter owned bindings)) captures external

-- | Literal command identities in the structural tree, including substitutions
-- and function bodies. Expression data is never interpreted as source.
commandReferences :: [FishStatement] -> Set Text
commandReferences statements = let Sites _ calls _ _ _ _ _ = collectSites Nothing statements in S.fromList calls

collectSites :: Maybe Frame -> [FishStatement] -> Sites
collectSites frame = foldMap statement
  where
    statement = \case
      Stmt cmd -> Sites [] [] 0 [] 1 0 0 <> command cmd
      StmtList items -> foldMap statement items
      Comment _ -> mempty
      EmptyStmt -> mempty
    command :: FishCommand grammar t -> Sites
    command = \case
      CommandSearch _ -> mempty
      value@(Command name arguments) -> Sites [] [commandNameText name] (if isJust (native value) then 1 else 0) [] 0 0 0 <> foldMap argument arguments
      value@(CommandExpr _ arguments) -> Sites [] [] (nativeCallSite value) [] 0 0 0 <> foldMap argument arguments
      Set _ name value -> Sites [] [] 0 [identifierText name] 0 (statusCapture value) 0 <> expression value
      Function function -> Sites [funcName function] [] 0 [] 0 0 0 <> foldMap statement (funcBody function)
      For _ values body redirects -> expression values <> foldMap statement body <> foldMap redirection redirects
      While condition body redirects -> jobs condition <> foldMap statement body <> foldMap redirection redirects
      Begin body redirects -> foldMap statement body <> foldMap redirection redirects
      If condition yes no redirects -> jobs condition <> foldMap statement yes <> foldMap statement no <> foldMap redirection redirects
      Switch value cases redirects -> expression value <> foldMap caseItem cases <> foldMap redirection redirects
      Break -> mempty
      Continue -> mempty
      ReturnScalar value -> expression value
      Return value -> foldMap expression value
      Exit value -> foldMap expression value
      Source value -> expression value
      Eval value -> expression value
      Read _ _ -> mempty
      Echo values -> foldMap expression values
      Printf format values -> expression format <> foldMap expression values
      Pipeline value -> pipeline value
      JobConj value -> conjunction value
      Semicolon left right -> command left <> command right
      Not value -> command value
      Background value -> command value
      Wait value -> foldMap expression value
      value@(Exec _ arguments) -> Sites [] [] (nativeCallSite value) [] 0 0 0 <> foldMap argument arguments
      Decorated DecCommand value -> Sites [] [] 0 [] 0 0 (externalDispatch value) <> command value
      Decorated _ value -> command value
    native :: FishCommand grammar t -> Maybe NativeCall
    native value = frame >>= \owner -> recogniseNativeCall owner value
    -- A runtime path invocation is a native call only in the ABI call form.
    nativeCallSite :: FishCommand grammar t -> Int
    nativeCallSite value = if isJust (native value >>= nativeCallOpcode) then 1 else 0
    -- Explicit command dispatch is external unless it reaches the runtime
    -- path for anything other than a source-located external exec.
    externalDispatch :: FishCommand grammar t -> Int
    externalDispatch value@(CommandExpr _ _)
      | Just call <- native value = if nativeCallOpcode call == Just CliExecSite then 1 else 0
    externalDispatch _ = 1
    statusCapture :: FishExpr t -> Int
    statusCapture (ExprListLiteral [ExprQuotedVariable (VarScalar "status")]) = 1
    statusCapture _ = 0
    expression :: FishExpr t -> Sites
    expression = \case
      ExprLiteral _ -> mempty
      ExprEmbeddedScript (MkScript body) -> foldMap statement body
      ExprNumLiteral _ -> mempty
      ExprVariable value -> variable value
      ExprQuotedVariable value -> variable value
      ExprSpecialVar _ -> mempty
      ExprStringConcat a b -> expression a <> expression b
      ExprStringOp _ value -> expression value
      ExprJoinList value -> expression value
      ExprFileRelative _ -> mempty
      ExprMath values -> foldMap expression values
      ExprCommandSubst body -> foldMap statement body
      ExprQuotedCommandSubst body -> foldMap statement body
      ExprListLiteral values -> foldMap expression values
      ExprListConcat a b -> expression a <> expression b
      ExprGlob _ -> mempty
      ExprProcessSubst body -> foldMap statement body
    variable :: FishVarRef t -> Sites
    variable = \case
      VarAll _ -> mempty
      VarScalar _ -> mempty
      VarIndex _ index -> case index of
        IndexSingle value -> expression value
        IndexRange start end -> foldMap expression start <> foldMap expression end
        IndexList values -> foldMap expression values
    argument (ExprVal value) = expression value
    argument (RedirectVal redirect) = redirection redirect
    redirection = \case
      FileRedirect _ _ value -> expression value
      BothFileRedirect _ value -> expression value
      DuplicateRedirect {} -> mempty
      CloseRedirect {} -> mempty
    caseItem item = foldMap expression (casePatterns item) <> foldMap statement (caseBody item)
    assignment = foldMap expression . vaValue
    pipeline job = foldMap assignment (jpVariables job) <> statement (stageToStatement (jpStatement job)) <> foldMap continuation (jpCont job)
    continuation value = foldMap assignment (jpcVariables value) <> statement (stageToStatement (jpcStatement value))
    conjunction value = pipeline (jcJob value) <> foldMap (\case JCAnd job -> pipeline job; JCOr job -> pipeline job) (jcContinuations value)
    jobs (MkFishJobList values) = foldMap conjunction values

data Sites = Sites [Text] [Text] Int [Text] Int Int Int

instance Semigroup Sites where
  Sites a b c d e f g <> Sites h i j k l m n = Sites (a <> h) (b <> i) (c + j) (d <> k) (e + l) (f + m) (g + n)

instance Monoid Sites where
  mempty = Sites [] [] 0 [] 0 0 0
