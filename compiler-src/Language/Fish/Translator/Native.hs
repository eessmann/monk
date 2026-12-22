{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | Native specialization of the authoritative source plan. Failure to prove
-- every operation eligible leaves the plan to the general materializer.
module Language.Fish.Translator.Native
  ( nativeStatements,
    nativeEcho,
    nativeRegionPrefix,
  )
where

import Data.Set qualified as S
import Data.Text qualified as T
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Control qualified as Control
import Language.Bash.Plan.Effects qualified as Effects
import Language.Fish.DSL.Executable (commandName)
import Language.Fish.DSL.Internal
import Language.Fish.DSL.Name (identifier)
import Language.Fish.Translator.Frame (Frame, NativeEntry (ThroughPath), Slot (SlotNativePath, SlotStatus), nativeCall, slot)
import Language.Fish.Translator.NativeRuntime qualified as NativeRuntime
import Language.Fish.Translator.Statement
import Monk.Runtime.Abi2 (CliOpcode (CliExecSite))
import Prelude hiding (Word)

-- Fish set preserves status; a Bash assignment-only command produces zero.
-- Keeping that fact here avoids both a status slot and per-assignment commands.
data Status = FishStatus | ZeroStatus | SourceStatus Identifier

data NativeState = MkNativeState
  { nativeStatus :: Status,
    nativeFrame :: Frame,
    nativeUsesExec :: Bool,
    nativeUsesWriter :: Bool,
    nativeRegionMode :: Bool
  }

type Native = StateT NativeState Maybe

getStatus :: Native Status
getStatus = gets nativeStatus

putStatus :: Status -> Native ()
putStatus value = modify' (\nativeState -> nativeState {nativeStatus = value})

nativeStatements :: Control.Root scope -> Frame -> [P.Statement scope] -> Maybe ([FishStatement], Set Text, Bool)
nativeStatements root frame statements = do
  (body, final) <- runStateT (lowerStatements root statements) (MkNativeState ZeroStatus frame (not (S.null (foldMap commands statements))) False False)
  pure (body <> settle (nativeStatus final), foldMap commands statements, nativeUsesWriter final)
  where
    commands :: P.Statement scope -> Set Text
    commands (P.Statement _ node) = case node of
      P.Invoke (P.External name) _ -> S.singleton name
      P.Sequence body -> foldMap commands body
      P.AssignmentCommand _ body -> foldMap commands body
      P.And left right -> commands left <> commands right
      P.Or left right -> commands left <> commands right
      P.Negate value -> commands value
      P.Conditional predicate yes no -> foldMap commands (predicate <> yes <> no)
      P.DefineFunction _ body -> P.bodyEffects commands body
      P.Pipeline children -> foldMap (P.bodyEffects commands . P.childBody) children
      _ -> mempty

-- | Specialize a maximal prefix of a mixed region in one linear pass. The
-- general materializer owns binding writes, descriptor scopes and callbacks;
-- this mode admits native scalar/control consumers only. Source status enters
-- explicitly through the frame's status slot and Fish status is captured once
-- by the enclosing materializer.
nativeRegionPrefix :: Control.Root scope -> Frame -> [P.Statement scope] -> Maybe ([FishStatement], [P.Statement scope], Bool)
nativeRegionPrefix root frame = go (MkNativeState (SourceStatus (slot frame SlotStatus)) frame False False True) []
  where
    go nativeState chunks [] = finishPrefix nativeState chunks []
    go nativeState chunks remaining@(nativeStatement : rest) =
      case Effects.proveNativeRegion nativeStatement >>= \proof -> runStateT (lowerStatement root (Effects.nativeRegionStatement proof)) nativeState of
        Nothing -> finishPrefix nativeState chunks remaining
        Just (body, next) -> go next (body : chunks) rest
    finishPrefix _ [] _ = Nothing
    finishPrefix nativeState chunks remaining = case nativeStatus nativeState of
      SourceStatus _ -> Nothing
      final -> Just (concat (reverse chunks) <> settle final, remaining, nativeUsesWriter nativeState)

wholeProgramOnly :: Native ()
wholeProgramOnly = gets nativeRegionMode >>= guard . not

settle :: Status -> [FishStatement]
settle FishStatus = []
settle (SourceStatus _) = []
settle ZeroStatus = [builtin "true" []]

finish :: Native [FishStatement] -> Native [FishStatement]
finish action = do
  body <- action
  final <- getStatus
  putStatus FishStatus
  pure (body <> settle final)

lowerStatements :: Control.Root scope -> [P.Statement scope] -> Native [FishStatement]
lowerStatements root = fmap concat . traverse (lowerStatement root)

lowerStatement :: Control.Root scope -> P.Statement scope -> Native [FishStatement]
lowerStatement root (P.Statement range node) = case node of
  P.Sequence body -> lowerStatements root body
  P.AssignmentCommand _ body -> do
    wholeProgramOnly
    incoming <- getStatus
    output <- forM body $ \case
      P.Statement _ (P.Assign storage name value) -> do
        putStatus incoming
        assignment storage name value
      _ -> lift Nothing
    putStatus ZeroStatus
    pure (concat output)
  P.Assign storage name value -> do
    output <- assignment storage name value
    putStatus ZeroStatus
    pure output
  P.DeclarationCommand [P.DeclareExport storage name (Just value)] -> do
    ordinaryStorage storage
    guard (name /= "IFS")
    target <- binding name
    expression <- scalar value
    putStatus ZeroStatus
    pure [assign [SetGlobal, SetExport, SetUnpath] target expression]
  P.SetArguments target values -> do
    Control.consumeSetArguments root target `seq` pure ()
    wholeProgramOnly
    arguments <- concat <$> traverse word values
    putStatus ZeroStatus
    pure [builtin "set" ([literalArg "argv"] <> arguments)]
  P.Invoke (P.Builtin "echo") values -> do
    literals <- lift (traverse literalWord values)
    (newline, output) <- lift (nativeEcho literals)
    putStatus FishStatus
    frame <- gets nativeFrame
    modify' (\nativeState -> nativeState {nativeUsesWriter = True})
    pure [NativeRuntime.nativeWriterInvocation frame range "echo-bytes" [literalArg (T.intercalate " " output <> if newline then "\n" else "")]]
  P.Invoke (P.Builtin "printf") values -> do
    arguments <- concat <$> traverse word values
    frame <- gets nativeFrame
    modify' (\nativeState -> nativeState {nativeUsesWriter = True})
    putStatus FishStatus
    pure [NativeRuntime.nativeWriterInvocation frame range "printf" arguments]
  P.Invoke target values -> do
    case target of P.Builtin _ -> pure (); _ -> wholeProgramOnly
    arguments <- concat <$> traverse word values
    incoming <- getStatus
    putStatus FishStatus
    frame <- gets nativeFrame
    let preparation = case target of P.Function _ -> settle incoming; _ -> []
    invocation <- case target of
      P.Builtin ":" -> pure (builtin "true" arguments)
      P.Builtin name -> (`builtin` arguments) <$> command name
      P.External name -> pure (externalSite frame range name arguments)
      P.Function name -> (`callFunction` arguments) <$> command name
    pure (preparation <> [invocation])
  P.Pipeline children -> do
    wholeProgramOnly
    stages <- traverse stage children
    putStatus FishStatus
    let leading :| rest = stages
    pure [Stmt (Pipeline (MkFishJobPipeline False [] leading (map (PipeTo []) rest)))]
  P.And left right -> conjunction root JCAnd left right
  P.Or left right -> conjunction root JCOr left right
  P.Negate value -> do
    body <- finish (lowerStatement root value)
    pure [Stmt (Not (Begin (bodyNE body) []))]
  P.Conditional predicate yes no -> do
    predicateBody <- finish (lowerStatements root predicate)
    yesBody <- finish (lowerStatements root yes)
    putStatus FishStatus
    noBody <- finish (lowerStatements root no)
    pure [ifStatements predicateBody yesBody noBody]
  P.DefineFunction name body -> do
    wholeProgramOnly
    putStatus FishStatus
    bodyValue <- P.withScopedBody body (\owned statements -> finish (lowerStatements owned statements))
    putStatus ZeroStatus
    frame <- gets nativeFrame
    usesExec <- gets nativeUsesExec
    pure [Stmt (Function (MkFishFunction name [FuncCaptureVariable (slot frame SlotNativePath) | usesExec] [] (bodyNE bodyValue)))]
  P.Return target value -> do
    let role = Control.consumeReturn root target
    role `seq` pure ()
    wholeProgramOnly
    expression <- maybe status scalar value
    pure [Stmt (ReturnScalar expression)]
  P.Exit value -> do
    wholeProgramOnly
    expression <- maybe status scalar value
    pure [builtin "exit" [arg expression]]
  _ -> lift Nothing

-- The native pipeline proof has no shell state writes, option changes or
-- effectful expansions. Bash's default pipeline status is the final stage.
stage :: P.ChildRegion -> Native FishStatement
stage region = P.withScopedBody (P.childBody region) $ \_ statements -> case concatMap flatten statements of
  [P.Statement range (P.Invoke (P.External name) values)] -> do
    arguments <- concat <$> traverse word values
    frame <- gets nativeFrame
    pure (externalSite frame range name arguments)
  _ -> lift Nothing
  where
    flatten :: P.Statement scope -> [P.Statement scope]
    flatten (P.Statement _ (P.Sequence body)) = concatMap flatten body
    flatten value = [value]

assignment :: P.Storage -> Text -> P.Scalar -> Native [FishStatement]
assignment storage name value = do
  ordinaryStorage storage
  guard (name /= "IFS")
  target <- binding name
  expression <- scalar value
  pure [assign [SetGlobal, SetUnpath] target expression]

ordinaryStorage :: P.Storage -> Native ()
ordinaryStorage P.Global = wholeProgramOnly
ordinaryStorage P.Visible = wholeProgramOnly
ordinaryStorage _ = lift Nothing

conjunction :: Control.Root scope -> (FishJobPipeline -> FishJobConjCont) -> P.Statement scope -> P.Statement scope -> Native [FishStatement]
conjunction root connective left right = do
  leftBody <- finish (lowerStatement root left)
  rightBody <- finish (lowerStatement root right)
  pure [Stmt (JobConj (MkFishJobConjunction Nothing (jobOf (asCommand leftBody)) [connective (jobOf (asCommand rightBody))]))]

word :: P.Word -> Native [ExprOrRedirect]
word (P.OneField value) = (: []) . arg <$> scalar value
word (P.QuotedArguments (P.Literal "") (P.Literal "") False) = pure [arg (listVar "argv")]
word _ = lift Nothing

scalar :: P.Scalar -> Native (FishExpr TStr)
scalar = \case
  P.Literal value -> pure (ExprLiteral value)
  P.Variable name | name `notElem` ["IFS", "_"] -> scalarVar <$> binding name
  P.Positional index -> pure (elementVar "argv" index)
  P.ArgumentCount -> pure (countOf "argv")
  P.LastStatus -> status
  P.Concat values -> foldr ExprStringConcat (ExprLiteral "") <$> traverse scalar values
  _ -> lift Nothing

status :: Native (FishExpr TStr)
status = gets ((\case FishStatus -> scalarVar "status"; ZeroStatus -> ExprLiteral "0"; SourceStatus name -> scalarVar name) . nativeStatus)

-- Normalization admits portable names; any other name leaves the plan to the
-- general materializer, which reports it.
binding :: Text -> Native Identifier
binding = lift . rightToMaybe . identifier

command :: Text -> Native CommandName
command = lift . rightToMaybe . commandName

externalSite :: Frame -> Maybe SourceRange -> Text -> [ExprOrRedirect] -> FishStatement
externalSite frame range name arguments =
  let origin = maybe "<input>" (srcFile . rangeStart) range
      line = maybe "1" (show . srcLine . rangeStart) range
   in nativeCall frame ThroughPath CliExecSite (map literalArg [origin, line, name] <> arguments)

literalWord :: P.Word -> Maybe Text
literalWord (P.OneField (P.Literal value)) = Just value
literalWord _ = Nothing

-- Shared by ordinary and redirected invocation lowering.
nativeEcho :: [Text] -> Maybe (Bool, [Text])
nativeEcho = options True False
  where
    options newline escapes (value : rest)
      | Just flags <- T.stripPrefix "-" value,
        not (T.null flags),
        T.all (`elem` ['n', 'e', 'E']) flags =
          let step (n, e) flag = case flag of 'n' -> (False, e); 'e' -> (n, True); _ -> (n, False)
              (nextNewline, nextEscapes) = T.foldl' step (newline, escapes) flags
           in options nextNewline nextEscapes rest
    options newline escapes values
      | not escapes || not (any (T.any (== '\\')) values) = Just (newline, values)
      | otherwise = Nothing
