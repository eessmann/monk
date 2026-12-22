{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE RankNTypes #-}

-- | Redirections and heredocs: operand order, descriptor availability and the
-- effects a redirected statement may have before its files open.
module Language.Bash.Plan.Normalize.Descriptors
  ( normalizeRedirected,
  )
where

import Control.Monad.State.Strict (get, gets, put)
import Data.Set qualified as S
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Effects (mayWriteBuiltin)
import Language.Bash.Plan.Effects qualified as Effects
import Language.Bash.Plan.Normalize.Context
import Language.Bash.Plan.Normalize.Control (normalizeChild)
import Language.Bash.Plan.Normalize.Expansion qualified as Expansion
import Language.Bash.Plan.Normalize.Literal (compact)
import Language.Bash.Plan.Normalize.State
import ShellCheck.AST
import ShellCheck.ASTLib (getLiteralString)
import Prelude hiding (get, gets, identity, local, put)

normalizeRedirected :: StatementNormalizer -> Token -> [Token] -> Token -> Normalize scope (P.StatementNode scope)
normalizeRedirected statement parent redirects body = do
  before <- get
  operations <- traverse (normalizeRedirect (normalizeChild statement)) redirects
  writable <- gets nWritableDescriptors
  let fallible = any (\case P.OpenDescriptor {} -> True; _ -> False) operations
  when fallible (modify' enterNested)
  value <- statement body
  when fallible $ do
    let effects = redirectedOperandEffects value
    unless (S.null (Effects.effectWrites effects) && not (Effects.effectSubstitution effects)) (reject parent "redirect-assignment-effects" "Effectful builtin or assignment operands need expansion before file opens")
  after <- get
  unless
    (sameLocals before after)
    (reject parent "redirect-local-scope" "A local declaration inside a redirected compound needs an explicit function-frame lifetime")
  when
    (not (S.member 1 writable) && mayWriteBuiltin (nFunctionBodies before) [value])
    (reject parent "redirect-closed-writer" "A builtin writing a closed stdout needs its original error and owner termination semantics")
  put (leaveRedirect fallible before after)
  pure (P.Redirected operations value)

redirectedOperandEffects :: P.Statement scope -> Effects.Effects
redirectedOperandEffects (P.Statement _ node) = case node of
  P.AssignmentCommand _ statements -> foldMap assignmentEffects statements
  P.DeclarationCommand values -> foldMap (\case P.DeclareLocal _ _ value -> foldMap Effects.scalarEffects value; P.DeclareExport _ _ value -> foldMap Effects.scalarEffects value) values
  P.SetArguments _ values -> foldMap Effects.wordEffects values
  P.SourceBody request _ -> foldMap Effects.wordEffects (P.sourceRequestArguments request)
  P.Wait values -> foldMap Effects.wordEffects values
  P.Return _ value -> foldMap Effects.scalarEffects value
  P.Exit value -> foldMap Effects.scalarEffects value
  _ -> mempty
  where
    assignmentEffects (P.Statement _ assignment) = case assignment of
      P.Assign _ _ value -> Effects.scalarEffects value
      P.AssignArray _ _ values -> foldMap Effects.wordEffects values
      P.AppendArray _ _ values -> foldMap Effects.wordEffects values
      P.AssignArrayElement _ _ _ value -> Effects.scalarEffects value
      _ -> mempty

normalizeRedirect :: ChildNormalizer scope -> Token -> Normalize scope P.Redirection
normalizeRedirect child token = case token of
  T_FdRedirect _ source operation -> case operation of
    T_IoDuplicate _ operator target -> do
      input <- direction operator
      descriptor <- sourceNumber source input
      if target == "-"
        then modify' (recordDescriptor (DescriptorClosed descriptor)) >> pure (P.CloseDescriptor descriptor input)
        else do
          targetNumber <- number target
          available <- gets nDescriptors
          unless (S.member targetNumber available) (reject token "redirect-closed-source" "Duplicating a closed descriptor needs owned Bash error semantics")
          modify' (recordDescriptor (DescriptorDuplicated descriptor targetNumber))
          pure (P.DuplicateDescriptor descriptor targetNumber input)
    T_IoFile _ operator file -> do
      input <- direction operator
      descriptor <- sourceNumber source input
      mode <- case operator of
        T_Less {} -> pure P.ReadFile
        T_Greater {} -> pure P.WriteFile
        T_DGREAT {} -> pure P.AppendFile
        T_CLOBBER {} -> pure P.WriteFile
        T_LESSGREAT {} -> pure P.ReadWriteFile
        _ -> reject token "redirect-mode" "File redirect mode has no owned primitive"
      let writable = mode /= P.ReadFile
      operationValue <-
        if getLiteralString file == Just "/dev/null" && mode /= P.ReadWriteFile
          then pure (P.NullDescriptor descriptor input)
          else do
            requireSession token
            evaluated <- gets nEvaluatedPrograms
            unless (null evaluated) (reject token "eval-file-diagnostic" "Eval file opens need exact nested diagnostic source locations")
            wordsValue <- case Expansion.processToken file of
              Just endpoint -> (: []) . P.OneField <$> Expansion.normalizeProcess child endpoint
              Nothing -> Expansion.normalizeWords child [file]
            scalar <- case wordsValue of
              [P.OneField value] -> pure value
              _ -> reject token "redirect-cardinality" "File opens require a single proved path field"
            let effects = Effects.scalarEffects scalar
            unless (isJust (Expansion.processToken file) || (S.null (Effects.effectWrites effects) && not (Effects.effectSubstitution effects))) (reject token "redirect-path-effects" "Effectful paths require pre-redirection command expansion facts")
            pure (P.OpenDescriptor descriptor mode scalar)
      modify' (recordDescriptor (DescriptorOpened descriptor writable))
      pure operationValue
    T_HereString _ value -> do
      requireSession token
      descriptor <- sourceNumber source True
      scalar <- Expansion.normalizeScalar child value
      inputValue descriptor scalar True
    T_HereDoc _ dashed _ _ parts -> do
      requireSession token
      descriptor <- sourceNumber source True
      values <- if dashed == Dashed then heredocParts child True parts else traverse (Expansion.normalizeScalar child) parts
      inputValue descriptor (compact values) False
    _ -> reject token "redirect-shape" "No owned semantics for this redirection operation"
  _ -> reject token "redirect-shape" "Expected an explicit descriptor operation"
  where
    direction = \case
      T_Less {} -> pure True
      T_LESSGREAT {} -> pure True
      T_LESSAND {} -> pure True
      T_Greater {} -> pure False
      T_GREATAND {} -> pure False
      T_DGREAT {} -> pure False
      T_CLOBBER {} -> pure False
      _ -> reject token "redirect-mode" "This descriptor mode has no admitted primitive"
    sourceNumber "" input = pure (if input then 0 else 1)
    sourceNumber value _ = number value
    number value = descriptorNumber token (toText value)
    inputValue descriptor scalar newline = do
      let effects = Effects.scalarEffects scalar
      unless (S.null (Effects.effectWrites effects) && not (Effects.effectSubstitution effects)) (reject token "redirect-input-effects" "Effectful input construction requires pre-redirection command expansion facts")
      modify' (recordDescriptor (DescriptorOpened descriptor False))
      pure (P.InputDescriptor descriptor scalar newline)

-- Tab stripping applies to source bytes before expansion, never to tabs
-- introduced by a parameter value or command substitution.
heredocParts :: ChildNormalizer scope -> Bool -> [Token] -> Normalize scope [P.Scalar]
heredocParts _ _ [] = pure []
heredocParts child atStart (part : rest) = case part of
  T_Literal _ value -> do
    let (next, stripped) = foldl' strip (atStart, []) value
        strip (leading, result) char
          | leading && char == '\t' = (True, result)
          | otherwise = (char == '\n', char : result)
    (P.Literal (toText (reverse stripped)) :) <$> heredocParts child next rest
  _ -> do
    scalar <- Expansion.normalizeScalar child part
    (scalar :) <$> heredocParts child False rest
