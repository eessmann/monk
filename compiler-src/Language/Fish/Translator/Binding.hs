{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}

-- | One owner for scalar slots, logical export state, and the environment
-- value inherited by a declared-but-unset Bash local. Scalar reads continue to
-- observe the zero-element slot; external commands consume the separate value.
module Language.Fish.Translator.Binding
  ( BindingRuntime,
    bindingRuntime,
    bindingRuntimeNames,
    writeBinding,
    eraseBinding,
    declareLocal,
    declareExport,
    environmentShadows,
  )
where

import Data.Set qualified as S
import Language.Bash.Plan qualified as P
import Language.Fish.DSL.Internal
import Language.Fish.DSL.Name (numberedIdentifier)
import Language.Fish.Translator.Frame (Frame, Slot (SlotBindingEnvironment, SlotBindingExport), slot)
import Language.Fish.Translator.Statement

data BindingRuntime = BindingRuntime
  { scalarName :: Identifier,
    exportName :: Identifier,
    fallbackName :: Identifier
  }
  deriving stock (Eq, Show)

bindingRuntime :: Frame -> Identifier -> BindingRuntime
bindingRuntime frame name = BindingRuntime name (slot frame (SlotBindingExport name)) (slot frame (SlotBindingEnvironment name))

bindingRuntimeNames :: BindingRuntime -> Set Identifier
bindingRuntimeNames binding = S.fromList [exportName binding, fallbackName binding]

writeBinding :: BindingRuntime -> P.Storage -> FishExpr TStr -> [FishStatement]
writeBinding binding storage value =
  let global = globalStorage storage
      scope = ["--global" | global]
      marker = queryVariable scope (exportName binding)
      ordinary = ifStatements [queryVariable scope (scalarName binding)] [builtin "set" (map literalArg scope <> [nameArg (scalarName binding), arg value])] [builtin "set" (map literalArg scope <> [literalArg "--unpath", nameArg (scalarName binding), arg value])]
      marked = builtin "set" (map literalArg scope <> [arg (scalarVar (exportName binding)), nameArg (scalarName binding), arg value])
      clear = builtin "set" (map literalArg scope <> [nameArg (fallbackName binding)])
      write = ifStatements [marker] [marked, clear] [ordinary]
   in if global || storage == P.Local
        then [write]
        else [ifStatements [queryVariable [] (scalarName binding)] [write] [builtin "set" [literalArg "--global", literalArg "--unpath", nameArg (scalarName binding), arg value]]]

eraseBinding :: BindingRuntime -> [FishStatement]
eraseBinding binding = [builtin "set" [literalArg "--erase", nameArg name] | name <- [scalarName binding, exportName binding, fallbackName binding]]

-- | The caller has frozen every declaration operand before these actions.
-- Temporary names are allocated by the materializer, not derived from input.
declareLocal :: Identifier -> BindingRuntime -> Bool -> Maybe (FishExpr TStr) -> [FishStatement]
declareLocal temporary binding fresh value
  | not fresh = maybe [] (writeBinding binding P.Local) value
  | otherwise =
      let savedFlag = temporary <> "_export"
          savedEnvironment = temporary <> "_environment"
          captureFlag =
            ifStatements
              [queryElement [] (scalarName binding) 1]
              [ifStatements [queryVariable ["--export"] (scalarName binding)] [assignUnpath [] savedFlag (ExprLiteral "--export")] []]
              [ifStatements [queryVariable [] (exportName binding)] [assignUnpath [] savedFlag (scalarVar (exportName binding))] []]
          captureEnvironment =
            ifStatements
              [queryElement [] (scalarName binding) 1]
              [ifStatements [queryVariable ["--export"] (scalarName binding)] [assignListUnpath [] savedEnvironment (listVar (scalarName binding))] []]
              [ifStatements [queryElement [] (fallbackName binding) 1] [assignListUnpath [] savedEnvironment (listVar (fallbackName binding))] []]
          actualFlag = maybe (ExprLiteral "--unexport") (const (scalarVar savedFlag)) value
          actualValues = maybe [] ((: []) . arg) value
       in [ assignUnpath [SetLocal] savedFlag (ExprLiteral "--unexport"),
            assignListUnpath [SetLocal] savedEnvironment (ExprListLiteral []),
            captureFlag,
            captureEnvironment,
            assignUnpath [SetLocal] (exportName binding) (scalarVar savedFlag),
            assignListUnpath [SetLocal] (fallbackName binding) (maybe (listVar savedEnvironment) (const (ExprListLiteral [])) value),
            builtin "set" ([literalArg "--local", literalArg "--unpath", arg actualFlag, nameArg (scalarName binding)] <> actualValues)
          ]

declareExport :: BindingRuntime -> P.Storage -> Maybe (FishExpr TStr) -> [FishStatement]
declareExport binding storage value =
  let global = globalStorage storage
      scope = ["--global" | global]
      marker = queryVariable scope (exportName binding)
      initialized = queryElement scope (scalarName binding) 1
      exportValue = builtin "set" (map literalArg scope <> [literalArg "--export", nameArg (scalarName binding), arg (listVar (scalarName binding))])
      missing = [builtin "set" [literalArg "--global", literalArg "--unexport", literalArg "--unpath", nameArg (scalarName binding)], assignUnpath [SetGlobal] (exportName binding) (ExprLiteral "--export"), assignListUnpath [SetGlobal] (fallbackName binding) (ExprListLiteral [])]
      existingUnset = [builtin "set" (map literalArg scope <> [literalArg "--unexport", nameArg (scalarName binding)]), ifStatements [marker] [assignUnpath [SetGlobal | global] (exportName binding) (ExprLiteral "--export")] [assignUnpath [SetGlobal] (exportName binding) (ExprLiteral "--export"), assignListUnpath [SetGlobal] (fallbackName binding) (ExprListLiteral [])]]
      unset = if global then existingUnset else [ifStatements [queryVariable [] (scalarName binding)] existingUnset missing]
      updateFlag = ifStatements [marker] [builtin "set" (map literalArg scope <> [nameArg (exportName binding), literalArg "--export"])] []
   in maybe [] (writeBinding binding storage) value <> [updateFlag, ifStatements [initialized] [exportValue] unset]

-- | Execute these actions directly in an owned scope-sharing external wrapper.
-- Cloning visible slots before conditionals makes their lifetime the wrapper's;
-- a local introduced inside an if block would disappear before exec.
environmentShadows :: Identifier -> [BindingRuntime] -> [FishStatement]
environmentShadows temporary bindings = concat (zipWith shadow [0 ..] bindings)
  where
    shadow index binding =
      let savedFlag = numberedIdentifier (temporary <> "_export_") index
          replace =
            ifStatements
              [queryElement [] (scalarName binding) 1]
              []
              [ ifStatements
                  [testEquals (scalarVar (exportName binding)) "--export"]
                  [ifStatements [queryElement [] (fallbackName binding) 1] [builtin "set" [literalArg "--export", nameArg (scalarName binding), arg (listVar (fallbackName binding))]] []]
                  []
              ]
       in [ assignUnpath [SetLocal] savedFlag (ExprLiteral "--unexport"),
            ifStatements [queryVariable ["--export"] (scalarName binding)] [assignUnpath [] savedFlag (ExprLiteral "--export")] [],
            builtin "set" [literalArg "--local", literalArg "--unpath", arg (scalarVar savedFlag), nameArg (scalarName binding), arg (listVar (scalarName binding))],
            replace
          ]

globalStorage :: P.Storage -> Bool
globalStorage = \case
  P.Global -> True
  P.CallerGlobal _ -> True
  P.Visible -> False
  P.Local -> False
  P.CallerVisible _ -> False

-- | Owned scalars never inherit Fish path splitting.
assignUnpath :: [SetFlag] -> Identifier -> FishExpr TStr -> FishStatement
assignUnpath flags = assign (SetUnpath : flags)

assignListUnpath :: [SetFlag] -> Identifier -> FishExpr (TList TStr) -> FishStatement
assignListUnpath flags = assignList (SetUnpath : flags)
