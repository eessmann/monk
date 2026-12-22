{-# LANGUAGE DataKinds #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}

-- | Flow facts: the normalizer's finite, opaque knowledge about bindings,
-- arrays, functions, loop edges and the execution directory.
--
-- A 'Normalization' holds four things: the read-only context, the lexical
-- place being normalized, the flow facts and the accumulated discoveries.
-- Callers inspect it only through queries and change it only through the named
-- transitions below, none of which can reach the context. Every transition
-- opens a fresh nominal flow world. Dense-array proofs belong to one world and
-- stay inside this module.
module Language.Bash.Plan.Normalize.State
  ( -- * Owner
    Normalization,
    FlowInput (..),
    initialFlow,
    rebaseNormalization,

    -- * Context, place and discovery queries
    nConfig,
    nImports,
    nPositions,
    nRuntimeOrigin,
    nControl,
    nFunction,
    nDirect,
    nDocument,
    nSourceStack,
    nCommandLine,
    nDescriptors,
    nWritableDescriptors,
    nAllFunctions,
    nReserved,
    nEvaluatedPrograms,

    -- * Fact queries
    knownConstant,
    isNumeric,
    isInitialized,
    isLocal,
    localsInitialized,
    sameLocals,
    isDefinedFunction,
    isLocalFunction,
    dependenciesCurrent,
    isArray,
    isDenseArray,
    sameArrayShapes,
    resolutionStable,
    nFunctionBodies,
    nDirectoryFacts,
    entryContext,
    callerVariable,
    resolutionVariables,

    -- * Binding transitions
    Locality (..),
    ScalarFact (..),
    Assignment (..),
    assign,
    unsetBindings,
    forgetConstants,
    leaveTemporaryBindings,
    defineFunction,
    reserveName,

    -- * Invalidation
    CallEffects (..),
    Invalidation (..),
    invalidate,
    recordExternalDispatch,

    -- * Statements, nesting and descriptors
    beginStatement,
    enterNested,
    leaveNested,
    DescriptorEvent (..),
    recordDescriptor,
    leaveRedirect,

    -- * Bodies
    LoopKind (..),
    enterLoop,
    admitBackedge,
    loopPreservesNumeric,
    LoopEdge (..),
    recordLoopEdge,
    leaveLoop,
    closeLoopEdges,
    BodyKind (..),
    DocumentText (..),
    DocumentNames (..),
    SourcedDocument (..),
    enterBody,
    leaveFunction,
    leaveChild,
    leaveHandler,
    leaveSource,
    leaveEval,
    leaveCase,
    recordSourceReturn,

    -- * Branch outcomes and joins
    DirectoryEvent (..),
    recordDirectory,
    Outcome (..),
    selectOutcome,
    invertOutcome,
    selectArithmeticSuccess,
    joinFlow,

    -- * Dense arrays
    DenseWrite (..),
    DenseFailure (..),
    updateDense,
  )
where

import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Control (Control, LoopTarget)
import Language.Bash.Plan.Control qualified as Control
import Language.Bash.Plan.Directory qualified as Directory
import Language.Bash.Plan.Facts (ArrayShape (..), DenseLength, appendDense, joinArrayShapes, writeDense)
import Language.Bash.Plan.Identity (DefinitionIdentity (AbsentDefinition, ImportedDefinition), importedOccurrence)
import Language.Bash.Plan.Name (SourceName, sourceNameText)
import Monk.Compiler.Index (World, withWorld)
import Monk.Translation.Types
import ShellCheck.AST (Id)
import ShellCheck.Interface (Position)

-- | What the caller supplied for the whole program. No transition receives it.
data NormalizationContext = NormalizationContext
  { contextConfig :: TranslateConfig,
    contextImports :: S.Set SourceName
  }

-- | Where the statement being normalized stands: its document, control scope
-- and line, and the descriptors open there. It is not a flow fact, so branches
-- never join it. Entering a statement, body or redirection changes it, and
-- leaving one restores it from the enclosing normalization.
data Place scope = Place
  { placeControl :: Control scope,
    placeDirect :: Bool,
    placeDocument :: Maybe Text,
    placePositions :: M.Map Id (Position, Position),
    placeRuntimeOrigin :: Text,
    placeSourceStack :: [Text],
    placeCommandLine :: Int,
    placeDescriptors :: S.Set Int,
    placeWritableDescriptors :: S.Set Int
  }

data FactData = FactData
  { factConstants :: M.Map SourceName Text,
    factNumeric :: S.Set SourceName,
    factContinueNumeric :: M.Map Control.LoopKey (S.Set SourceName),
    factBreakNumeric :: M.Map Control.LoopKey (S.Set SourceName),
    factVariables :: S.Set SourceName,
    factFunctions :: S.Set Text,
    factLocalFunctions :: S.Set Text,
    factResolutionFunctions :: S.Set Text,
    factDefinitions :: M.Map Text DefinitionIdentity,
    factFunctionDependencies :: M.Map Text (M.Map Text DefinitionIdentity),
    factCurrentDependencies :: M.Map Text DefinitionIdentity,
    factLocals :: S.Set SourceName,
    factResolutionStable :: Bool,
    factFunctionBodies :: M.Map Text (P.ScopedBody Control.FunctionRootKind),
    factSourceReturns :: S.Set P.SourceEntryContext,
    factDirectoryFacts :: Directory.DirectoryFacts,
    factDirectoryOutcomes :: Maybe (Directory.DirectoryFacts, Directory.DirectoryFacts),
    factArrays :: M.Map SourceName ArrayShape,
    factErrTrapWrites :: S.Set SourceName
  }

-- | Source-suspension output. Discoveries accumulate; they are not facts.
data Discoveries = Discoveries
  { discoveredAllFunctions :: S.Set Text,
    discoveredReserved :: S.Set Text,
    discoveredEvaluatedPrograms :: [Text]
  }

type role FlowFacts nominal

data FlowFacts world = FlowFacts (World world) FactData

data Normalization scope = forall world. Normalization NormalizationContext (Place scope) (FlowFacts world) Discoveries

-- | Everything the entry document supplies before its first statement.
data FlowInput scope = FlowInput
  { inputConfig :: TranslateConfig,
    inputControl :: Control scope,
    inputPositions :: M.Map Id (Position, Position),
    inputRuntimeOrigin :: Text,
    inputDocument :: Maybe Text,
    inputDocumentName :: Text,
    inputFunctions :: S.Set Text,
    inputReserved :: S.Set Text,
    -- | The caller contract's variables, parsed when it was accepted.
    inputImports :: S.Set SourceName
  }

initialFlow :: FlowInput scope -> Normalization scope
initialFlow input =
  establish
    NormalizationContext
      { contextConfig = inputConfig input,
        contextImports = inputImports input
      }
    Place
      { placeControl = inputControl input,
        placeDirect = True,
        placeDocument = inputDocument input,
        placePositions = inputPositions input,
        placeRuntimeOrigin = inputRuntimeOrigin input,
        placeSourceStack = [inputDocumentName input],
        placeCommandLine = 1,
        placeDescriptors = S.fromList [0, 1, 2],
        placeWritableDescriptors = S.fromList [1, 2]
      }
    FactData
      { factConstants = M.singleton "IFS" " \t\n",
        factNumeric = mempty,
        factContinueNumeric = mempty,
        factBreakNumeric = mempty,
        factVariables = initializedImports imports (inputImports input),
        factFunctions = M.keysSet (callerFunctions imports),
        factLocalFunctions = mempty,
        factResolutionFunctions = mempty,
        factDefinitions = M.fromList [(name, ImportedDefinition (importedOccurrence index)) | (index, name) <- zip [0 ..] (M.keys (callerFunctions imports))],
        factFunctionDependencies = mempty,
        factCurrentDependencies = mempty,
        factLocals = mempty,
        factResolutionStable = True,
        factFunctionBodies = mempty,
        factSourceReturns = mempty,
        factDirectoryFacts = Directory.MkDirectoryFacts Directory.InitialDirectory False,
        factDirectoryOutcomes = Nothing,
        factArrays = mempty,
        factErrTrapWrites = mempty
      }
    Discoveries
      { discoveredAllFunctions = inputFunctions input,
        discoveredReserved = inputReserved input,
        discoveredEvaluatedPrograms = []
      }
  where
    imports = callerContract (inputConfig input)

establish :: NormalizationContext -> Place scope -> FactData -> Discoveries -> Normalization scope
establish context place facts discoveries =
  withWorld (\world -> Normalization context place (FlowFacts world facts) discoveries)

-- Private: the only way to change a normalization. Old-world evidence cannot
-- escape this continuation into the new facts.
transition :: (Place scope -> Place scope) -> (FactData -> FactData) -> (Discoveries -> Discoveries) -> Normalization scope -> Normalization scope
transition onPlace onFacts onDiscoveries (Normalization context place facts discoveries) =
  establish context (onPlace place) (onFacts (flowData facts)) (onDiscoveries discoveries)

updateFacts :: (FactData -> FactData) -> Normalization scope -> Normalization scope
updateFacts update = transition id update id

-- | Rebase only the control scope. Mutable facts retain their opaque world
-- until the next transition, independently of the new scope.
rebaseNormalization :: Control fresh -> Normalization old -> Normalization fresh
rebaseNormalization control (Normalization context place facts discoveries) =
  Normalization context (place {placeControl = control}) facts discoveries

flowData :: FlowFacts world -> FactData
flowData (FlowFacts _ facts) = facts

facts' :: Normalization scope -> FactData
facts' (Normalization _ _ facts _) = flowData facts

context' :: Normalization scope -> NormalizationContext
context' (Normalization context _ _ _) = context

place' :: Normalization scope -> Place scope
place' (Normalization _ place _ _) = place

discoveries' :: Normalization scope -> Discoveries
discoveries' (Normalization _ _ _ discoveries) = discoveries

-- Context, place and discovery queries.

nConfig :: Normalization scope -> TranslateConfig
nConfig = contextConfig . context'

nPositions :: Normalization scope -> M.Map Id (Position, Position)
nPositions = placePositions . place'

nRuntimeOrigin :: Normalization scope -> Text
nRuntimeOrigin = placeRuntimeOrigin . place'

nImports :: Normalization scope -> S.Set SourceName
nImports = contextImports . context'

nControl :: Normalization scope -> Control scope
nControl = placeControl . place'

nFunction :: Normalization scope -> Maybe Text
nFunction = Control.activeFunction . nControl

nDirect :: Normalization scope -> Bool
nDirect = placeDirect . place'

nDocument :: Normalization scope -> Maybe Text
nDocument = placeDocument . place'

nSourceStack :: Normalization scope -> [Text]
nSourceStack = placeSourceStack . place'

nCommandLine :: Normalization scope -> Int
nCommandLine = placeCommandLine . place'

nDescriptors :: Normalization scope -> S.Set Int
nDescriptors = placeDescriptors . place'

nWritableDescriptors :: Normalization scope -> S.Set Int
nWritableDescriptors = placeWritableDescriptors . place'

nAllFunctions :: Normalization scope -> S.Set Text
nAllFunctions = discoveredAllFunctions . discoveries'

nReserved :: Normalization scope -> S.Set Text
nReserved = discoveredReserved . discoveries'

nEvaluatedPrograms :: Normalization scope -> [Text]
nEvaluatedPrograms = discoveredEvaluatedPrograms . discoveries'

-- Fact queries.

knownConstant :: Normalization scope -> SourceName -> Maybe Text
knownConstant flow name = M.lookup name (factConstants (facts' flow))

isNumeric :: Normalization scope -> SourceName -> Bool
isNumeric flow name = S.member name (factNumeric (facts' flow))

isInitialized :: Normalization scope -> SourceName -> Bool
isInitialized flow name = S.member name (factVariables (facts' flow))

isLocal :: Normalization scope -> SourceName -> Bool
isLocal flow name = S.member name (factLocals (facts' flow))

-- | Every local binding is initialized, so no global fallback is observable.
localsInitialized :: Normalization scope -> Bool
localsInitialized flow = factLocals (facts' flow) `S.isSubsetOf` factVariables (facts' flow)

sameLocals :: Normalization before -> Normalization after -> Bool
sameLocals before after = factLocals (facts' before) == factLocals (facts' after)

isDefinedFunction :: Normalization scope -> Text -> Bool
isDefinedFunction flow name = S.member name (factFunctions (facts' flow))

isLocalFunction :: Normalization scope -> Text -> Bool
isLocalFunction flow name = S.member name (factLocalFunctions (facts' flow))

-- | Every dependency observed while normalizing the function's body still
-- resolves to the same definition, or remains definitely absent.
dependenciesCurrent :: Normalization scope -> Text -> Bool
dependenciesCurrent flow name =
  all current (M.toList (M.findWithDefault mempty name (factFunctionDependencies facts)))
  where
    facts = facts' flow
    definitions = factDefinitions facts
    current (dependency, definition)
      | definition == AbsentDefinition = M.notMember dependency definitions && not (S.member dependency (nAllFunctions flow))
      | otherwise = M.lookup dependency definitions == Just definition

isArray :: Normalization scope -> SourceName -> Bool
isArray flow name = M.member name (factArrays (facts' flow))

isDenseArray :: Normalization scope -> SourceName -> Bool
isDenseArray flow name = case M.lookup name (factArrays (facts' flow)) of
  Just (DenseArray _) -> True
  _ -> False

sameArrayShapes :: Normalization before -> Normalization after -> Bool
sameArrayShapes before after = factArrays (facts' before) == factArrays (facts' after)

resolutionStable :: Normalization scope -> Bool
resolutionStable = factResolutionStable . facts'

nFunctionBodies :: Normalization scope -> M.Map Text (P.ScopedBody Control.FunctionRootKind)
nFunctionBodies = factFunctionBodies . facts'

nDirectoryFacts :: Normalization scope -> Directory.DirectoryFacts
nDirectoryFacts = factDirectoryFacts . facts'

-- | Return edges carry only finite semantic facts; no executable syntax or
-- continuation is retained. Source completion joins these with fallthrough.
entryContext :: Normalization scope -> P.SourceEntryContext
entryContext flow =
  let facts = facts' flow
   in P.SourceEntryContext (factDefinitions facts) (factVariables facts) (factConstants facts) (factArrays facts) (factLocals facts) (factNumeric facts) (factDirectoryFacts facts)

-- | The imported variables that hold a value when the program starts.
initializedImports :: CallerContract -> S.Set SourceName -> S.Set SourceName
initializedImports contract = S.filter (maybe False readable . callerVariable contract)
  where
    readable (ScalarBinding access _ _) = access /= OutputBinding

callerVariable :: CallerContract -> SourceName -> Maybe VariableContract
callerVariable contract name = M.lookup (sourceNameText name) (callerVariables contract)

resolutionVariables :: [SourceName]
resolutionVariables = ["PATH", "CDPATH", "HOME", "OLDPWD"]

affectsResolution :: S.Set SourceName -> Bool
affectsResolution written = any (`S.member` written) resolutionVariables

-- Binding transitions.

data Locality = OrdinaryBinding | LocalBinding
  deriving stock (Eq, Show)

-- | What a scalar write proves about its value.
data ScalarFact = ScalarFact
  { scalarConstant :: Maybe Text,
    scalarNumeric :: Bool
  }
  deriving stock (Eq, Show)

data Assignment
  = -- | A scalar write whose value facts are known.
    AssignScalar Locality SourceName ScalarFact
  | -- | A fresh local declaration without a value: empty and numeric.
    DeclareUnsetLocal SourceName
  | -- | A declaration that keeps the binding's current value.
    DeclareAttribute Locality SourceName
  | -- | A whole-array construction or read with a dense shape.
    AssignDenseArray SourceName DenseLength

assign :: Assignment -> Normalization scope -> Normalization scope
assign assignment = updateFacts $ \facts -> case assignment of
  AssignScalar locality name (ScalarFact constant numeric) ->
    (bindLocal locality name (resolutionWrite name facts))
      { factVariables = S.insert name (factVariables facts),
        factNumeric = (if numeric then S.insert else S.delete) name (factNumeric facts),
        factConstants = maybe (M.delete name) (M.insert name) constant (factConstants facts)
      }
  DeclareUnsetLocal name ->
    (bindLocal LocalBinding name (resolutionWrite name facts))
      { factVariables = S.delete name (factVariables facts),
        factNumeric = S.insert name (factNumeric facts),
        factConstants = M.insert name "" (factConstants facts)
      }
  DeclareAttribute locality name -> bindLocal locality name (resolutionWrite name facts)
  AssignDenseArray name size -> denseArray name size facts
  where
    bindLocal OrdinaryBinding _ facts = facts
    bindLocal LocalBinding name facts = facts {factLocals = S.insert name (factLocals facts)}
    resolutionWrite name facts = facts {factResolutionStable = factResolutionStable facts && name `notElem` resolutionVariables}

denseArray :: SourceName -> DenseLength -> FactData -> FactData
denseArray name size facts =
  facts
    { factArrays = M.insert name (DenseArray size) (factArrays facts),
      factVariables = S.insert name (factVariables facts),
      factNumeric = S.delete name (factNumeric facts),
      factConstants = M.delete name (factConstants facts)
    }

-- | Unset bindings expand to the empty string, which arithmetic reads as zero.
unsetBindings :: [SourceName] -> Normalization scope -> Normalization scope
unsetBindings names = updateFacts $ \facts ->
  facts
    { factConstants = foldr M.delete (factConstants facts) names,
      factNumeric = factNumeric facts <> S.fromList names,
      factArrays = foldr M.delete (factArrays facts) names,
      factVariables = factVariables facts S.\\ S.fromList names,
      factResolutionStable = factResolutionStable facts && not (affectsResolution (S.fromList names))
    }

-- | The named bindings may hold any value written on some path.
forgetConstants :: S.Set SourceName -> Normalization scope -> Normalization scope
forgetConstants names = updateFacts (\facts -> facts {factConstants = M.withoutKeys (factConstants facts) names})

-- | Temporary command bindings end with the command; their entry facts return.
-- Writes made while expanding their values outlive them.
leaveTemporaryBindings :: S.Set SourceName -> S.Set SourceName -> Normalization before -> Normalization scope -> Normalization scope
leaveTemporaryBindings names written before after =
  let old = facts' before
      new = facts' after
      restoreMap :: M.Map SourceName a -> M.Map SourceName a -> M.Map SourceName a
      restoreMap oldMap newMap = M.restrictKeys oldMap names <> M.withoutKeys newMap names
      restoreSet oldSet newSet = (oldSet `S.intersection` names) <> (newSet S.\\ names)
   in updateFacts
        ( \facts ->
            facts
              { factConstants = restoreMap (factConstants old) (factConstants new),
                factNumeric = restoreSet (factNumeric old) (factNumeric new),
                factArrays = restoreMap (factArrays old) (factArrays new),
                factVariables = restoreSet (factVariables old) (factVariables new),
                factResolutionStable = factResolutionStable old && not (affectsResolution written)
              }
        )
        after

defineFunction :: Text -> DefinitionIdentity -> Normalization scope -> Normalization scope
defineFunction name definition = updateFacts $ \facts ->
  facts
    { factFunctions = S.insert name (factFunctions facts),
      factLocalFunctions = S.insert name (factLocalFunctions facts),
      factDefinitions = M.insert name definition (factDefinitions facts)
    }

reserveName :: SourceName -> Normalization scope -> Normalization scope
reserveName name = transition id id (\discoveries -> discoveries {discoveredReserved = S.insert (sourceNameText name) (discoveredReserved discoveries)})

-- Invalidation.

-- | Effects an imported function declares beyond an owned function body.
data CallEffects = CallEffects
  { callWrites :: S.Set SourceName,
    callDirectoryWrites :: DirectoryPermissions
  }

data Invalidation
  = -- | An owned or imported function ran: its body may write any binding.
    AfterFunctionCall Text CallEffects
  | -- | An ERR callback may have run after the completed command.
    AfterErrCallbacks

invalidate :: Invalidation -> Normalization scope -> Normalization scope
invalidate invalidation flow = case invalidation of
  AfterFunctionCall name effects ->
    let facts = facts' flow
        resolution = S.member name (factResolutionFunctions facts) || affectsResolution (callWrites effects)
        writes access = access `elem` [WriteDirectory, ReadWriteDirectory]
        directory = callDirectoryWrites effects
        afterImport current =
          Directory.MkDirectoryFacts
            (if writes (directoryCwd directory) then Directory.UnknownDirectory else Directory.directoryLocation current)
            (Directory.directoryPreviousProved current && not (writes (directoryOldpwd directory)))
        dependencies = M.findWithDefault mempty name (factFunctionDependencies facts)
     in updateFacts
          ( \current ->
              current
                { factConstants = mempty,
                  factNumeric = mempty,
                  factArrays = M.map (const UnknownArray) (factArrays current),
                  factResolutionStable = factResolutionStable current && not resolution,
                  factDirectoryFacts = if resolution then Directory.MkDirectoryFacts Directory.UnknownDirectory False else afterImport (factDirectoryFacts current),
                  factCurrentDependencies = factCurrentDependencies current <> dependencies <> maybe mempty (M.singleton name) (M.lookup name (factDefinitions current))
                }
          )
          flow
  -- ERR callbacks can change bindings after a failing command. Keeping the
  -- possible write set monotonic is conservative across replacement and calls.
  AfterErrCallbacks ->
    let names = factErrTrapWrites (facts' flow)
     in updateFacts
          ( \facts ->
              facts
                { factConstants = M.withoutKeys (factConstants facts) names,
                  factNumeric = factNumeric facts S.\\ names,
                  factArrays = M.mapWithKey (\name size -> if S.member name names then UnknownArray else size) (factArrays facts)
                }
          )
          flow

-- | A function body dispatched an external name, which must stay undefined.
recordExternalDispatch :: Text -> Normalization scope -> Normalization scope
recordExternalDispatch name = updateFacts (\facts -> facts {factCurrentDependencies = M.insert name AbsentDefinition (factCurrentDependencies facts)})

-- Statements, nesting and descriptors.

-- | Directory outcomes describe only the statement that produced them.
beginStatement :: Int -> Normalization scope -> Normalization scope
beginStatement line = transition (\place -> place {placeCommandLine = line}) (\facts -> facts {factDirectoryOutcomes = Nothing}) id

-- | Code that may not run, or may run out of order, is not a direct body.
enterNested :: Normalization scope -> Normalization scope
enterNested = transition (\place -> place {placeDirect = False}) id id

leaveNested :: Normalization before -> Normalization scope -> Normalization scope
leaveNested before = transition (\place -> place {placeDirect = nDirect before}) id id

data DescriptorEvent
  = DescriptorClosed Int
  | DescriptorDuplicated Int Int
  | -- | A descriptor opened for input only, or for writing.
    DescriptorOpened Int Bool

recordDescriptor :: DescriptorEvent -> Normalization scope -> Normalization scope
recordDescriptor event = transition update id id
  where
    update place =
      let open = placeDescriptors place
          writable = placeWritableDescriptors place
       in case event of
            DescriptorClosed descriptor -> place {placeDescriptors = S.delete descriptor open, placeWritableDescriptors = S.delete descriptor writable}
            DescriptorDuplicated descriptor target -> place {placeDescriptors = S.insert descriptor open, placeWritableDescriptors = (if S.member target writable then S.insert else S.delete) descriptor writable}
            DescriptorOpened descriptor isWritable -> place {placeDescriptors = S.insert descriptor open, placeWritableDescriptors = (if isWritable then S.insert else S.delete) descriptor writable}

-- | Redirections end with their statement. A fallible open may skip it.
leaveRedirect :: Bool -> Normalization scope -> Normalization scope -> Normalization scope
leaveRedirect fallible before after =
  transition
    (\place -> place {placeDescriptors = nDescriptors before, placeWritableDescriptors = nWritableDescriptors before})
    id
    id
    (if fallible then joinFlow before after else after)

-- Bodies.

data LoopKind
  = ConditionLoop
  | ForInLoop SourceName Bool
  | ArithmeticLoop

-- | Mint the owned target and clear only the new depth's edge facts together.
-- Each iteration may follow writes from the previous one.
enterLoop :: LoopTarget scope -> LoopKind -> Normalization scope -> Normalization scope
enterLoop target kind =
  transition
    (\place -> place {placeDirect = False})
    ( \facts ->
        let edges = facts {factBreakNumeric = M.delete key (factBreakNumeric facts), factContinueNumeric = M.delete key (factContinueNumeric facts), factConstants = mempty}
         in case kind of
              ForInLoop binder numeric -> edges {factVariables = S.insert binder (factVariables facts), factNumeric = (if numeric then S.insert else S.delete) binder (factNumeric facts)}
              _ -> edges
    )
    id
  where
    key = Control.loopKey target

-- | Continue edges bypass subsequent statements. Intersect their finite
-- numeric facts with ordinary fallthrough before admitting the backedge.
admitBackedge :: LoopKind -> Normalization scope -> Normalization scope
admitBackedge kind flow =
  let facts = facts' flow
      numeric = factNumeric facts
      continued = maybe numeric (\target -> M.findWithDefault numeric (Control.loopKey target) (factContinueNumeric facts)) (Control.loopTarget (nControl flow))
      joined = updateFacts (\current -> current {factNumeric = numeric `S.intersection` continued}) flow
   in case kind of
        ArithmeticLoop -> updateFacts (\current -> current {factConstants = mempty}) joined
        _ -> joined

-- | The next iteration still has every numeric fact it was entered with.
loopPreservesNumeric :: LoopKind -> Normalization before -> Normalization after -> Bool
loopPreservesNumeric kind before after =
  let entered = factNumeric (facts' before)
      required = case kind of
        ForInLoop binder _ -> S.delete binder entered
        _ -> entered
   in required `S.isSubsetOf` factNumeric (facts' after)

data LoopEdge = BreakEdge | ContinueEdge

recordLoopEdge :: LoopEdge -> LoopTarget scope -> Normalization scope -> Normalization scope
recordLoopEdge edge target flow =
  let key = Control.loopKey target
      numeric = factNumeric (facts' flow)
   in updateFacts
        ( \facts -> case edge of
            BreakEdge -> facts {factBreakNumeric = M.insertWith S.intersection key numeric (factBreakNumeric facts)}
            ContinueEdge -> facts {factContinueNumeric = M.insertWith S.intersection key numeric (factContinueNumeric facts)}
        )
        flow

-- | Break exits bypass trailing writes; no fallthrough constant is an exit proof.
leaveLoop :: Normalization before -> Normalization after -> Normalization before
leaveLoop before after =
  let joined = joinFlow before after
      numeric = factNumeric (facts' joined)
      broken = maybe numeric (\target -> M.findWithDefault numeric (Control.loopKey target) (factBreakNumeric (facts' after))) (Control.loopTarget (nControl after))
   in updateFacts (\facts -> facts {factConstants = mempty, factNumeric = numeric `S.intersection` broken, factContinueNumeric = factContinueNumeric (facts' before), factBreakNumeric = factBreakNumeric (facts' before)}) joined

-- | Header exits join after the loop; the enclosing edge facts are restored.
closeLoopEdges :: Normalization before -> Normalization scope -> Normalization scope
closeLoopEdges before = updateFacts (\facts -> facts {factContinueNumeric = factContinueNumeric (facts' before), factBreakNumeric = factBreakNumeric (facts' before)})

data BodyKind
  = -- | A function body runs later, with unknown caller bindings.
    FunctionBody
  | -- | A child runs in its own process with a snapshot of the facts.
    ChildBody
  | -- | A trap handler runs at an unknown point; its text is the document.
    HandlerBody DocumentText
  | -- | A sourced document runs inline with its own origin and name.
    SourcedBody SourcedDocument
  | -- | Proved eval text runs inline as its own document.
    EvalBody DocumentText DocumentNames

-- | A body's own source text and where its tokens stand in it.
data DocumentText = DocumentText
  { documentText :: Text,
    documentPositions :: M.Map Id (Position, Position)
  }

-- | Names a document adds to the program's discoveries.
data DocumentNames = DocumentNames
  { documentFunctions :: S.Set Text,
    documentReserved :: S.Set Text
  }

data SourcedDocument = SourcedDocument
  { sourcedText :: DocumentText,
    sourcedNames :: DocumentNames,
    -- | The path that runtime messages report.
    sourcedOrigin :: Text,
    -- | The path that identifies the file on the source stack.
    sourcedPath :: Text
  }

enterBody :: BodyKind -> Normalization scope -> Normalization scope
enterBody kind flow = case kind of
  FunctionBody ->
    let cfg = nConfig flow
     in transition
          (\place -> place {placeDirect = True})
          ( \facts ->
              facts
                { factConstants = mempty,
                  factNumeric = mempty,
                  factArrays = M.map (const UnknownArray) (factArrays facts),
                  factVariables = if entryMode cfg == Sourceable then initializedImports (callerContract cfg) (nImports flow) else factVariables facts,
                  factLocals = mempty,
                  factContinueNumeric = mempty,
                  factBreakNumeric = mempty,
                  factResolutionStable = True,
                  factCurrentDependencies = mempty
                }
          )
          id
          flow
  ChildBody -> transition (\place -> place {placeDirect = True}) (\facts -> facts {factErrTrapWrites = mempty}) id flow
  HandlerBody document ->
    transition
      (\place -> (standIn document place) {placeDirect = False})
      (\facts -> facts {factConstants = mempty, factNumeric = mempty, factArrays = M.map (const UnknownArray) (factArrays facts), factErrTrapWrites = mempty})
      (discoverProgram document)
      flow
  SourcedBody document ->
    transition
      (\place -> (standIn (sourcedText document) place) {placeRuntimeOrigin = sourcedOrigin document, placeSourceStack = placeSourceStack place <> [sourcedPath document]})
      (\facts -> facts {factSourceReturns = mempty})
      (discoverNames (sourcedNames document))
      flow
  EvalBody document names -> transition (standIn document) id (discoverNames names . discoverProgram document) flow
  where
    standIn document place = place {placeDocument = Just (documentText document), placePositions = documentPositions document}
    discoverProgram document discoveries = discoveries {discoveredEvaluatedPrograms = documentText document : discoveredEvaluatedPrograms discoveries}
    discoverNames names discoveries =
      discoveries
        { discoveredAllFunctions = discoveredAllFunctions discoveries <> documentFunctions names,
          discoveredReserved = discoveredReserved discoveries <> documentReserved names
        }

-- | The caller's facts continue; the body contributes its summary.
leaveFunction :: Text -> P.ScopedBody Control.FunctionRootKind -> Normalization before -> Normalization after -> Normalization before
leaveFunction name owned before after =
  let old = facts' before
      new = facts' after
      stable = factResolutionStable new && factDirectoryFacts old == factDirectoryFacts new
   in transition
        id
        ( \facts ->
            facts
              { factResolutionFunctions = (if stable then S.delete else S.insert) name (factResolutionFunctions old),
                factFunctionDependencies = M.insert name (factCurrentDependencies new) (factFunctionDependencies old),
                factFunctionBodies = M.insert name owned (factFunctionBodies old),
                factArrays = M.union (factArrays old) (M.map (const UnknownArray) (factArrays new)),
                factErrTrapWrites = factErrTrapWrites old <> factErrTrapWrites new
              }
        )
        (keepReserved after)
        before

leaveChild :: Normalization before -> Normalization after -> Normalization before
leaveChild before after =
  transition id (\facts -> facts {factCurrentDependencies = factCurrentDependencies facts <> factCurrentDependencies (facts' after)}) (keepReserved after) before

-- | ERR handlers contribute their possible writes to later invalidation.
leaveHandler :: S.Set SourceName -> Normalization before -> Normalization after -> Normalization before
leaveHandler writes before after =
  transition id (\facts -> facts {factErrTrapWrites = factErrTrapWrites facts <> writes}) (keepReserved after) before

keepReserved :: Normalization after -> Discoveries -> Discoveries
keepReserved after discoveries = discoveries {discoveredReserved = discoveredReserved discoveries <> nReserved after}

-- | Join every possible source return with fallthrough, then restore the
-- caller's document and control.
leaveSource :: Normalization before -> Normalization after -> Normalization before
leaveSource before after =
  let joined = foldl' joinSourceExit after (factSourceReturns (facts' after))
   in transition
        (\place -> place {placeDocument = nDocument before, placePositions = nPositions before, placeRuntimeOrigin = nRuntimeOrigin before, placeSourceStack = nSourceStack before})
        (\facts -> facts {factSourceReturns = factSourceReturns (facts' before)})
        id
        (rebaseNormalization (nControl before) joined)

joinSourceExit :: Normalization scope -> P.SourceEntryContext -> Normalization scope
joinSourceExit flow exit =
  let facts = facts' flow
      definitions = agreeing (factDefinitions facts) (P.sourceEntryDefinitions exit)
      names = M.keysSet definitions
   in updateFacts
        ( \current ->
            current
              { factDefinitions = definitions,
                factFunctions = factFunctions facts `S.intersection` names,
                factLocalFunctions = factLocalFunctions facts `S.intersection` names,
                factFunctionBodies = M.restrictKeys (factFunctionBodies facts) names,
                factConstants = agreeing (factConstants facts) (P.sourceEntryConstants exit),
                factArrays = joinArrayShapes (factArrays facts) (P.sourceEntryArrays exit),
                factVariables = factVariables facts `S.intersection` P.sourceEntryVariables exit,
                factLocals = factLocals facts `S.intersection` P.sourceEntryLocals exit,
                factNumeric = factNumeric facts `S.intersection` P.sourceEntryNumericVariables exit,
                factDirectoryFacts = Directory.joinDirectoryFacts (factDirectoryFacts facts) (P.sourceEntryDirectoryFacts exit),
                factDirectoryOutcomes = Nothing
              }
        )
        flow

-- | The entries on which both paths agree.
agreeing :: (Ord key, Eq value) => M.Map key value -> M.Map key value -> M.Map key value
agreeing = M.mergeWithKey (\_ left right -> if left == right then Just left else Nothing) (const mempty) (const mempty)

-- | Eval text ran inline; its facts continue under the caller's document.
leaveEval :: Normalization before -> Normalization scope -> Normalization scope
leaveEval before =
  transition
    (\place -> place {placeDocument = nDocument before, placePositions = nPositions before, placeCommandLine = nCommandLine before})
    id
    (\discoveries -> discoveries {discoveredEvaluatedPrograms = nEvaluatedPrograms before})

-- | Case arms may fall through or retest, so no arm's constant is definite.
leaveCase :: Normalization before -> Normalization scope -> Normalization scope
leaveCase before = transition (\place -> place {placeDirect = nDirect before}) (\facts -> facts {factConstants = mempty}) id

recordSourceReturn :: Normalization scope -> Normalization scope
recordSourceReturn flow = updateFacts (\facts -> facts {factSourceReturns = S.insert (entryContext flow) (factSourceReturns facts)}) flow

-- Branch outcomes and joins.

data DirectoryEvent
  = -- | A directory operation succeeds or fails; both edges stay selectable.
    DirectoryChanged Directory.DirectoryOperation
  | -- | A direct OLDPWD write disproves the previous directory.
    PreviousDirectoryWritten

recordDirectory :: DirectoryEvent -> Normalization scope -> Normalization scope
recordDirectory event = updateFacts $ \facts ->
  let current = factDirectoryFacts facts
   in case event of
        DirectoryChanged operation ->
          let success = Directory.successfulDirectory operation current
           in facts
                { factDirectoryFacts = Directory.joinDirectoryFacts success current,
                  factDirectoryOutcomes = Just (success, current),
                  factConstants = M.delete "OLDPWD" (M.delete "PWD" (factConstants facts))
                }
        PreviousDirectoryWritten -> facts {factDirectoryFacts = current {Directory.directoryPreviousProved = False}}

data Outcome = Succeeded | Failed
  deriving stock (Eq, Show)

-- | Continue on one edge of the statement just normalized.
selectOutcome :: Outcome -> Normalization scope -> Normalization scope
selectOutcome outcome flow = case factDirectoryOutcomes (facts' flow) of
  Just (success, failure) -> updateFacts (\facts -> facts {factDirectoryFacts = if outcome == Succeeded then success else failure}) flow
  Nothing -> flow

invertOutcome :: Normalization scope -> Normalization scope
invertOutcome = updateFacts (\facts -> facts {factDirectoryOutcomes = fmap (\(success, failure) -> (failure, success)) (factDirectoryOutcomes facts)})

-- | The next arithmetic loop clause runs only after successful evaluation.
selectArithmeticSuccess :: Normalization scope -> Normalization scope -> Normalization scope
selectArithmeticSuccess success = updateFacts (\facts -> facts {factNumeric = factNumeric (facts' success), factVariables = factVariables (facts' success)})

-- | Join two possible flows. The place and identity facts of the first
-- continue; the second contributes only what is definite on both paths.
joinFlow :: Normalization before -> Normalization after -> Normalization before
joinFlow before after =
  let left = facts' before
      right = facts' after
   in transition
        id
        ( \facts ->
            facts
              { factConstants = agreeing (factConstants left) (factConstants right),
                factArrays = joinArrayShapes (factArrays left) (factArrays right),
                factErrTrapWrites = factErrTrapWrites left <> factErrTrapWrites right,
                factVariables = factVariables left `S.intersection` factVariables right,
                factNumeric = factNumeric left `S.intersection` factNumeric right,
                factContinueNumeric = M.unionWith S.intersection (factContinueNumeric left) (factContinueNumeric right),
                factBreakNumeric = M.unionWith S.intersection (factBreakNumeric left) (factBreakNumeric right),
                factResolutionStable = factResolutionStable left && factResolutionStable right,
                factDirectoryFacts = Directory.joinDirectoryFacts (factDirectoryFacts left) (factDirectoryFacts right),
                factDirectoryOutcomes = Nothing,
                factResolutionFunctions = factResolutionFunctions left <> factResolutionFunctions right,
                factCurrentDependencies = factCurrentDependencies left <> factCurrentDependencies right,
                factSourceReturns = factSourceReturns left <> factSourceReturns right
              }
        )
        (keepReserved after)
        before

-- Dense arrays.

data DenseWrite
  = -- | Write one element of the proved range, or the one just past it.
    WriteElement Int
  | AppendElements Natural
  deriving stock (Eq, Show)

data DenseFailure
  = -- | The array has no proved dense shape here.
    UnprovedShape
  | -- | The write would leave a gap.
    SparseWrite
  deriving stock (Eq, Show)

-- | Evidence is minted only by a lookup on the current opaque fact owner.
-- Reading an unindexed shape cannot manufacture a world proof.
type role DenseProof nominal

data DenseProof (world :: Type) = DenseProof SourceName DenseLength

-- A checked change retains the fact world and binding identity until applied.
type role DenseUpdate nominal

data DenseUpdate (world :: Type) = DenseUpdate SourceName DenseLength

lookupDense :: FlowFacts world -> SourceName -> Maybe (DenseProof world)
lookupDense (FlowFacts _ facts) name = case M.lookup name (factArrays facts) of
  Just (DenseArray size) -> Just (DenseProof name size)
  _ -> Nothing

proveWrite :: DenseWrite -> DenseProof world -> Maybe (DenseUpdate world)
proveWrite write (DenseProof name size) =
  DenseUpdate name <$> case write of
    WriteElement offset -> writeDense size offset
    AppendElements count -> Just (appendDense size count)

applyDense :: FlowFacts world -> DenseUpdate world -> FactData
applyDense (FlowFacts _ facts) (DenseUpdate name size) = denseArray name size facts

-- | Prove and apply a write in one world, then establish a fresh world. No
-- caller holds a proof, a length or a pending update, so none can outlive a
-- mutation or callback.
updateDense :: SourceName -> DenseWrite -> Normalization scope -> Either DenseFailure (Normalization scope)
updateDense name write (Normalization context place facts discoveries) = do
  proof <- maybeToRight UnprovedShape (lookupDense facts name)
  update <- maybeToRight SparseWrite (proveWrite write proof)
  pure (establish context place (applyDense facts update) discoveries)
