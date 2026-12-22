{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

-- | The compiler's runtime frame: every compiler-owned runtime name, the
-- derived initialisation and child snapshot sets, and the native call form.
-- The reserved prefix is parsed once; afterwards every slot name is total.
module Language.Fish.Translator.Frame
  ( -- * Slot roles
    Slot (..),
    BindingMarker (..),
    Helper (..),

    -- * Frames
    Frame,
    parseFrame,
    framePrefix,
    frameName,
    slot,
    slotName,
    slotValue,
    slotElement,
    markerName,
    helperFunction,
    helperName,
    helperCommand,

    -- * Private process metadata
    launchOriginal,
    launchWrapper,
    launchMetadata,
    sessionReply,
    sessionTransport,

    -- * Derived slot sets
    SlotDemand (..),
    initialisedSlots,
    sourceableSlots,
    trapSlots,
    ChildMode (..),
    ChildFrame,
    childFrame,
    childRuntime,
    childMode,
    childTraps,
    childSnapshotSlots,

    -- * Native calls
    NativeEntry (..),
    NativeCall (..),
    nativeCall,
    nativePathInvocation,
    recogniseNativeCall,
  )
where

import GHC.Show (Show (showsPrec), showParen, showString)
import Language.Fish.DSL.Executable (OwnedName, extendOwned, ownedCommand, ownedIdentifier, ownedName)
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Statement
import Monk.Runtime.Abi2 (CliOpcode, abiVersion, cliOpcodeName)

-- | Every compiler-owned runtime variable. The derived slot sets list roles in
-- this order, which is the order of the generated initialisation.
data Slot
  = SlotStatus
  | SlotSourceOrigin
  | SlotErrexit
  | SlotSuppress
  | SlotLastPid
  | SlotPipefail
  | SlotIfs
  | SlotSubstitutionExecuted
  | SlotSubstitutionStatus
  | SlotActive
  | SlotNativePath
  | SlotNativeDescription
  | SlotNativeCapabilities
  | SlotNativeChildDescriptors
  | SlotWriterStatus
  | SlotEntryFilename
  | SlotEntryDirectory
  | SlotModuleRoot
  | SlotIncoming
  | SlotResult
  | SlotTrapExit
  | SlotTrapErr
  | SlotTrapExitActive
  | SlotTrapErrActive
  | SlotTrapErrEnabled
  | SlotTrapErrSaved
  | SlotPendingSignal
  | SlotTrapExitStatus
  | SlotTrapErrStatus
  | SlotCallbackOrigin
  | SlotCallbackLine
  | SlotSessionEndpoint
  | SlotSessionFields
  | SlotSessionMask
  | SlotSessionPacket
  | SlotSessionCapsule
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Compiler-owned state that accompanies one user binding. A child snapshots
-- the markers of the bindings it captures, so they are not frame slots.
data BindingMarker
  = -- | The logical export attribute.
    ExportMarker
  | -- | The inherited environment value of a declared-but-unset binding.
    EnvironmentMarker
  deriving stock (Eq, Ord, Show, Enum, Bounded)

-- | Compiler-owned functions.
data Helper
  = NativeHelper
  | IntegerHelper
  | WriterHelper
  | SessionRequestHelper
  | TrapExitHelper
  | TrapErrHelper
  | EntryHelper
  | FinishHelper
  deriving stock (Eq, Ord, Show, Enum, Bounded)

suffix :: Slot -> Identifier
suffix = \case
  SlotStatus -> "status"
  SlotErrexit -> "errexit"
  SlotSuppress -> "suppress"
  SlotPipefail -> "pipefail"
  SlotIfs -> "ifs"
  SlotLastPid -> "last_pid"
  SlotActive -> "active"
  SlotSourceOrigin -> "source_origin"
  SlotSubstitutionExecuted -> "substitution_executed"
  SlotSubstitutionStatus -> "substitution_status"
  SlotNativePath -> "native_path"
  SlotNativeDescription -> "native_description"
  SlotNativeCapabilities -> "native_capabilities"
  SlotNativeChildDescriptors -> "native_child_descriptors"
  SlotWriterStatus -> "writer_status"
  SlotEntryFilename -> "entry_filename"
  SlotEntryDirectory -> "entry_directory"
  SlotModuleRoot -> "module_root"
  SlotIncoming -> "incoming"
  SlotResult -> "result"
  SlotTrapExit -> "trap_exit"
  SlotTrapErr -> "trap_err"
  SlotTrapExitActive -> "trap_exit_active"
  SlotTrapErrActive -> "trap_err_active"
  SlotTrapErrEnabled -> "trap_err_enabled"
  SlotTrapErrSaved -> "trap_err_saved"
  SlotPendingSignal -> "pending_signal"
  SlotTrapExitStatus -> "trap_exit_status"
  SlotTrapErrStatus -> "trap_err_status"
  SlotCallbackOrigin -> "callback_origin"
  SlotCallbackLine -> "callback_line"
  SlotSessionEndpoint -> "session_endpoint"
  SlotSessionFields -> "session_fields"
  SlotSessionMask -> "session_mask"
  SlotSessionPacket -> "session_packet"
  SlotSessionCapsule -> "session_capsule"

helperSuffix :: Helper -> Identifier
helperSuffix = \case
  NativeHelper -> "native"
  IntegerHelper -> "native_integer"
  WriterHelper -> "write"
  SessionRequestHelper -> "session_request"
  TrapExitHelper -> "trap_exit_run"
  TrapErrHelper -> "trap_err_run"
  EntryHelper -> "entry"
  FinishHelper -> "finish"

-- | A parsed reserved prefix. Every slot and temporary extends it with a
-- valid suffix, so its variable and command names are valid by construction.
newtype Frame = MkFrame OwnedName
  deriving stock (Eq)

instance Show Frame where
  showsPrec precedence value = showParen (precedence > 10) (showString "Frame " . showsPrec 11 (framePrefix value))

-- | The only way to obtain a frame.
parseFrame :: Text -> Either Text Frame
parseFrame = fmap MkFrame . ownedName

-- | The environment that carries a standalone launch's original path across its
-- re-execution. These names are fixed by the runtime, so no frame owns them.
launchOriginal, launchWrapper :: Identifier
launchOriginal = "MONK_LAUNCH_ORIGINAL"
launchWrapper = "MONK_LAUNCH_WRAPPER"

-- | Every launch name. Admission reserves them from the source, and a
-- sourceable entry rejects a caller that holds one, in this order.
launchMetadata :: [Identifier]
launchMetadata = [launchOriginal, launchWrapper]

sessionReply :: Identifier
sessionReply = "MONK_SESSION_REPLY"

-- | Every session transport name. Admission reserves them from a source that
-- needs a session, and its entry rejects an environment that holds one, in
-- this order.
sessionTransport :: [Identifier]
sessionTransport = ["MONK_SESSION_SOCKET", "MONK_SESSION_TOKEN", sessionReply, "MONK_SESSION_FDS"]

-- | The reserved prefix, for namespace guards, ownership tests and temporaries.
framePrefix :: Frame -> Text
framePrefix (MkFrame prefix) = identifierText (ownedIdentifier prefix)

-- | A name outside the closed roles: a temporary, or a function generated for
-- one occurrence. The caller keeps its suffix distinct.
frameName :: Frame -> Identifier -> OwnedName
frameName (MkFrame prefix) = extendOwned prefix

slot :: Frame -> Slot -> Identifier
slot frame = ownedIdentifier . frameName frame . suffix

slotName :: Frame -> Slot -> Text
slotName frame = identifierText . slot frame

-- | A quoted scalar read of a slot.
slotValue :: Frame -> Slot -> FishExpr TStr
slotValue frame = scalarVar . slot frame

-- | One quoted element of a list slot.
slotElement :: Frame -> Slot -> Int -> FishExpr TStr
slotElement frame = elementVar . slot frame

-- | The variable that holds a marker of the given binding.
markerName :: Frame -> BindingMarker -> Identifier -> Identifier
markerName frame marker name = ownedIdentifier (frameName frame (role <> name))
  where
    role = case marker of
      ExportMarker -> "binding_export_"
      EnvironmentMarker -> "binding_environment_"

-- | The function that owns a helper role.
helperFunction :: Frame -> Helper -> OwnedName
helperFunction frame = frameName frame . helperSuffix

helperName :: Frame -> Helper -> Text
helperName frame = identifierText . ownedIdentifier . helperFunction frame

helperCommand :: Frame -> Helper -> CommandName
helperCommand frame = ownedCommand . helperFunction frame

-- | What a plan's effects demand of the frame's state slots.
data SlotDemand = MkSlotDemand
  { demandTraps :: Bool,
    demandErrexit :: Bool,
    demandSession :: Bool,
    demandPipefail :: Bool,
    demandIfs :: Bool,
    demandSubstitution :: Bool
  }
  deriving stock (Eq, Show)

-- | Who gives a slot its first value, and how a child process obtains it.
data SlotLifetime
  = -- | Evaluator state of every entry mode, initialised when the plan demands
    -- it. A child snapshots it.
    EvaluatorState (SlotDemand -> Bool) InitialValue
  | -- | State that only a standalone program can demand, because admission
    -- limits its effects to standalone execution. A child snapshots it.
    SessionState Text
  | -- | The origin that trap diagnostics report. It exists, and a child
    -- snapshots it, only where traps do.
    TrapOrigin
  | -- | Trap state. It is deliberately absent from the child snapshot: a Bash
    -- child does not inherit its parent's handlers, so a child initialises
    -- these slots again before its body.
    TrapState Text
  | -- | Set by the entry's own guards or runtime setup, not by initialisation.
    -- A child snapshots it.
    EntryCapability
  | -- | Written by the statements that read it, so it has no initial value.
    Scratch

data InitialValue
  = InitialLiteral Text
  | -- | Zero in a standalone program; the caller's status when sourced.
    InitialStatus

-- | Every slot has exactly one lifetime. The slot sets below derive from this
-- function, so a new slot does not compile until it is classified.
slotLifetime :: Slot -> SlotLifetime
slotLifetime = \case
  SlotStatus -> EvaluatorState (const True) InitialStatus
  SlotSourceOrigin -> TrapOrigin
  SlotErrexit -> EvaluatorState demandErrexit (InitialLiteral "0")
  SlotSuppress -> EvaluatorState demandErrexit (InitialLiteral "0")
  SlotLastPid -> SessionState ""
  SlotPipefail -> EvaluatorState demandPipefail (InitialLiteral "0")
  SlotIfs -> EvaluatorState demandIfs (InitialLiteral " \t\n")
  SlotSubstitutionExecuted -> EvaluatorState demandSubstitution (InitialLiteral "0")
  SlotSubstitutionStatus -> EvaluatorState demandSubstitution (InitialLiteral "0")
  SlotActive -> EntryCapability
  SlotNativePath -> EntryCapability
  SlotNativeDescription -> Scratch
  SlotNativeCapabilities -> Scratch
  SlotNativeChildDescriptors -> Scratch
  SlotWriterStatus -> Scratch
  SlotEntryFilename -> Scratch
  SlotEntryDirectory -> Scratch
  SlotModuleRoot -> Scratch
  SlotIncoming -> Scratch
  SlotResult -> Scratch
  SlotTrapExit -> TrapState ""
  SlotTrapErr -> TrapState ""
  SlotTrapExitActive -> TrapState "0"
  SlotTrapErrActive -> TrapState "0"
  SlotTrapErrEnabled -> TrapState "1"
  SlotTrapErrSaved -> Scratch
  SlotPendingSignal -> TrapState "0"
  SlotTrapExitStatus -> Scratch
  SlotTrapErrStatus -> Scratch
  SlotCallbackOrigin -> Scratch
  SlotCallbackLine -> Scratch
  SlotSessionEndpoint -> Scratch
  SlotSessionFields -> Scratch
  SlotSessionMask -> Scratch
  SlotSessionPacket -> Scratch
  SlotSessionCapsule -> Scratch

-- | The global slots a standalone program initialises for its demand, given
-- the origin of its source.
initialisedSlots :: Text -> SlotDemand -> [(Slot, FishExpr TStr)]
initialisedSlots origin demand = mapMaybe initial universe
  where
    initial role = (role,) . ExprLiteral <$> value (slotLifetime role)
    value = \case
      EvaluatorState wanted start | wanted demand -> Just (case start of InitialLiteral literal -> literal; InitialStatus -> "0")
      SessionState literal | demandSession demand -> Just literal
      TrapOrigin | demandTraps demand -> Just origin
      _ -> Nothing

-- | The local slots a sourceable frame initialises, given its incoming status.
-- It takes every evaluator slot, whatever the plan demands.
sourceableSlots :: FishExpr TStr -> [(Slot, FishExpr TStr)]
sourceableSlots incoming = sortOn (position . fst) (mapMaybe initial universe)
  where
    initial role = case slotLifetime role of
      EvaluatorState _ start -> Just (role, case start of InitialLiteral literal -> ExprLiteral literal; InitialStatus -> incoming)
      _ -> Nothing
    -- Sourceable output sets the suppression slot after pipefail.
    position role = if role == SlotSuppress then (SlotPipefail, True) else (role, False)

-- | The slots that own trap handlers, which a program with traps and each of
-- its children initialise for themselves.
trapSlots :: [(Slot, Text)]
trapSlots = [(role, literal) | role <- universe, TrapState literal <- [slotLifetime role]]

data ChildMode = SubstitutionChild | IsolatedChild
  deriving stock (Eq, Show)

-- | A child runs in its parent's frame: it snapshots the parent's slots and
-- restores them before its body.
data ChildFrame = MkChildFrame
  { childRuntime :: Frame,
    childMode :: ChildMode,
    childTraps :: Bool
  }
  deriving stock (Eq, Show)

childFrame :: Frame -> ChildMode -> Bool -> ChildFrame
childFrame = MkChildFrame

-- | The slots a child restores from its parent. They cover every initialised
-- slot that a program with the same trap state can have; 'trapSlots' are the
-- only initialised slots that a child does not take from its parent.
childSnapshotSlots :: ChildFrame -> [Slot]
childSnapshotSlots child = filter (carried . slotLifetime) universe
  where
    carried = \case
      EvaluatorState _ _ -> True
      SessionState _ -> True
      TrapOrigin -> childTraps child
      TrapState _ -> False
      EntryCapability -> True
      Scratch -> False

-- | How a native call reaches the runtime: through the private helper
-- function, the validated path capability, or by replacing the process.
data NativeEntry = ThroughHelper | ThroughPath | ThroughExec
  deriving stock (Eq, Show)

-- | A recognised native call. The opcode is absent for a path invocation
-- that does not use the ABI call form, such as a capability description.
newtype NativeCall = MkNativeCall {nativeCallOpcode :: Maybe CliOpcode}
  deriving stock (Eq, Show)

protocol :: CliOpcode -> [ExprOrRedirect]
protocol operation = map literalArg ["--abi", show abiVersion, toText (cliOpcodeName operation)]

-- | The one spelling of the ABI call form.
nativeCall :: Frame -> NativeEntry -> CliOpcode -> [ExprOrRedirect] -> FishStatement
nativeCall frame entry operation operands = case entry of
  ThroughHelper -> Stmt (Command (helperCommand frame NativeHelper) arguments)
  ThroughPath -> nativePathInvocation frame arguments
  ThroughExec -> Stmt (Exec (variableExecutable (slot frame SlotNativePath)) arguments)
  where
    arguments = protocol operation <> operands

-- | A direct invocation of the runtime path outside the ABI call form.
nativePathInvocation :: Frame -> [ExprOrRedirect] -> FishStatement
nativePathInvocation frame = externalPath (slot frame SlotNativePath)

-- | The inverse of 'nativeCall' and 'nativePathInvocation' on one command.
recogniseNativeCall :: Frame -> FishCommand grammar t -> Maybe NativeCall
recogniseNativeCall frame = \case
  Command name arguments
    | name == helperCommand frame NativeHelper -> Just (MkNativeCall (opcode arguments))
  CommandExpr executable arguments
    | runtimePath executable -> Just (MkNativeCall (opcode arguments))
  Exec executable arguments
    | runtimePath executable -> Just (MkNativeCall (opcode arguments))
  _ -> Nothing
  where
    runtimePath = foldExecutable (const False) (== slot frame SlotNativePath)
    opcode = \case
      ExprVal (ExprLiteral "--abi") : ExprVal (ExprLiteral version) : ExprVal (ExprLiteral operation) : _
        | version == show abiVersion -> find ((== operation) . toText . cliOpcodeName) (universe :: [CliOpcode])
      _ -> Nothing
