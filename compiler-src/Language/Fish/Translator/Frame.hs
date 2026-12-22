{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE LambdaCase #-}

-- | The compiler's runtime frame: every compiler-owned runtime name, the
-- derived initialisation and child snapshot sets, and the native call form.
-- The reserved prefix is parsed once; afterwards every slot name is total.
module Language.Fish.Translator.Frame
  ( -- * Slot roles
    Slot (..),
    Helper (..),

    -- * Frames
    Frame,
    parseFrame,
    framePrefix,
    slot,
    slotName,
    slotValue,
    slotElement,
    helperSlot,
    helperName,
    helperCommand,

    -- * Derived slot sets
    SlotDemand (..),
    SlotInitial (..),
    initialisedSlots,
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
import Language.Fish.DSL.Executable (commandName)
import Language.Fish.DSL.Internal
import Language.Fish.DSL.Name (identifier)
import Monk.Runtime.Abi2 (CliOpcode, abiVersion, cliOpcodeName)

-- | Every compiler-owned runtime name. A slot is a variable or, for the
-- helper roles, the function that owns a protocol.
data Slot
  = SlotStatus
  | SlotErrexit
  | SlotSuppress
  | SlotPipefail
  | SlotIfs
  | SlotLastPid
  | SlotActive
  | SlotSourceOrigin
  | SlotSubstitutionExecuted
  | SlotSubstitutionStatus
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
  | -- | The logical export marker of a user binding.
    SlotBindingExport Identifier
  | -- | The inherited environment value of a declared-but-unset user binding.
    SlotBindingEnvironment Identifier
  | SlotHelper Helper
  deriving stock (Eq, Ord, Show)

-- | Compiler-owned functions. Each is also a command name, checked when the
-- frame is parsed.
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
  SlotBindingExport name -> "binding_export_" <> name
  SlotBindingEnvironment name -> "binding_environment_" <> name
  SlotHelper helper -> case helper of
    NativeHelper -> "native"
    IntegerHelper -> "native_integer"
    WriterHelper -> "write"
    SessionRequestHelper -> "session_request"
    TrapExitHelper -> "trap_exit_run"
    TrapErrHelper -> "trap_err_run"
    EntryHelper -> "entry"
    FinishHelper -> "finish"

-- | A parsed reserved prefix. Slot identifiers are the prefix followed by a
-- valid identifier suffix, so they are valid by construction. Helper command
-- names are checked once, at parse time, and kept.
data Frame = MkFrame
  { framePrefixIdentifier :: Identifier,
    frameCommands :: HelperCommands
  }

instance Eq Frame where
  left == right = framePrefixIdentifier left == framePrefixIdentifier right

instance Show Frame where
  showsPrec precedence value = showParen (precedence > 10) (showString "Frame " . showsPrec 11 (framePrefix value))

data HelperCommands = MkHelperCommands
  { commandNative :: CommandName,
    commandInteger :: CommandName,
    commandWriter :: CommandName,
    commandSessionRequest :: CommandName,
    commandTrapExit :: CommandName,
    commandTrapErr :: CommandName,
    commandEntry :: CommandName,
    commandFinish :: CommandName
  }

-- | The only way to obtain a frame. The prefix must be a Fish identifier, and
-- every helper role must name an ordinary command.
parseFrame :: Text -> Either Text Frame
parseFrame prefix = do
  owner <- identifier prefix
  let command helper = commandName (identifierText (owner <> suffix (SlotHelper helper)))
  commands <-
    MkHelperCommands
      <$> command NativeHelper
      <*> command IntegerHelper
      <*> command WriterHelper
      <*> command SessionRequestHelper
      <*> command TrapExitHelper
      <*> command TrapErrHelper
      <*> command EntryHelper
      <*> command FinishHelper
  pure (MkFrame owner commands)

-- | The reserved prefix, for namespace guards, ownership tests and temporaries.
framePrefix :: Frame -> Text
framePrefix = identifierText . framePrefixIdentifier

slot :: Frame -> Slot -> Identifier
slot frame role = framePrefixIdentifier frame <> suffix role

slotName :: Frame -> Slot -> Text
slotName frame = identifierText . slot frame

-- | A quoted scalar read of a slot.
slotValue :: Frame -> Slot -> FishExpr TStr
slotValue frame = ExprQuotedVariable . VarScalar . slot frame

-- | One quoted element of a list slot.
slotElement :: Frame -> Slot -> Int -> FishExpr TStr
slotElement frame role index = ExprQuotedVariable (VarIndex (slot frame role) (IndexSingle (ExprNumLiteral index)))

helperSlot :: Helper -> Slot
helperSlot = SlotHelper

helperName :: Frame -> Helper -> Text
helperName frame = slotName frame . SlotHelper

helperCommand :: Frame -> Helper -> CommandName
helperCommand frame = \case
  NativeHelper -> commandNative commands
  IntegerHelper -> commandInteger commands
  WriterHelper -> commandWriter commands
  SessionRequestHelper -> commandSessionRequest commands
  TrapExitHelper -> commandTrapExit commands
  TrapErrHelper -> commandTrapErr commands
  EntryHelper -> commandEntry commands
  FinishHelper -> commandFinish commands
  where
    commands = frameCommands frame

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

data SlotInitial = InitialLiteral Text | InitialSourceOrigin
  deriving stock (Eq, Show)

-- | State slots in initialisation order, with the demand that selects each.
stateSlots :: [(Slot, SlotDemand -> Bool, SlotInitial)]
stateSlots =
  [ (SlotStatus, const True, InitialLiteral "0"),
    (SlotSourceOrigin, demandTraps, InitialSourceOrigin),
    (SlotErrexit, demandErrexit, InitialLiteral "0"),
    (SlotSuppress, demandErrexit, InitialLiteral "0"),
    (SlotLastPid, demandSession, InitialLiteral ""),
    (SlotPipefail, demandPipefail, InitialLiteral "0"),
    (SlotIfs, demandIfs, InitialLiteral " \t\n"),
    (SlotSubstitutionExecuted, demandSubstitution, InitialLiteral "0"),
    (SlotSubstitutionStatus, demandSubstitution, InitialLiteral "0")
  ]

-- | The global slots a standalone program initialises for its demand.
initialisedSlots :: SlotDemand -> [(Slot, SlotInitial)]
initialisedSlots demand = [(role, initial) | (role, wanted, initial) <- stateSlots, wanted demand]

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

-- | Every slot any initialisation with the same trap state can produce, plus
-- the sourceable activity marker and the captured runtime path. It is the
-- initialised set of the widest demand, so it covers every initialised set.
childSnapshotSlots :: ChildFrame -> [Slot]
childSnapshotSlots child = map fst (initialisedSlots widest) <> [SlotActive, SlotNativePath]
  where
    widest = MkSlotDemand (childTraps child) True True True True True

-- | How a native call reaches the runtime: through the private helper
-- function, the validated path capability, or by replacing the process.
data NativeEntry = ThroughHelper | ThroughPath | ThroughExec
  deriving stock (Eq, Show)

-- | A recognised native call. The opcode is absent for a path invocation
-- that does not use the ABI call form, such as a capability description.
data NativeCall = MkNativeCall
  { nativeCallEntry :: NativeEntry,
    nativeCallOpcode :: Maybe CliOpcode
  }
  deriving stock (Eq, Show)

protocol :: CliOpcode -> [ExprOrRedirect]
protocol operation = map (ExprVal . ExprLiteral) ["--abi", show abiVersion, toText (cliOpcodeName operation)]

-- | The one spelling of the ABI call form.
nativeCall :: Frame -> NativeEntry -> CliOpcode -> [ExprOrRedirect] -> FishStatement
nativeCall frame entry operation operands = case entry of
  ThroughHelper -> Stmt (Command (helperCommand frame NativeHelper) arguments)
  ThroughPath -> Stmt (Decorated DecCommand (CommandExpr (variableExecutable (slot frame SlotNativePath)) arguments))
  ThroughExec -> Stmt (Exec (variableExecutable (slot frame SlotNativePath)) arguments)
  where
    arguments = protocol operation <> operands

-- | A direct invocation of the runtime path outside the ABI call form.
nativePathInvocation :: Frame -> [ExprOrRedirect] -> FishStatement
nativePathInvocation frame arguments = Stmt (Decorated DecCommand (CommandExpr (variableExecutable (slot frame SlotNativePath)) arguments))

-- | The inverse of 'nativeCall' and 'nativePathInvocation' on one command.
recogniseNativeCall :: Frame -> FishCommand grammar t -> Maybe NativeCall
recogniseNativeCall frame = \case
  Command name arguments
    | name == helperCommand frame NativeHelper -> Just (MkNativeCall ThroughHelper (opcode arguments))
  CommandExpr executable arguments
    | runtimePath executable -> Just (MkNativeCall ThroughPath (opcode arguments))
  Exec executable arguments
    | runtimePath executable -> Just (MkNativeCall ThroughExec (opcode arguments))
  _ -> Nothing
  where
    runtimePath = foldExecutable (const False) (== slot frame SlotNativePath)
    opcode = \case
      ExprVal (ExprLiteral "--abi") : ExprVal (ExprLiteral version) : ExprVal (ExprLiteral operation) : _
        | version == show abiVersion -> find ((== operation) . toText . cliOpcodeName) (universe :: [CliOpcode])
      _ -> Nothing
