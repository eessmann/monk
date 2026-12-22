{-# LANGUAGE DataKinds #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE RoleAnnotations #-}

-- | Materialization of an admissible plan into one owned draft, the bundle
-- loader, and views of an admitted artifact. "Monk.Compiler.Admission" makes
-- every admission decision; its witnesses are re-exported here.
module Monk.Compiler.Artifact
  ( Phase (..),
    Target,
    Entry,
    Provider,
    Context,
    AdmissiblePlan,
    admitPlan,
    Artifact,
    withContext,
    materializeArtifact,
    admitArtifact,
    loaderArtifact,
    ArtifactView,
    entryView,
    memberViews,
    viewArtifact,
    viewScript,
    viewStatistics,
    artifactConfig,
    artifactEntry,
    artifactMembers,
    artifactDiagnostics,
    artifactRequirements,
    artifactStatistics,
    artifactMemberStatistics,
    sameArtifact,
  )
where

import Data.Map.Strict qualified as M
import Data.Set qualified as S
import Data.Text qualified as T
import GHC.Show (Show (showsPrec))
import Language.Bash.Plan qualified as P
import Language.Bash.Plan.Control qualified as Control
import Language.Bash.Plan.Effects qualified as Effects
import Language.Bash.Plan.Name (SourceName, sourceIdentifier)
import Language.Fish.DSL.Internal
import Language.Fish.Translator.Boundary
import Language.Fish.Translator.Context
import Language.Fish.Translator.Directory qualified as Directory
import Language.Fish.Translator.Frame
import Language.Fish.Translator.HelperRegistry qualified as Helpers
import Language.Fish.Translator.Materialize (lowerStatements)
import Language.Fish.Translator.Native qualified as Native
import Language.Fish.Translator.NativeRuntime qualified as NativeRuntime
import Language.Fish.Translator.Session qualified as Session
import Language.Fish.Translator.Statement
import Language.Fish.Translator.Traps qualified as Traps
import Monk.Compiler.Admission
import Monk.Compiler.Context
import Monk.Translation.Types
import System.FilePath (isAbsolute)
import Prelude hiding (exitFailure, first, force, gets, isPrefixOf, one, second)

-- | A loader is the sole post-admission transformation. Its new operation is
-- fixed here, so it cannot add arbitrary effects while retaining requirements.
-- The original generation entry and members remain owned by the new draft.
loaderArtifact :: FilePath -> Artifact owner target entry provider Admitted -> Either (NonEmpty Diagnostic) (Artifact owner target entry provider Draft)
loaderArtifact path artifact = do
  unless (isAbsolute path && not (T.any (== '\0') (toText path))) (Left (planDiagnostic "bundle-loader-path" "A bundle loader needs an absolute NUL-free generation entry" :| []))
  pure (wrapArtifact path (MkScript [builtin "source" [literalArg (toText path), arg (listVar "argv")]]) artifact)

-- | A sealed projection is an owned payload key, never an independently
-- supplied script/statistics pair. Constructors are private to this module.
data ViewKey = EntryKey | MemberKey FilePath
  deriving stock (Show, Eq)

type role ArtifactView nominal nominal nominal nominal

data ArtifactView owner target entry provider = ArtifactView (Artifact owner target entry provider Admitted) ViewKey

instance Show (ArtifactView owner target entry provider) where
  showsPrec precedence (ArtifactView artifact key) = showsPrec precedence (artifact, key)

entryView :: Artifact owner target entry provider Admitted -> ArtifactView owner target entry provider
entryView artifact = ArtifactView artifact EntryKey

memberViews :: Artifact owner target entry provider Admitted -> Map FilePath (ArtifactView owner target entry provider)
memberViews artifact = M.mapWithKey (\key _ -> ArtifactView artifact (MemberKey key)) (artifactMembers artifact)

viewArtifact :: ArtifactView owner target entry provider -> Artifact owner target entry provider Admitted
viewArtifact (ArtifactView artifact _) = artifact

viewScript :: ArtifactView owner target entry provider -> Script
viewScript (ArtifactView artifact EntryKey) = artifactEntry artifact
viewScript (ArtifactView artifact (MemberKey key)) =
  -- This key is allocated exclusively by mapWithKey over this same immutable
  -- artifact. The total fallback keeps inspection free of partial functions.
  M.findWithDefault (artifactEntry artifact) key (artifactMembers artifact)

viewStatistics :: ArtifactView owner target entry provider -> TranslationStatistics
viewStatistics (ArtifactView artifact EntryKey) = artifactStatistics artifact
viewStatistics (ArtifactView artifact (MemberKey key)) = M.findWithDefault (artifactStatistics artifact) key (artifactMemberStatistics artifact)

-- | Only an admissible plan can be materialized. The reserved prefix is
-- parsed into the runtime frame exactly once.
materializeArtifact :: Bool -> AdmissiblePlan owner target entry provider -> Either (NonEmpty Diagnostic) (Artifact owner target entry provider Draft)
materializeArtifact separate admissible =
  P.withScopedBody (P.normalizedBody normalized) $ \root statements -> do
    frame <- either (\message -> Left (planDiagnostic "runtime-frame" message :| [])) pure (parseFrame (choosePrefix (P.normalizedReserved normalized) 0))
    let native = if entryMode cfg == Standalone then Native.nativeStatements root frame statements else Nothing
    maybe (materializeGeneral separate admissible root statements frame) (materializeNative admissible root frame) native
  where
    normalized = admissibleNormalized admissible
    cfg = contextConfig (P.normalizedContext normalized)

-- | The whole program lowers to native Fish; only the entry guards and the
-- runtime setup its operations need surround it.
materializeNative :: AdmissiblePlan owner target entry provider -> Control.Root scope -> Frame -> ([FishStatement], S.Set Text, Bool) -> Either (NonEmpty Diagnostic) (Artifact owner target entry provider Draft)
materializeNative admissible root frame (body, commands, writesOutput) = do
  let names = sourceVariables effects
      bindings = S.map sourceIdentifier names
  final <-
    execStateT
      ( do
          needEntry cfg
          forM_ (S.toAscList commands) $ \name -> needProgram (RequiresCommand name) "Explicit external command dispatch"
          unless (S.null commands) (needOperation NativeExec "Source-located external exec failures")
          when writesOutput (needOperation NativeWrite "Bash output errno and signal semantics")
      )
      (initialMaterialization root frame cfg "" effects names False)
  let operations = nativeOperations final
      complete
        | S.null (S.delete NativeLaunch operations) = standaloneBindingGuards bindings <> body
        | otherwise = standaloneGuards frame bindings (NativeRuntime.nativeRuntimeSetup cfg frame operations <> [NativeRuntime.nativeWriterDefinition frame bindings | writesOutput] <> body)
  pure (draftArtifact startupOrder admissible (MkScript complete) final)
  where
    -- Reported in the order the program meets them.
    startupOrder :: RuntimeProgram -> Int
    startupOrder = \case
      RequiresNativeRuntime _ _ operations | S.member NativeLaunch operations -> 0
      RequiresFishFeature _ -> 1
      RequiresPlatformCapability _ -> 1
      RequiresCommand _ -> 2
      RequiresNativeRuntime {} -> 3
    cfg = contextConfig (P.normalizedContext (admissibleNormalized admissible))
    effects = admissibleEffects admissible

materializeGeneral :: Bool -> AdmissiblePlan owner target entry provider -> Control.Root scope -> [P.Statement scope] -> Frame -> Either (NonEmpty Diagnostic) (Artifact owner target entry provider Draft)
materializeGeneral separate admissible root statements frame = do
  let identityTag = show (cfg, statements)
      names = sourceVariables effects <> P.normalizedImports (admissibleNormalized admissible)
      bindings = S.map sourceIdentifier names
      arrays = S.map sourceIdentifier (Effects.effectArrays effects)
  (body, final) <-
    runStateT
      ( do
          needEntry cfg
          when (Effects.effectSession effects) $ do
            needNative NativeSession "Owned process and descriptor session"
            needNative NativeDescriptorState "Observe user streams before session control transport"
            needProgram (RequiresCommand "fish") "Private generated Fish evaluator"
            registerHelpers [Session.requestDefinition frame]
          when (Effects.effectTraps effects) $
            registerHelpers (Traps.definitions frame)
          when (stableDirectoryEnabled cfg && not (S.null (bindings `S.intersection` S.fromList ["PWD", "OLDPWD", "dirstack"]))) $
            needNative NativeDirectory "Directory binding boundary obligations"
          when (entryMode cfg == Sourceable) $ do
            needProgram (RequiresCommand "fish") "Caller boundary failure status restoration"
            needProgram (RequiresFishFeature FunctionScopeSharing) "Sourceable caller frame"
          lowerStatements False statements
      )
      (initialMaterialization root frame cfg identityTag effects names separate)
  let status = slotValue frame SlotStatus
      sourceOrigin = fromMaybe "<input>" (listToMaybe [srcFile (rangeStart range) | P.Statement (Just range) _ <- statements])
      demand =
        MkSlotDemand
          { demandTraps = Effects.effectTraps effects,
            demandErrexit = Effects.effectMayEnableErrexit effects,
            demandSession = Effects.effectSession effects,
            demandPipefail = Effects.effectPipefail effects,
            demandIfs = S.member "IFS" bindings,
            demandSubstitution = Effects.effectSubstitution effects
          }
      initialization = [assign [SetGlobal] (slot frame role) value | (role, value) <- initialisedSlots sourceOrigin demand]
      moduleDefinitions = M.elems (materialModules final)
      moduleFunctions = helperNames moduleDefinitions
      moduleRoot = slot frame SlotModuleRoot
      loaders =
        [assign [SetLocal] moduleRoot (NativeRuntime.entryDirectory frame) | not (M.null (materialModules final))]
          <> concatMap (loadModule (entryMode cfg == Sourceable) moduleRoot) (M.keys (materialModules final))
      helpers = Helpers.definitions (materialHelpers final) <> loaders
      operations = nativeOperations final
      runtimeSetup = NativeRuntime.nativeRuntimeSetup cfg frame operations
      programBody = initialization <> [statement | Effects.effectTraps effects, statement <- Traps.initialize frame] <> helpers <> (if S.member NativeDirectory operations then Directory.directorySetup cfg frame else []) <> body <> [if Effects.effectTraps effects then Traps.exitWithStatus frame status else builtin "exit" [arg status]]
      complete =
        if entryMode cfg == Sourceable
          then [asCommand (sourceableEntry cfg bindings operations frame identityTag (scalarVar "status") (helperFunction frame EntryHelper) moduleFunctions helpers body)]
          else standaloneGuards frame (bindings S.\\ arrays) (standaloneArrayGuards arrays <> [statement | Effects.effectSession effects, statement <- sessionEnvironmentGuards] <> runtimeSetup <> if Effects.effectSession effects then Session.launchSession frame programBody else programBody)
  pure (draftArtifact (const 0) admissible (MkScript complete) final)
  where
    cfg = contextConfig (P.normalizedContext (admissibleNormalized admissible))
    effects = admissibleEffects admissible

-- | Requirements of every entry, whichever path lowers its body.
needEntry :: TranslateConfig -> Materialize scope ()
needEntry cfg = do
  needProgram (RequiresFishFeature Fish46) "Structural Fish execution profile"
  when (entryMode cfg == Standalone) (needOperation NativeLaunch "Preserve streams before Fish startup")

nativeOperations :: Materialization scope -> S.Set NativeOperation
nativeOperations final = foldMap (\case RequiresNativeRuntime _ _ operations -> operations; _ -> mempty) (M.keys (materialRequirements final))

sourceVariables :: Effects.Effects -> S.Set SourceName
sourceVariables effects = Effects.effectReads effects <> Effects.effectWrites effects
